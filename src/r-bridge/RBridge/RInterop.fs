namespace RBridge

open System
open System.Threading
open System.Threading.Tasks
open System.Collections.Concurrent

/// A representation of a native pointer in R, which will be
/// flagged for cleanup by R's GC by the .NET GC if the symbolic
/// expression becomes unreachable.
type internal RSafeHandle(ptr: nativeint, unprotectFn: unit -> unit, ownsHandle: bool) =
    inherit Runtime.InteropServices.SafeHandle(0n, ownsHandle)

    do base.SetHandle ptr

    override this.IsInvalid = this.handle = 0n

    override __.ReleaseHandle() =
        unprotectFn ()
        true

/// A symbolic expression within R.
type SymbolicExpression =
    private { Ptr: RSafeHandle; EngineId: Guid }

    with
        member this.Use(f: nativeint -> 'a) : 'a =
            let res = f (this.Ptr.DangerousGetHandle())
            GC.KeepAlive this
            res

        /// For low-level use only. Wrap an R pointer into a symbolic expression
        /// with memory management in R organised by RBridge.
        static member Create engineId protectFn unprotectFn sexp =
            let slot: int = protectFn sexp
            let handle = new RSafeHandle(sexp, (fun () -> unprotectFn slot), true)
            { Ptr = handle; EngineId = engineId }

        interface IDisposable with
            member this.Dispose() = this.Ptr.Dispose()


/// A module that represnts the interop layer with the R API.
module RInterop =

    /// To avoid issues parsing locale within R initialisation,
    /// save the locale into environment variables first, then
    /// reload it afterwards.
    module Locale =

        let internal saveLocaleEnv () =
            [ "LANG"
              "LC_ALL"
              "LC_CTYPE"
              "LC_MESSAGES" ]
            |> List.map (fun k -> k, Environment.GetEnvironmentVariable k)

        let internal setEnvironment (saved: (string * string) list) =
            for (k, v) in saved do
                if isNull v then
                    Environment.SetEnvironmentVariable(k, null)
                else
                    Environment.SetEnvironmentVariable(k, v)


    /// initialise the engine (e.g. load DLL, set environment etc.)
    let internal initialiseAt' (loc: EngineHost.RLocation) (logger: Logging.Logger) : NativeApi.REngine =

        // Force .NET to initialise globalisation before R corrupts it.
        let _ = Globalization.CultureInfo.CurrentCulture
        let _ = Globalization.CultureInfo.CurrentUICulture
        let _ = TimeZoneInfo.Local

        // set R_HOME if not already
        if String.IsNullOrEmpty(Environment.GetEnvironmentVariable "R_HOME") then
            logger.info "Setting R_HOME as it was not set."
            Environment.SetEnvironmentVariable("R_HOME", loc.RHome)

        // ensure the library/bin directory is on PATH
        let oldPath =
            Environment.GetEnvironmentVariable "PATH"

        let sep =
            if Environment.OSVersion.Platform = PlatformID.Win32NT then
                ";"
            else
                ":"

        let newPath =
            loc.RBin
            + sep
            + (if isNull oldPath then "" else oldPath)

        Environment.SetEnvironmentVariable("PATH", newPath)

        // load the R API and cache delegates
        logger.debug <| sprintf "loading native R library at %s" loc.DllPath
        let engine = NativeApi.loadApi loc.DllPath

        // initialise the embedded R runtime (argc/argv may be empty)
        // follow rdotnet's sequence: set start time then call Rf_initialize_R.
        NativeApi.setStartTime engine

        logger.debug <| sprintf  "R_HOME=%s" (Environment.GetEnvironmentVariable "R_HOME")
        logger.debug <| sprintf  "PATH=%s" (Environment.GetEnvironmentVariable "PATH")
        Environment.SetEnvironmentVariable("LC_NUMERIC", "C")

        // R expects argv[0] to be program name; supply a dummy value
        // build a minimal argv similar to rdotnet's BuildRArgv
        let args: string [] =
            [| "REmbeddedFSharpBridge"
               "--quiet"
               "--gui=none"
               "--no-save"
               "--no-restore-data"
               "--no-site-file"
               "--no-init-file" |]

        let savedLocale = Locale.saveLocaleEnv ()
        logger.debug <| sprintf  "Saved locale: %A" savedLocale
        logger.debug <| sprintf "Culture before restore = %A" System.Globalization.CultureInfo.CurrentCulture
        logger.debug <| sprintf  "Starting embedded R"
        NativeApi.startEmbeddedR args engine |> ignore
        logger.debug <| sprintf "Culture after restore = %A" System.Globalization.CultureInfo.CurrentCulture
        Locale.setEnvironment savedLocale

        // update nilValue, globalEnv and other global vars now that R has been initialised;
        // previous reads returned 0 because the globals hadn't been set yet.
        logger.debug "refreshing environment values"

        NativeApi.refreshEnvironmentValues engine
        
    /// An R instance running on it's own dedicated thread.
    /// May be called from multiple threads.
    type RInstance =
        { engineId: Guid
          protect : nativeint -> int
          unprotect : int -> unit
          invoke : (NativeApi.REngine -> nativeint) -> SymbolicExpression
          invokeOption : (NativeApi.REngine -> nativeint) -> SymbolicExpression option
          invokeUnit : (NativeApi.REngine -> unit) -> unit
          invokeInt : (NativeApi.REngine -> int) -> int
          invokeFloat : (NativeApi.REngine -> float) -> float
          invokeIntPtr : (NativeApi.REngine -> IntPtr) -> IntPtr
          shutdown : unit -> unit }

    type RCommand =
        | Invoke      of (NativeApi.REngine -> nativeint) * TaskCompletionSource<SymbolicExpression>
        | InvokeOpt   of (NativeApi.REngine -> nativeint) * TaskCompletionSource<SymbolicExpression option>
        | InvokeU     of (NativeApi.REngine -> unit)      * TaskCompletionSource<unit>
        | InvokeI     of (NativeApi.REngine -> int)       * TaskCompletionSource<int>
        | InvokeF     of (NativeApi.REngine -> float)     * TaskCompletionSource<float>
        | InvokeIP    of (NativeApi.REngine -> IntPtr)    * TaskCompletionSource<IntPtr>
        | Protect     of nativeint                        * TaskCompletionSource<int>
        | Shutdown    of TaskCompletionSource<unit>

    let startR engineId (rLocation: EngineHost.RLocation) (logger: Logging.Logger) : BlockingCollection<RCommand> * (int -> unit) =

        let queue = new BlockingCollection<RCommand>()
        let readyTcs = TaskCompletionSource<int -> unit> TaskCreationOptions.RunContinuationsAsynchronously

        let thread = Thread(ThreadStart(fun () ->            

            logger.debug <| sprintf "Starting R on dedicated background thread %i." Thread.CurrentThread.ManagedThreadId
            let engine = initialiseAt' rLocation logger
            logger.debug <| sprintf "R started on thread %i." Thread.CurrentThread.ManagedThreadId

            let memoryPool = MemoryPool.create 2048 engine
            readyTcs.SetResult(fun slot -> MemoryPool.unprotectSexp slot memoryPool)

            let rec pump () =
                logger.debug <| sprintf "Started listening for R commands on thread %i." Thread.CurrentThread.ManagedThreadId

                let mutable cmd = Unchecked.defaultof<RCommand>
                while queue.TryTake(&cmd, Timeout.Infinite) do
                    match cmd with
                    | Invoke(work, tcs) ->
                        try
                            let res = work engine
                            let expr =
                                SymbolicExpression.Create
                                    engineId
                                    (fun s -> MemoryPool.protectSexp s engine memoryPool)
                                    (fun s -> MemoryPool.unprotectSexp s memoryPool)
                                    res
                            tcs.SetResult expr
                        with ex ->
                            logger.debug ex.Message
                            tcs.SetException ex

                    | InvokeOpt(work, tcs) ->
                        try
                            match work engine with
                            | 0n -> tcs.SetResult None
                            | ptr ->
                                let expr =
                                    SymbolicExpression.Create
                                        engineId
                                        (fun s -> MemoryPool.protectSexp s engine memoryPool)
                                        (fun s -> MemoryPool.unprotectSexp s memoryPool)
                                        ptr
                                tcs.SetResult (Some expr)
                        with ex ->
                            logger.debug ex.Message
                            tcs.SetException ex

                    | InvokeU(work, tcs) ->
                        try
                            work engine
                            tcs.SetResult ()
                        with ex ->
                            tcs.SetException ex

                    | InvokeI(work, tcs) ->
                        try
                            let res = work engine
                            tcs.SetResult res
                        with ex ->
                            tcs.SetException ex

                    | InvokeF(work, tcs) ->
                        try
                            let res = work engine
                            tcs.SetResult res
                        with ex ->
                            tcs.SetException ex

                    | InvokeIP(work, tcs) ->
                        try
                            let res = work engine
                            tcs.SetResult res
                        with ex ->
                            tcs.SetException ex

                    | Protect (sexp,tcs) ->
                        try
                            let slot = MemoryPool.protectSexp sexp engine memoryPool
                            tcs.SetResult(slot)
                        with ex ->
                            tcs.SetException(ex)

                    | Shutdown tcs ->
                        try
                            NativeApi.endEmbeddedR 0 engine
                            tcs.SetResult ()
                        with ex ->
                            tcs.SetException ex
                        queue.CompleteAdding()

            pump ()

        ), 16 * 1024 * 1024)
        thread.IsBackground <- true
        thread.Start()

        let unprotect = readyTcs.Task.Result
        queue, unprotect

    let mkInstance engineId (queue: BlockingCollection<RCommand>) (unprotectFn:int->unit) : RInstance =
        let invoke work =
            let tcs = TaskCompletionSource<SymbolicExpression>()
            queue.Add(Invoke(work, tcs))
            tcs.Task.Result

        let invokeOption work =
            let tcs = TaskCompletionSource<SymbolicExpression option>()
            queue.Add(InvokeOpt(work, tcs))
            tcs.Task.Result

        let invokeUnit work =
            let tcs = TaskCompletionSource<unit>()
            queue.Add(InvokeU(work, tcs))
            tcs.Task.Result

        let invokeInt work =
            let tcs = TaskCompletionSource<int>()
            queue.Add(InvokeI(work, tcs))
            tcs.Task.Result

        let invokeFloat work =
            let tcs = TaskCompletionSource<float>()
            queue.Add(InvokeF(work, tcs))
            tcs.Task.Result

        let invokeIntPtr work =
            let tcs = TaskCompletionSource<IntPtr>()
            queue.Add(InvokeIP(work, tcs))
            tcs.Task.Result

        let shutdown () =
            let tcs = TaskCompletionSource<unit>()
            queue.Add(Shutdown tcs)
            tcs.Task.Result

        let protect work =
            let tcs = TaskCompletionSource<int>()
            queue.Add(Protect(work, tcs))
            tcs.Task.Result
            
        { engineId    = engineId
          protect     = protect
          unprotect   = unprotectFn
          invoke      = invoke
          invokeOption = invokeOption
          invokeUnit  = invokeUnit
          invokeInt   = invokeInt
          invokeFloat = invokeFloat
          invokeIntPtr= invokeIntPtr
          shutdown    = shutdown }


    /// Initialise R on it's own dedicated thread.
    /// If a location is not specified, will look for
    /// system R.
    let initialiseAt rLocation logger =
        let engineId = Guid.NewGuid()
        let queue, unprotectFn = startR engineId rLocation logger
        mkInstance engineId queue unprotectFn
        
    let initialise (logger: Logging.Logger) =
        let loc = EngineHost.findSystemR ()
        logger.info <| sprintf "found R install: %A" loc
        initialiseAt loc logger
