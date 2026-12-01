namespace RBridge

open System
open System.Threading
open System.Threading.Tasks
open System.Collections.Concurrent

/// A memory pool that protects R objects from R's GC until
/// they are no longer needed by F# code, either by disposal
/// or finalisation within a computation expression.
module MemoryPool =

    type MemoryPool = private {
        mutable BackingVector: NativeApi.sexp
        mutable Size: int
        FreeSlots: Collections.Generic.Stack<int>
        ReleaseQueue: ConcurrentQueue<int>
    }

    let private genericVecCode = 19

    /// Create a fresh memory pool and protect it from R's GC.
    let create size (invoke:(NativeApi.REngine -> nativeint) -> nativeint) =
        let vec = invoke(fun e -> e.Api.allocVector.Invoke(genericVecCode, size))
        invoke(fun e -> e.Api.memory.preserveObj.Invoke vec) |> ignore
        {
            BackingVector = vec
            FreeSlots = [ 0 .. size - 1 ] |> List.rev |> Collections.Generic.Stack
            ReleaseQueue = ConcurrentQueue()
            Size = size
        }

    let private setVecElement (invoke:(NativeApi.REngine -> nativeint) -> nativeint) (vec:nativeint) index (value:nativeint) =
        let ptr = invoke(fun engine -> engine.Api.pointers.vectorPointer vec)
        System.Runtime.InteropServices.Marshal.WriteIntPtr(ptr, index * IntPtr.Size, value)

    let private readVecElement (invoke:(NativeApi.REngine -> nativeint) -> nativeint) (vec:nativeint) i =
        let ptr = invoke(fun engine -> engine.Api.pointers.vectorPointer vec)
        System.Runtime.InteropServices.Marshal.ReadIntPtr(ptr, i * IntPtr.Size)

    /// Remove protections for any unused objects, and add
    /// them back into the available slot list.
    let purge (invoke:(NativeApi.REngine -> nativeint) -> nativeint) (pool:MemoryPool) =
        let mutable slot = 0
        let nil = invoke(fun e -> e.Api.nilValue)
        while pool.ReleaseQueue.TryDequeue &slot do
            setVecElement invoke pool.BackingVector slot nil
            pool.FreeSlots.Push slot

    /// In-place mutation of the pool to expand its size.
    let expand (invoke:(NativeApi.REngine -> nativeint) -> nativeint) (invokeUnit:(NativeApi.REngine -> unit) -> unit) (pool:MemoryPool) =
        let newSize = pool.Size * 2
        let newVec = NativeApi.allocVector genericVecCode newSize |> invoke
        NativeApi.protect newVec |> invoke |> ignore

        try
            for i = 0 to pool.Size - 1 do
                let existing = readVecElement invoke pool.BackingVector i
                setVecElement invoke newVec i existing

            invoke(fun engine -> engine.Api.memory.preserveObj.Invoke newVec) |> ignore
            invoke(fun engine -> engine.Api.memory.releaseObj.Invoke pool.BackingVector) |> ignore

            for i = newSize - 1 downto pool.Size do
                pool.FreeSlots.Push i

            pool.Size <- newSize
            pool.BackingVector <- newVec

        finally NativeApi.unprotect 1 |> invokeUnit

    let protectSexp (sexp:nativeint) (invoke:(NativeApi.REngine -> nativeint) -> nativeint) (invokeUnit:(NativeApi.REngine -> unit) -> unit) (pool:MemoryPool) =
        NativeApi.protect sexp |> invoke |> ignore
        try
            purge invoke pool
            if pool.FreeSlots.Count = 0 then expand invoke invokeUnit pool
            let slot = pool.FreeSlots.Pop()
            setVecElement invoke pool.BackingVector slot sexp
            slot
        finally NativeApi.unprotect 1 |> invokeUnit |> ignore

    let unprotectSexp (slot:int) (pool:MemoryPool) =
        pool.ReleaseQueue.Enqueue slot
