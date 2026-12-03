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
    let create size (engine: NativeApi.REngine) =
        let vec = engine.Api.allocVector.Invoke(genericVecCode, size)
        engine.Api.memory.preserveObj.Invoke vec |> ignore
        {
            BackingVector = vec
            FreeSlots = [ 0 .. size - 1 ] |> List.rev |> Collections.Generic.Stack
            ReleaseQueue = ConcurrentQueue()
            Size = size
        }

    let private setVecElement (engine: NativeApi.REngine) (vec:nativeint) index (value:nativeint) =
        engine.Api.list.setVectorElement.Invoke(vec, nativeint index, value)
        |> ignore

    let private getVecElement (engine: NativeApi.REngine) (vec:nativeint) i =
        engine.Api.list.getVectorElement.Invoke(vec, nativeint i)

    /// Remove protections for any unused objects, and add
    /// them back into the available slot list.
    let purge (engine: NativeApi.REngine) (pool:MemoryPool) =
        let mutable slot = 0
        let nil = engine.Api.nilValue
        while pool.ReleaseQueue.TryDequeue &slot do
            setVecElement engine pool.BackingVector slot nil
            pool.FreeSlots.Push slot

    /// In-place mutation of the pool to expand its size.
    let expand (engine: NativeApi.REngine) (pool:MemoryPool) =
        let newSize = pool.Size * 2
        let newVec = NativeApi.allocVector genericVecCode newSize engine
        NativeApi.protect newVec engine |> ignore

        try
            for i = 0 to pool.Size - 1 do
                let existing = getVecElement engine pool.BackingVector i
                setVecElement engine newVec i existing

            engine.Api.memory.preserveObj.Invoke newVec |> ignore
            engine.Api.memory.releaseObj.Invoke pool.BackingVector |> ignore

            for i = newSize - 1 downto pool.Size do
                pool.FreeSlots.Push i

            pool.Size <- newSize
            pool.BackingVector <- newVec

        finally NativeApi.unprotect 1 engine

    let protectSexp (sexp:nativeint) (engine: NativeApi.REngine) (pool:MemoryPool) =
        if sexp < 4096n then failwithf "Attempted to protect a non-sexp, which R does not allow: %An" sexp
        NativeApi.protect sexp engine |> ignore
        try
            purge engine pool
            if pool.FreeSlots.Count = 0 then expand engine pool
            let slot = pool.FreeSlots.Pop()
            setVecElement engine pool.BackingVector slot sexp
            slot
        finally NativeApi.unprotect 1 engine |> ignore

    let unprotectSexp (slot:int) (pool:MemoryPool) =
        pool.ReleaseQueue.Enqueue slot
