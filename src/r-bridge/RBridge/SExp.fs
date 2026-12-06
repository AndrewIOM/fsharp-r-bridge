namespace RBridge

open System.Runtime.InteropServices

module Operators =

    /// Use a symbolic expression, keeping it alive while in use (i.e., so the GC doesn't remove it).
    let (@@@) (fn: NativeApi.sexp -> NativeApi.sexp) (sexp:SymbolicExpression) = sexp.Use(fun ptr -> fn ptr)
    let (@@!) (fn: NativeApi.sexp -> int) (sexp:SymbolicExpression) = sexp.Use(fun ptr -> fn ptr)
    let (@@^) (fn: NativeApi.sexp -> unit) (sexp:SymbolicExpression) = sexp.Use(fun ptr -> fn ptr)


/// Functions for working with R symbolic expressions.
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix); NoComparison; NoEquality>]
module SymbolicExpression =

    type SexpType =
        | Nil
        | Symbol
        | Pairlist
        | Closure
        | Environment
        | Promise
        | Language
        | Special
        | Builtin
        | Char
        | LogicalVector
        | IntegerVector
        | RealVector
        | ComplexVector
        | CharacterVector
        | DotDotDot
        | Any
        | RawVector
        | List

    let typeAsInt =
        function
        | Nil -> 0
        | Symbol -> 1
        | Pairlist -> 2
        | Closure -> 3
        | Environment -> 4
        | Promise -> 5
        | Language -> 6
        | Special -> 7
        | Builtin -> 8
        | Char -> 9
        | LogicalVector -> 10
        | IntegerVector -> 13
        | RealVector -> 14
        | ComplexVector -> 15
        | CharacterVector -> 16
        | DotDotDot -> 17
        | Any -> 18
        | RawVector -> 24
        | List -> 19

    /// Returns true if both symbolic expressions point to the
    /// same R object instance.
    let areSame (a: SymbolicExpression) (b: SymbolicExpression) : bool =
        a.EngineId = b.EngineId
        && a.Use(fun ptrA ->
            b.Use(fun ptrB -> ptrA = ptrB))

    open Operators

    let isPromise (api: NativeApi.Types.TypesApi) sexp =
        not (
            api.isNull.Invoke @@! sexp <> 0
            || api.isSymbol.Invoke @@! sexp <> 0
            || api.isEnvironment.Invoke @@! sexp <> 0
            || api.isFunction.Invoke @@! sexp <> 0
            || api.isLanguage.Invoke @@! sexp <> 0
            || api.isPairList.Invoke @@! sexp <> 0
            || api.isExpression.Invoke @@! sexp <> 0
            || api.isVector.Invoke @@! sexp <> 0
        )

    let isNil (engine:RInterop.RInstance) (sexp: SymbolicExpression) =
        let r = sexp.Use(fun ptr -> engine.invokeInt(fun e -> if ptr = e.Api.nilValue then 1 else 0))
        if r = 1 then true else false

    let isMissingArg (engine:RInterop.RInstance) (sexp: SymbolicExpression) =
        let r = sexp.Use(fun ptr -> engine.invokeInt(fun e -> if ptr = e.Api.missingArg then 1 else 0))
        if r = 1 then true else false

    let isUnbound (engine:RInterop.RInstance) (sexp: SymbolicExpression) =
        let r = sexp.Use(fun ptr -> engine.invokeInt(fun e -> if ptr = e.Api.unboundVal then 1 else 0))
        if r = 1 then true else false

    let getType (engine: RBridge.RInterop.RInstance) (sexp: SymbolicExpression) : SexpType =
        if engine.invokeInt (fun e -> sexp.Use(fun ptr -> e.Api.typeof.isNull.Invoke ptr)) <> 0 then
            Nil
        elif engine.invokeInt (fun e -> e.Api.typeof.isSymbol.Invoke @@! sexp) <> 0 then
            Symbol
        elif engine.invokeInt (fun e -> e.Api.typeof.isLanguage.Invoke @@! sexp) <> 0 then
            Language
        elif engine.invokeInt (fun e -> e.Api.typeof.isPairList.Invoke @@! sexp) <> 0 then
            Pairlist
        elif engine.invokeInt (fun e -> e.Api.typeof.isFunction.Invoke @@! sexp) <> 0 then
            if engine.invokeInt (fun e -> e.Api.typeof.isPrimitive.Invoke @@! sexp) <> 0 then
                let t = sexp.Use(fun sexp -> engine.invokeInt (NativeApi.typeOf sexp))

                if t = 7 then Special
                elif t = 8 then Builtin
                else Any // Shouldn't happen
            else
                Closure
        elif engine.invokeInt(fun e-> e.Api.typeof.isEnvironment.Invoke @@! sexp)
             <> 0 then
            Environment
        elif engine.invokeInt(fun e-> e.Api.typeof.isLogical.Invoke @@! sexp) <> 0 then
            LogicalVector
        elif engine.invokeInt(fun e-> e.Api.typeof.isInteger.Invoke @@! sexp) <> 0 then
            IntegerVector
        elif engine.invokeInt(fun e-> e.Api.typeof.isReal.Invoke @@! sexp) <> 0 then
            RealVector
        elif engine.invokeInt(fun e-> e.Api.typeof.isComplex.Invoke @@! sexp) <> 0 then
            ComplexVector
        elif engine.invokeInt(fun e-> e.Api.typeof.isString.Invoke @@! sexp) <> 0 then
            CharacterVector
        elif engine.invokeInt(fun e-> e.Api.typeof.isList.Invoke @@! sexp) <> 0 then
            Pairlist
        elif engine.invokeInt(fun e-> e.Api.typeof.isExpression.Invoke @@! sexp) <> 0 then
            List
        elif sexp.Use(fun sexp -> engine.invokeInt (NativeApi.typeOf sexp)) = 9 then
            Char
        elif engine.invokeInt(fun e -> if isPromise e.Api.typeof sexp then 1 else 0) = 1 then
            Promise
        else
            let t = sexp.Use(fun sexp -> engine.invokeInt (NativeApi.typeOf sexp))
            match t with
            | 13 -> IntegerVector // for factors.
            | 19 -> List
            | _ -> Any

    let isVector engine sexp =
        match getType engine sexp with
        | IntegerVector
        | RealVector
        | LogicalVector
        | CharacterVector
        | ComplexVector
        | RawVector -> true
        | _ -> false

    let length engine (sexp: SymbolicExpression) = sexp.Use(fun s -> NativeApi.length s engine)

    let tryGetAttribute
        (sexp: SymbolicExpression)
        (name: string)
        (engine: RInterop.RInstance)
        : SymbolicExpression option =
        use sym = NativeApi.install name |> engine.invoke
        sexp.Use(fun sexp ->
            sym.Use(fun sym ->
                engine.invokeOption(fun e ->
                    let r = NativeApi.getAttribute sexp sym e
                    if r = e.Api.nilValue then 0n else r
                )
            )
        )

    let setAttribute
        (engine: RInterop.RInstance)
        (sexp: SymbolicExpression)
        (name: string)
        (value: SymbolicExpression)
        : unit =

        use sym = NativeApi.install name |> engine.invoke
        sexp.Use(fun sexp ->
            sym.Use(fun sym ->
                value.Use(fun value ->
                    NativeApi.setAttribute sexp sym value |> engine.invokeUnit                
                )
            )
        )

    let print (engine: RInterop.RInstance) (sexp: SymbolicExpression) =
        sexp.Use(fun sexp -> engine.invokeUnit(NativeApi.printVal sexp))

    let getVectorElement
        (engine: RInterop.RInstance)
        (sexp: SymbolicExpression)
        (index: int)
        : SymbolicExpression =
        match getType engine sexp with
        | LogicalVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.logicalPointer @@@ sexp)

            let value =
                Marshal.ReadInt32(ptr, index * sizeof<int>)

            let out =
                engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt LogicalVector, 1))

            let outPtr = engine.invokeIntPtr(fun e -> e.Api.pointers.logicalPointer @@@ out)
            Marshal.WriteInt32(outPtr, 0, value)
            out

        | IntegerVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.integerPointer @@@ sexp)

            let value =
                Marshal.ReadInt32(ptr, index * sizeof<int>)

            let out =
                NativeApi.allocVector (typeAsInt IntegerVector) 1 |> engine.invoke

            let outPtr = engine.invokeIntPtr(fun e -> e.Api.pointers.integerPointer @@@ out)
            Marshal.WriteInt32(outPtr, 0, value)
            out

        | RealVector ->
            let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ sexp)

            let bits =
                Marshal.ReadInt64(ptr, index * sizeof<int64>)

            let value =
                System.BitConverter.Int64BitsToDouble bits

            let out =
                engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt RealVector, 1))

            let outPtr = engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ out)
            Marshal.WriteInt64(outPtr, 0, System.BitConverter.DoubleToInt64Bits value)
            out

        | ComplexVector ->
            let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ sexp)
            let realBits = Marshal.ReadInt64(ptr, index * 16)
            let imagBits = Marshal.ReadInt64(ptr, index * 16 + 8)

            let out =
                engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt ComplexVector, 1))

            let outPtr = engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ out)
            Marshal.WriteInt64(outPtr, 0, realBits)
            Marshal.WriteInt64(outPtr, 8, imagBits)
            out

        | CharacterVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.stringPointer @@@ sexp)
            Marshal.ReadIntPtr(ptr, index * System.IntPtr.Size)
            |> SymbolicExpression.Create engine.engineId engine.protect engine.unprotect

        | RawVector ->
            let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.charPointer @@@ sexp)
            let value = Marshal.ReadByte(ptr, index)

            let out =
                engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt RawVector, 1))

            let outPtr = engine.invokeIntPtr(fun e -> e.Api.pointers.charPointer @@@ out)
            Marshal.WriteByte(outPtr, 0, value)
            out

        // Expression vector:
        | List ->
            engine.invoke(fun e -> sexp.Use(fun s -> e.Api.list.getVectorElement.Invoke(s, index)))

        | s -> failwithf "Could not get vector element of type: %A" s

    let setVectorElement
        (engine: RInterop.RInstance)
        (vector: SymbolicExpression)
        (index: int)
        (value: SymbolicExpression)
        : unit =

        match getType engine vector with

        // Logical vector
        | LogicalVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.logicalPointer @@@ vector)

            let vptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.logicalPointer @@@ value)

            let v = Marshal.ReadInt32(vptr, 0)
            Marshal.WriteInt32(ptr, index * sizeof<int>, v)

        // Integer vector
        | IntegerVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.integerPointer @@@ vector)

            let vptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.integerPointer @@@ value)

            let v = Marshal.ReadInt32(vptr, 0)
            Marshal.WriteInt32(ptr, index * sizeof<int>, v)

        // Real vector
        | RealVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ vector)

            let vptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ value)

            let bits = Marshal.ReadInt64(vptr, 0)
            Marshal.WriteInt64(ptr, index * sizeof<int64>, bits)

        // Complex vector
        | ComplexVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ vector)

            let vptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ value)

            let realBits = Marshal.ReadInt64(vptr, 0)
            let imagBits = Marshal.ReadInt64(vptr, 8)
            Marshal.WriteInt64(ptr, index * 16, realBits)
            Marshal.WriteInt64(ptr, index * 16 + 8, imagBits)

        // Character vector (STRSXP)
        | CharacterVector ->
            engine.invokeUnit(fun e ->
                vector.Use(fun vec ->
                    value.Use(fun va ->
                        e.Api.list.setStringElement.Invoke(vec, index, va)
                    )
                )
            )

        // Raw vector
        | RawVector ->
            let ptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.charPointer @@@ vector)

            let vptr =
                engine.invokeIntPtr(fun e -> e.Api.pointers.charPointer @@@ value)

            let b = Marshal.ReadByte(vptr, 0)
            Marshal.WriteByte(ptr, index, b)

        // VECSXP / EXPRSXP
        | List ->
            vector.Use(fun vec ->
                value.Use(fun va ->

                    engine.invoke(fun e -> e.Api.list.setVectorElement.Invoke(vec, index, va))
                    |> ignore
                )
            )

        | t -> failwithf "Cannot set element of type: %A" t
