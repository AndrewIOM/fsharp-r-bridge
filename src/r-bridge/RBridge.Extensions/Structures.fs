namespace RBridge.Extensions

open RBridge
open RBridge.SymbolicExpression
open RBridge.Operators

/// R pairlists are LISP-style linked lists that have been largely
/// superseded in user-facing code with R lists. Pairlist construction
/// is used internally in RBridge for constructing function arguments.
module PairList =

    let rec build (engine: RInterop.RInstance) (args: (string option * SymbolicExpression) list) =
        match args with
        | [] -> NativeApi.nilValue |> engine.invoke
        | (name, value) :: rest ->
            use tail = build engine rest

            let node =
                value.Use(fun value ->
                    tail.Use(fun tail ->
                        engine.invoke(fun e -> e.Api.construct.cons.Invoke(value, tail))
                    )
                )

            node.Use(fun node ->
                match name with
                | Some name ->
                    use sym = engine.invoke(fun e -> e.Api.symbol.install.Invoke name)
                    engine.invokeUnit(fun e -> e.Api.linkedLists.setTag node @@^ sym)
                | None ->
                    engine.invokeUnit(fun e -> e.Api.linkedLists.setTag node e.Api.nilValue)
            )

            node

    let rec read (engine: RInterop.RInstance) (sexp: SymbolicExpression) : (string option * SymbolicExpression) list =

        if SymbolicExpression.isNil engine sexp then
            []
        else
            use tag = engine.invoke(fun e -> e.Api.linkedLists.getTag @@@ sexp)
            let nameOpt =
                match tag with
                | t when SymbolicExpression.isNil engine t -> None
                | t when SymbolicExpression.getType engine t = Symbol ->
                    Some <| Extract.extractSymbol engine t
                | _ -> None

            let car = engine.invoke(fun e -> e.Api.linkedLists.getCar @@@ sexp)
            let cdr = engine.invoke(fun e -> e.Api.linkedLists.getCdr @@@ sexp)
            (nameOpt, car) :: read engine cdr


module Attributes =

    /// Gets the names of a named vector, otherwise returns None.
    let tryNames engine sexp : string option [] option =
        match tryGetAttribute sexp "names" engine with
        | None -> None
        | Some namesSexp ->
            match getType engine namesSexp with
            | CharacterVector ->
                Some
                <| Extract.extractStringArray engine namesSexp
            | _ -> None


module Lists =
    
    open System
    open System.Runtime.InteropServices

    let getListItem (engine: RInterop.RInstance) index (sexp: SymbolicExpression) =
        let ptr =
            engine.invokeIntPtr(fun e -> e.Api.pointers.vectorPointer @@@ sexp)

        let elemPtr =
            Marshal.ReadIntPtr(ptr, index * IntPtr.Size)

        SymbolicExpression.Create engine.engineId engine.protect engine.unprotect elemPtr

    let getListItemByName engine (name: string) sexp =
        let names =
            Attributes.tryNames engine sexp
            |> Option.defaultValue [||]

        let idx = names |> Array.findIndex ((=) (Some name))
        getListItem engine idx sexp


/// Convenience functions for evaluating R code and calling
/// R functions.
module Evaluate =

    /// Extract an error message from a returned error pointer.
    let internal extractError (engine: RInterop.RInstance) =
        let bufPtr = engine.invokeIntPtr (fun e -> e.Api.eval.errorBuffer.Invoke())
        if bufPtr = 0n then "R evaluation error (no error provided)"
        else 
            match System.Runtime.InteropServices.Marshal.PtrToStringUTF8 bufPtr with
            | null -> ""
            | s -> s.Trim()

    let tryEval' (expr: SymbolicExpression) (env: REnvironment) (engine: RInterop.RInstance) =
        let mutable err = 0
        let resultPtr =
            expr.Use(fun expr ->
                env.Sexp.Use(fun env ->
                    engine.invokeOption(fun e -> e.Api.eval.tryEval.Invoke(expr, env, &err))
                )
            )
        
        match err, resultPtr with
        | 0, Some sexp -> Ok sexp
        | 0, None -> Error "R failed to eval without an error."
        | _, Some sexp ->
            (sexp :> System.IDisposable).Dispose()
            extractError engine |> Error
        | _, None -> extractError engine |> Error

    /// Evaluate raw R code in the R engine. The code must contain
    /// only a single expression, not multiple expressions.
    let tryEval (code: string) (env: REnvironment) (engine: RInterop.RInstance) =
        use strVec = Create.stringVector engine [| Some code |]
        let mutable status =
            NativeApi.Evaluate.ParseStatus.PARSE_NULL
        use exprVec =
            strVec.Use(fun strVec ->
                engine.invoke(fun e ->
                    e.Api.eval.parseVector.Invoke(strVec, -1, &status, NativeApi.nilValue e))
            )
        if status <> NativeApi.Evaluate.ParseStatus.PARSE_OK then
            failwithf "Parse error (%A) in expression: %s" status code
        exprVec.Use(fun exprVec ->
            if NativeApi.length exprVec |> engine.invokeInt <> 1 then
                failwith "The code contained multiple expressions, when only one is permitted here."
        )
    
        use firstExpr =
            SymbolicExpression.getVectorElement engine exprVec 0

        tryEval' firstExpr env engine

    /// Call a function with named and / or unnamed arguments, formatted as a
    /// paired list.
    let tryCall
        (rEnv: REnvironment)
        (fn: SymbolicExpression)
        (args: (string option * SymbolicExpression) list)
        (engine: RInterop.RInstance)
        : Result<SymbolicExpression, string> =
        use pairlist = PairList.build engine args

        use callPtr =
            engine.invoke(fun e -> e.Api.construct.allocLang.Invoke(List.length args + 1))

        callPtr.Use(fun callPtr ->
            fn.Use(fun fn -> engine.invokeUnit(fun e -> e.Api.linkedLists.setCar callPtr fn))
            pairlist.Use(fun pairlist -> engine.invokeUnit(fun e -> e.Api.linkedLists.setCdr callPtr pairlist))
        )

        tryEval' callPtr rEnv engine


module Environment =

    /// Return a reference to the R global environment.
    let globalEnv (engine: RInterop.RInstance) =
        REnvironment <| (NativeApi.globalEnv |> engine.invoke)

    let ofNamespace (engine: RInterop.RInstance) namespaceName =
        use name =
            NativeApi.mkString namespaceName |> engine.invoke

        let nsPtr = engine.invoke(fun e -> e.Api.findNamespace.Invoke @@@ name)
        REnvironment nsPtr

    /// Convert a symbolic expression pointer to an environment, if it is one.
    let ofSExp engine sexp =
        match SymbolicExpression.getType engine sexp with
        | Environment -> REnvironment sexp |> Some
        | _ -> None

    let ofPackage (engine: RInterop.RInstance) (pkgName: string) =
        let code = sprintf "as.environment('package:%s')" pkgName
        Evaluate.tryEval code (globalEnv engine) engine
        |> Result.toOption
        |> Option.bind (ofSExp engine)
        |> Option.defaultWith (fun _ -> failwith "Error making new environment")

    let createEmpty (engine: RInterop.RInstance) =
        Evaluate.tryEval "new.env()" (globalEnv engine) engine
        |> Result.toOption
        |> Option.bind (ofSExp engine)
        |> Option.defaultWith (fun _ -> failwith "Error making new environment")

    /// Looks up a symbol by name within the specified environment.
    /// Returns None if not bound.
    /// Returns an R promise (Some) if bound. To obtain the true value,
    /// force the promise.
    let tryGetValue (engine: RInterop.RInstance) (env: REnvironment) (name: string) =
        use sym = NativeApi.install name |> engine.invoke

        use unboundVal = engine.invoke(fun e -> e.Api.unboundVal)
        let valuePtr =
            sym.Use(fun sym ->
                env.Sexp.Use(fun env ->
                    unboundVal.Use(fun unboundVal ->
                        NativeApi.getVarEx sym env false unboundVal |> engine.invoke
                    )
                )
            )

        if SymbolicExpression.isUnbound engine valuePtr then
            None
        else
            Some valuePtr


module Promise =

    /// Forces a promise to evaluate. If the expression is
    /// not a promise, passes through unmodified.
    let force (engine: RInterop.RInstance) sexp =
        match SymbolicExpression.getType engine sexp with
        | Promise ->
            if SymbolicExpression.isMissingArg engine sexp then
                failwith "Cannot force a missing argument"

            let globalEnv = Environment.globalEnv engine
            let forcedPtr =
                Evaluate.tryEval' sexp globalEnv engine
                |> Result.defaultWith (fun _ -> failwith "Could not force expression")

            forcedPtr
        | _ -> sexp


module Vector =

    let isNamedVector engine sexp =
        if isVector engine sexp then
            match tryGetAttribute sexp "names" engine with
            | Some _ -> true
            | None -> false
        else
            false

    let tryNames engine sexp = failwith "not finished"

module Classes =

    let tryGetClass engine sexp =
        SymbolicExpression.tryGetAttribute sexp "class" engine

    let getClasses (engine: RInterop.RInstance) sexp =
        match SymbolicExpression.tryGetAttribute sexp "class" engine with
        | None -> []
        | Some cl ->
            if SymbolicExpression.isNil engine cl then []
            else
                match SymbolicExpression.getType engine cl with
                | SymbolicExpression.CharacterVector ->
                    Extract.extractStringArray engine cl
                    |> Array.toList
                | _ -> []


module S4 =

    let isS4 (engine:RInterop.RInstance) (sexp: SymbolicExpression) =
        sexp.Use(fun sexp ->
            if engine.invokeInt(fun e -> e.Api.typeof.isS4.Invoke sexp) <> 0 then true else false
        )

    let tryGetSlotTypes engine sexpS4 =
        let globalEnv = Environment.globalEnv engine

        Classes.tryGetClass engine sexpS4
        |> Option.bind
            (fun className ->
                match getType engine className with
                | CharacterVector ->
                    let classNames =
                        Extract.extractStringArray engine className

                    classNames |> Seq.tryHead |> Option.flatten
                | _ -> None)
        |> Option.map (fun mainClass -> Evaluate.tryEval (sprintf "getClass('%s')" mainClass) globalEnv engine)
        |> Option.bind Result.toOption
        |> Option.bind (fun classDef -> SymbolicExpression.tryGetAttribute classDef "slots" engine)
        |> Option.bind
            (fun slotsSexp ->
                match getType engine slotsSexp with
                | CharacterVector ->
                    let names =
                        Vector.tryNames engine slotsSexp
                        |> Option.defaultValue [||]

                    let types =
                        Extract.extractStringArray engine slotsSexp

                    Some(Array.zip names types |> Map.ofArray)
                | _ -> None)

    let tryGetSlot (engine: RInterop.RInstance) (sexp: SymbolicExpression) slotName =
        use sym = NativeApi.install slotName |> engine.invoke

        let ptr =
            sexp.Use(fun sexp ->
                sym.Use(fun sym ->
                    NativeApi.getAttribute sexp sym |> engine.invoke
                )
            )

        if SymbolicExpression.isNil engine ptr then
            None
        else
            Some ptr

module S3 =

    let isS3 engine sexp =
        let hasClass = Classes.tryGetClass engine sexp |> Option.isSome
        let isS4 = S4.isS4 engine sexp
        hasClass && not isS4

module Dates =

    let isPosixDateTime engine sexp : bool =
        match SymbolicExpression.getType engine sexp with
        | RealVector ->
            let classes = Classes.getClasses engine sexp
            List.contains (Some "POSIXct") classes
        | _ -> false

    let isDate engine sexp =
        match SymbolicExpression.getType engine sexp with
        | RealVector ->
            let classes = Classes.getClasses engine sexp
            classes = [Some "Date"] || List.contains (Some "Date") classes
        | _ -> false

module Factor =

    let trylevels engine sexp =
        match SymbolicExpression.tryGetAttribute sexp "levels" engine with
        | Some levelSexp ->
            match SymbolicExpression.getType engine levelSexp with
            | CharacterVector -> Extract.extractStringArray engine levelSexp |> Array.toList |> Some
            | _ -> None
        | None -> None

    let isFactor engine sexp =
        if SymbolicExpression.getType engine sexp <> SymbolicExpression.IntegerVector then false
        else
            match trylevels engine sexp with
            | None -> false
            | Some _ ->
                let classes = Classes.getClasses engine sexp
                List.contains (Some "factor") classes


module Symbol =

    /// Assign a value to a named symbol in R.
    let setSymbol
        (name: string)
        (value: SymbolicExpression)
        (env: REnvironment)
        (engine: RInterop.RInstance)
        : unit =
        use sym = NativeApi.install name |> engine.invoke
        sym.Use(fun sym ->
            value.Use(fun value ->
                env.Sexp.Use(fun env ->
                    NativeApi.defineVar sym value env |> ignore
                )
            )
        )

    /// Capture the value of a symbol.
    let getSymbol (name: string) (env: REnvironment) (engine: RInterop.RInstance) : SymbolicExpression option =
        use sym = NativeApi.install name |> engine.invoke

        let v =
            sym.Use(fun sym ->
                env.Sexp.Use(fun env ->
                    NativeApi.getVar sym env |> engine.invoke
                )
            )

        if v.Use(fun v -> v = 0n) then
            None
        else
            Some v

module Closures =

    type DefaultValue =
        | Missing
        | Null
        | Literal of SymbolicExpression
        | Expression of SymbolicExpression

    type ArgKind =
        | Normal
        | VarArgs
        | Optional

    /// An argument to a closure in R
    type Formal = {
            Name: string
            Default: DefaultValue
            Kind: ArgKind }

    let classifyKind (name: string) (def: DefaultValue) =
        if name = "..." then
            VarArgs
        else
            match def with
            | Missing -> Normal
            | _ -> Optional

    /// Try and retrieve formals for a closure.
    let tryFormals (engine: RInterop.RInstance) closure =
        match SymbolicExpression.getType engine closure with
        | SymbolicExpression.Closure ->

            use formals = engine.invoke(fun e -> e.Api.closures.getFormals.Invoke @@@ closure)
            if SymbolicExpression.isNil engine formals
            then None
            else
                let raw = PairList.read engine formals
                raw
                |> List.choose (fun (nameOpt, defaultExpr) ->
                    nameOpt |> Option.map (fun name ->

                        let def =
                            if SymbolicExpression.isMissingArg engine defaultExpr then
                                Missing
                            else
                                match SymbolicExpression.getType engine defaultExpr with
                                | SymbolicExpression.Nil -> Null
                                | SymbolicExpression.IntegerVector
                                | SymbolicExpression.RealVector
                                | SymbolicExpression.LogicalVector
                                | SymbolicExpression.CharacterVector ->
                                    Literal defaultExpr
                                | _ ->
                                    Expression defaultExpr

                        let kind = classifyKind name def

                        { Name = name
                          Kind = kind
                          Default = def }))
                |> Some
        | _ -> None
