namespace RBridge.Extensions

open RBridge
open RBridge.SymbolicExpression

/// R pairlists are LISP-style linked lists that have been largely
/// superseded in user-facing code with R lists. Pairlist construction
/// is used internally in RBridge for constructing function arguments.
module PairList =

    let rec build (engine: RInterop.RInstance) (args: (string option * SymbolicExpression) list) =
        match args with
        | [] -> NativeApi.nilValue |> engine.invoke
        | (name, value) :: rest ->
            let tail = build engine rest

            let node =
                engine.invoke(fun e -> e.Api.construct.cons.Invoke(value.Handle, tail))

            match name with
            | Some name ->
                let sym = engine.invoke(fun e -> e.Api.symbol.install.Invoke name)
                engine.invokeUnit(fun e -> e.Api.linkedLists.setTag node sym)
            | None ->
                engine.invokeUnit(fun e -> e.Api.linkedLists.setTag node e.Api.nilValue)

            node

    let rec read (engine: RInterop.RInstance) (sexp: SymbolicExpression) : (string option * SymbolicExpression) list =

        if sexp.Handle = engine.invoke(fun e -> e.Api.nilValue) then
            []
        else
            let tag = engine.invoke(fun e -> e.Api.linkedLists.getTag sexp.Handle)
            let tagExpr = SymbolicExpression.OfSexp engine tag
            let nameOpt =
                match tagExpr with
                | t when t.Handle = engine.invoke(fun e -> e.Api.nilValue) -> None
                | t when SymbolicExpression.getType engine t = Symbol ->
                    Some <| Extract.extractSymbol engine t
                | _ -> None

            let carPtr = engine.invoke(fun e -> e.Api.linkedLists.getCar sexp.Handle)
            let cdrPtr = engine.invoke(fun e -> e.Api.linkedLists.getCdr sexp.Handle)
            let value = SymbolicExpression.OfSexp engine carPtr
            let cdrExpr = SymbolicExpression.OfSexp engine cdrPtr
            (nameOpt, value) :: read engine cdrExpr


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
            engine.invoke(fun e -> e.Api.pointers.vectorPointer sexp.Handle)

        let elemPtr =
            Marshal.ReadIntPtr(ptr, index * IntPtr.Size)

        SymbolicExpression.OfSexp engine elemPtr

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
    let internal extractError (engine: RInterop.RInstance) errPtr =
        if errPtr = 0n then "R evaluation error (no error provided)"
        else
            let errorExpr = SymbolicExpression.OfSexp engine errPtr
            let t = SymbolicExpression.getType engine errorExpr
            let msgExpr = Lists.getListItemByName engine "message" errorExpr
            match getType engine msgExpr with
            | CharacterVector ->
                Extract.extractStringArray engine msgExpr
                |> Seq.tryHead
                |> Option.bind id
                |> Option.defaultValue "R evaluation error"
            | _ -> "R evaluation error"

    let tryEval' expr env (engine: RInterop.RInstance) =
        let mutable err = 0
        let resultPtr =
            engine.invoke(fun e -> e.Api.eval.tryEval.Invoke(expr, env, &err))
        if err <> 0 then
            Error resultPtr
        else
            Ok resultPtr

    /// Evaluate raw R code in the R engine. The code must contain
    /// only a single expression, not multiple expressions.
    let tryEval (code: string) (env: REnvironment) (engine: RInterop.RInstance) =
        let strVec = Create.stringVector engine [| Some code |]

        let mutable status =
            NativeApi.Evaluate.ParseStatus.PARSE_NULL

        let exprVec =
            engine.invoke(fun e -> e.Api.eval.parseVector.Invoke(strVec.Handle, -1, &status, NativeApi.nilValue e))
        let exprVecExpr = SymbolicExpression.OfSexp engine exprVec

        if status <> NativeApi.Evaluate.ParseStatus.PARSE_OK then
            failwithf "Parse error (%A) in expression: %s" status code

        if NativeApi.length exprVec |> engine.invokeInt <> 1 then
            failwith "The code contained multiple expressions, when only one is permitted here."

        // Extract the first (and only) parsed expression from the VECSXP,
        // as a EXPRSXP:
        let firstExpr =
            SymbolicExpression.getVectorElement engine exprVecExpr 0

        match tryEval' firstExpr.Handle env.Pointer engine with
        | Ok ptr -> SymbolicExpression.OfSexp engine ptr |> Ok
        | Error errPtr -> extractError engine errPtr |> Error

    /// Call a function with named and / or unnamed arguments, formatted as a
    /// paired list.
    let tryCall
        (rEnv: REnvironment)
        (fn: SymbolicExpression)
        (args: (string option * SymbolicExpression) list)
        (engine: RInterop.RInstance)
        : Result<SymbolicExpression, string> =
        let pairlist = PairList.build engine args

        let callPtr =
            engine.invoke(fun e -> e.Api.construct.allocLang.Invoke(List.length args + 1))

        engine.invokeUnit(fun e -> e.Api.linkedLists.setCar callPtr fn.Handle)
        engine.invokeUnit(fun e -> e.Api.linkedLists.setCdr callPtr pairlist)

        match tryEval' callPtr rEnv.Pointer engine with
        | Ok ptr -> SymbolicExpression.OfSexp engine ptr |> Ok
        | Error errPtr -> extractError engine errPtr |> Error


module Promise =

    /// Forces a promise to evaluate. If the expression is
    /// not a promise, passes through unmodified.
    let force (engine: RInterop.RInstance) sexp =
        match SymbolicExpression.getType engine sexp with
        | Promise ->
            if sexp.Handle = engine.invoke(fun e -> e.Api.missingArg) then
                failwith "Cannot force a missing argument"

            let globalEnv = engine.invoke(fun e -> e.Api.globalEnv)
            let forcedPtr =
                Evaluate.tryEval' sexp.Handle globalEnv engine
                |> Result.defaultWith (fun _ -> failwith "Could not force expression")

            SymbolicExpression.OfSexp engine forcedPtr
        | _ -> sexp


module Environment =

    /// Return a reference to the R global environment.
    let globalEnv (engine: RInterop.RInstance) =
        REnvironment <| (NativeApi.globalEnv |> engine.invoke)

    let ofNamespace (engine: RInterop.RInstance) namespaceName =
        let name =
            NativeApi.mkString namespaceName |> engine.invoke

        let nsPtr = engine.invoke(fun e -> e.Api.findNamespace.Invoke name)
        REnvironment nsPtr

    /// Convert a symbolic expression pointer to an environment, if it is one.
    let ofSExp engine sexp =
        match SymbolicExpression.getType engine sexp with
        | Environment -> REnvironment sexp.Handle |> Some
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
        let sym = NativeApi.install name |> engine.invoke

        let unboundVal = engine.invoke(fun e -> e.Api.unboundVal)
        let valuePtr =
            NativeApi.getVarEx sym env.Pointer false unboundVal |> engine.invoke

        if valuePtr = unboundVal then
            None
        else
            Some <| SymbolicExpression.OfSexp engine valuePtr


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
            if cl.Handle = engine.invoke(fun e -> e.Api.nilValue) then []
            else
                match SymbolicExpression.getType engine cl with
                | SymbolicExpression.CharacterVector ->
                    Extract.extractStringArray engine cl
                    |> Array.toList
                | _ -> []


module S4 =

    let isS4 (engine:RInterop.RInstance) (sexp: SymbolicExpression) =
        if engine.invoke(fun e -> e.Api.typeof.isS4.Invoke sexp.Handle) <> 0 then true else false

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
        let sym = NativeApi.install slotName |> engine.invoke

        let ptr =
            NativeApi.getAttribute sexp.Handle sym |> engine.invoke

        if ptr = engine.invoke(fun e -> e.Api.nilValue) then
            None
        else
            Some <| SymbolicExpression.OfSexp engine ptr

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
        let sym = NativeApi.install name |> engine.invoke
        NativeApi.defineVar sym 0n env.Pointer |> ignore

    /// Capture the value of a symbol.
    let getSymbol (name: string) (env: REnvironment) (engine: RInterop.RInstance) : SymbolicExpression option =
        let sym = NativeApi.install name |> engine.invoke

        let v =
            NativeApi.getVar sym env.Pointer |> engine.invoke

        if v = 0n then
            None
        else
            Some <| SymbolicExpression.OfSexp engine v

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

            let formalsPtr = engine.invoke(fun e -> e.Api.closures.getFormals.Invoke closure.Handle)
            if formalsPtr = engine.invoke(fun e -> e.Api.nilValue)
            then None
            else
                let formals = SymbolicExpression.OfSexp engine formalsPtr
                let raw = PairList.read engine formals
                raw
                |> List.choose (fun (nameOpt, defaultExpr) ->
                    nameOpt |> Option.map (fun name ->

                        let def =
                            if defaultExpr.Handle = engine.invoke(fun e -> e.Api.missingArg) then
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
