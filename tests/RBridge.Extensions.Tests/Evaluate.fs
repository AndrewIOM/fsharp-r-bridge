module EnvironmentTests

open Expecto
open RBridge
open RBridge.Extensions
open SExpTests

[<Tests>]
let environmentTests =
    testList
        "Environment"
        [

          testCase "globalEnv is an environment"
          <| fun _ ->
              let env = Environment.globalEnv engine.Value

              let t =
                  SymbolicExpression.getType engine.Value env.Sexp

              Expect.equal t SymbolicExpression.Environment "globalEnv should be an environment"

          testCase "ofNamespace loads base namespace"
          <| fun _ ->
              let baseNs =
                  Environment.ofNamespace engine.Value "base"

              let t =
                  SymbolicExpression.getType engine.Value baseNs.Sexp

              Expect.equal t SymbolicExpression.Environment "getNamespace('base') should return an environment"

          testCase "ofPackage loads correct environment"
          <| fun _ ->
              let dsEnv =
                  Environment.ofPackage engine.Value "datasets"

              let t =
                  SymbolicExpression.getType engine.Value dsEnv.Sexp

              Expect.equal t SymbolicExpression.Environment "getNamespace('base') should return an environment"

              use mtCars =
                Environment.tryGetValue engine.Value dsEnv "mtcars"
                |> fun m -> Expect.wantSome m "Could not find mtcars"
              
              SymbolicExpression.print engine.Value mtCars
              let carType = SymbolicExpression.getType engine.Value mtCars
              Expect.equal carType SymbolicExpression.List "mtcars should have sexp type list"


          testCase "createEmpty creates an environment"
          <| fun _ ->
              let env = Environment.createEmpty engine.Value

              let t =
                  SymbolicExpression.getType engine.Value env.Sexp

              Expect.equal t SymbolicExpression.Environment "new.env() should return an environment"

          testCase "createEmpty environments are unique"
          <| fun _ ->
              let a = Environment.createEmpty engine.Value
              let b = Environment.createEmpty engine.Value
              Expect.isFalse (SymbolicExpression.areSame a.Sexp b.Sexp) "The environments were the same"

          testCase "ofSExp recognises environments"
          <| fun _ ->
              let env = Environment.globalEnv engine.Value

              match Environment.ofSExp engine.Value env.Sexp with
              | Some _ -> () // OK
              | None -> failtest "ofSExp should return Some for environment"

          testCase "ofSExp rejects non-environments"
          <| fun _ ->
              use str =
                  Create.stringVector engine.Value [ Some "hello" ]

              match Environment.ofSExp engine.Value str with
              | None -> ()
              | Some _ -> failtest "ofSExp should return None for non-environment"

          testProperty "Lookup of bound symbol always returns Some"
          <| fun value ->
              let env = Environment.createEmpty engine.Value
              use eSym = NativeApi.install "env" |> engine.Value.invoke

              use globEnv = engine.Value.invoke(fun e -> e.Api.globalEnv)
              eSym.Use(fun eSym ->
                env.Sexp.Use(fun env ->
                    globEnv.Use(fun globEnv ->
                    NativeApi.defineVar eSym env globEnv |> engine.Value.invokeUnit
                    |> ignore
                    )
                )
              )

              Evaluate.tryEval
                  (sprintf "assign('x', %i, envir = env)" value)
                  (Environment.globalEnv engine.Value)
                  engine.Value
              |> ignore

              let found =
                  Environment.tryGetValue engine.Value env "x"

              match found with
              | None -> false
              | Some sexp ->
                  SymbolicExpression.getType engine.Value sexp
                  <> SymbolicExpression.Nil

          testProperty "Lookup of unknown symbol returns None"
          <| fun sym ->
              if
                  System.String.IsNullOrEmpty sym
                  || not (isSafeSymbolName sym)
              then
                  true
              else
                  let emptyEnv = Environment.globalEnv engine.Value
                  let v = Environment.tryGetValue engine.Value emptyEnv sym
                  v.IsNone

          ]

[<Tests>]
let evalTests =
    testList
        "Evaluation of expressions"
        [

            testCase "eval returns numeric type for 1+1"
            <| fun _ ->
                let glob = Environment.globalEnv engine.Value

                let x = Evaluate.tryEval "1+1" glob engine.Value

                let sexp =
                    Evaluate.tryEval "1+1" glob engine.Value
                    |> Result.toOption
                    |> Option.get

                let t =
                    SymbolicExpression.getType engine.Value sexp

                Expect.equal t SymbolicExpression.RealVector "eval should not return a promise"
            
                let r =
                    sexp |> Extract.extractFloatArray engine.Value

                Expect.equal r [| Some 2. |] "1+1 = 2"


            testCase "Evaluations work in a parallel map" <| fun _ ->

              let glob = Environment.globalEnv engine.Value

              let x =
                [| 1 .. 100 |]
                |> Array.map(fun i -> 
                    Evaluate.tryEval (sprintf "sin(%i+1)" i) glob engine.Value
                    |> Result.toOption
                    |> Option.defaultWith(fun _ -> failwith "no result")
                    |> Extract.extractFloatArray engine.Value )

              let y =
                [| 1 .. 100 |]
                |> Array.Parallel.map(fun i ->
                    Evaluate.tryEval (sprintf "sin(%i+1)" i) glob engine.Value
                    |> Result.toOption
                    |> Option.defaultWith(fun _ -> failwith "no result")
                    |> Extract.extractFloatArray engine.Value )
              
              Expect.equal x y "Array was different when run in parallel mapping"              

            testCase "Errors in R eval return Error with actual error message" <| fun _ ->
                let glob = Environment.globalEnv engine.Value
                match Evaluate.tryEval "eval(ls(loadNamespace('base')$.__NAMESPACE__.$lazydata))" glob engine.Value with
                | Ok _ -> failwith "Expected an error, as 'base' has no lazy data"
                | Error e -> Expect.stringContains e "using 'as.environment(NULL)' is defunct" "Error did not contains substance"

            testCase "NULL return in R return a null without crashing" <| fun _ ->
                let glob = Environment.globalEnv engine.Value
                match Evaluate.tryEval "NULL" glob engine.Value with
                | Ok expr ->
                    Expect.equal
                        (SymbolicExpression.getType engine.Value expr)
                        SymbolicExpression.SexpType.Nil
                        "NULL did not evaluate to a null sexp"
                | Error _ -> failwith "Expected an OK result"
         ]
