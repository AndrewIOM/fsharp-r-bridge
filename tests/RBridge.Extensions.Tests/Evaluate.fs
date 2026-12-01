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
              let sexp = SymbolicExpression.OfSexp engine.Value env.Pointer

              let t =
                  SymbolicExpression.getType engine.Value sexp

              Expect.equal t SymbolicExpression.Environment "globalEnv should be an environment"

          testCase "ofNamespace loads base namespace"
          <| fun _ ->
              let baseNs =
                  Environment.ofNamespace engine.Value "base"

              let sexp = SymbolicExpression.OfSexp engine.Value baseNs.Pointer

              let t =
                  SymbolicExpression.getType engine.Value sexp

              Expect.equal t SymbolicExpression.Environment "getNamespace('base') should return an environment"

          testCase "ofPackage loads correct environment"
          <| fun _ ->
              let dsEnv =
                  Environment.ofPackage engine.Value "datasets"

              let sexp = SymbolicExpression.OfSexp engine.Value dsEnv.Pointer

              let t =
                  SymbolicExpression.getType engine.Value sexp

              Expect.equal t SymbolicExpression.Environment "getNamespace('base') should return an environment"

              let mtCars =
                Environment.tryGetValue engine.Value dsEnv "mtcars"
                |> fun m -> Expect.wantSome m "Could not find mtcars"
              
              SymbolicExpression.print engine.Value mtCars
              let carType = SymbolicExpression.getType engine.Value mtCars
              Expect.equal carType SymbolicExpression.List "mtcars should have sexp type list"


          testCase "createEmpty creates an environment"
          <| fun _ ->
              let env = Environment.createEmpty engine.Value
              let sexp = SymbolicExpression.OfSexp engine.Value env.Pointer

              let t =
                  SymbolicExpression.getType engine.Value sexp

              Expect.equal t SymbolicExpression.Environment "new.env() should return an environment"

          testCase "createEmpty environments are unique"
          <| fun _ ->
              let a = Environment.createEmpty engine.Value
              let b = Environment.createEmpty engine.Value
              Expect.notEqual a.Pointer b.Pointer "The environments were the same"

          testCase "ofSExp recognises environments"
          <| fun _ ->
              let env = Environment.globalEnv engine.Value
              let sexp = SymbolicExpression.OfSexp engine.Value env.Pointer

              match Environment.ofSExp engine.Value sexp with
              | Some _ -> () // OK
              | None -> failtest "ofSExp should return Some for environment"

          testCase "ofSExp rejects non-environments"
          <| fun _ ->
              let str =
                  Create.stringVector engine.Value [ Some "hello" ]

              match Environment.ofSExp engine.Value str with
              | None -> ()
              | Some _ -> failtest "ofSExp should return None for non-environment"

          testProperty "Lookup of bound symbol always returns Some"
          <| fun value ->
              let env = Environment.createEmpty engine.Value
              let eSym = NativeApi.install "env" |> engine.Value.invoke

              let globEnv = engine.Value.invoke(fun e -> e.Api.globalEnv)
              NativeApi.defineVar eSym env.Pointer globEnv |> engine.Value.invoke
              |> ignore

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


         ]
