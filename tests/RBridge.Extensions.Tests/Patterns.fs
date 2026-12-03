module PatternTests

open Expecto
open RBridge.Extensions
open SExpTests

[<Tests>]
let patterns =
    testList "Pattern matching" [

        testCase "S4 object" <| fun _ ->
            let env = Environment.globalEnv engine.Value
            let _ = Evaluate.tryEval "setClass('testclass', representation(foo='character', bar='integer'))" env engine.Value
            use s4 = Expect.wantOk (Evaluate.tryEval "new('testclass', foo='s4', bar=1:4)" env engine.Value) "Could not make S4 object"

            match s4 with
            | ActivePatterns.S4Object engine.Value _ -> ()
            | _ ->
                failwith "Did not match S4 object"

    ]