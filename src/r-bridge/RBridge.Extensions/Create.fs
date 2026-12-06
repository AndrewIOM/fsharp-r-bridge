namespace RBridge.Extensions

open System
open System.Runtime.InteropServices
open RBridge
open RBridge.SymbolicExpression
open RBridge.Operators

/// NA values used by R in its atomic types.
module NAs =

    let intNa = -2147483648

/// Functions for creating R values from .NET values.
module Create =

    let stringVector (engine: RInterop.RInstance) (strings: string option seq) : SymbolicExpression =
        let vec = engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt CharacterVector, Seq.length strings))
        for i = 0 to Seq.length strings - 1 do
            use char =
                match Seq.item i strings with
                | Some s -> engine.invoke(fun e -> e.Api.symbol.mkChar.Invoke s)
                | None -> engine.invoke(fun e -> e.Api.naString)

            SymbolicExpression.setVectorElement engine vec i char

        vec

    /// Create an integer vector in R, where F# None values correspond
    /// to R's internal representation of NA.
    let intVector (engine: RInterop.RInstance) ints : SymbolicExpression =
        let xs = Seq.toArray ints
        let n = Array.length xs
        let vec = engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt IntegerVector, n))

        let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.integerPointer @@@ vec)

        for idx = 0 to n - 1 do
            let value =
                match xs[idx] with
                | None -> NAs.intNa
                | Some v -> v
            Marshal.WriteInt32(ptr, idx * sizeof<int>, value)

        vec

    /// Create a real numeric vector in R, where F# None values correspond
    /// to NAs in R.
    let realVector (engine: RInterop.RInstance) floats : SymbolicExpression =
        let vec =
            engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt RealVector, Seq.length floats))

        let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.realPointer @@@ vec)

        for i = 0 to Seq.length floats - 1 do
            let bits =
                match Seq.item i floats with
                | None -> BitConverter.DoubleToInt64Bits (engine.invokeFloat(fun e -> e.Api.naReal))
                | Some x ->  BitConverter.DoubleToInt64Bits x

            Marshal.WriteInt64(ptr, i * sizeof<int64>, bits)

        vec

    let setAttrib' (vec: SymbolicExpression) (cls: SymbolicExpression) (value: SymbolicExpression) (e: RInterop.RInstance) =
        vec.Use(fun vec ->
            cls.Use(fun cls ->
                value.Use(fun dateClass ->
                    e.invokeUnit(fun e -> e.Api.attribute.setAttrib.Invoke(vec, cls, dateClass))
                )
            )
        )


    let dateVector (engine: RInterop.RInstance) (dates: RDate option seq) =
        let dayOffsets =
            dates |> Seq.map (Option.map (fun d -> float d.DaysSinceEpoch))

        let vec = realVector engine dayOffsets
        use cls = NativeApi.install "class" |> engine.invoke
        use dateClass = NativeApi.mkString "Date" |> engine.invoke
        setAttrib' vec cls dateClass engine

        vec

    let dateTimeVector (engine: RInterop.RInstance) (values: RDateTime option seq) : SymbolicExpression =
        let seconds = values |> Seq.map (Option.map (fun d -> d.SecondsSinceEpoch))
        let timezones =
            values
            |> Seq.choose id
            |> Seq.map (fun d -> d.TimeZone)
            |> Seq.distinct
            |> Seq.toArray

        let timezone =
            match timezones with
            | [||] -> None
            | [| tz |] -> tz
            | _ -> failwith "Cannot mix timezones in an R POSIXct vector."
        
        let vec = realVector engine seconds
        let classes = [ Some "POSIXct"; Some "POSIXt" ]
        use classVec = stringVector engine classes
        use cls = NativeApi.install "class" |> engine.invoke
        setAttrib' vec cls classVec engine
        match timezone with
        | Some tz ->
            use tzVec = NativeApi.mkString tz |> engine.invoke
            use tzSym = NativeApi.install "tzone" |> engine.invoke
            setAttrib' vec tzSym tzVec engine
        | None -> ()
        vec

    let logicalVector (engine: RInterop.RInstance) (bools: bool option seq) : SymbolicExpression =
        let vec =
            engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt LogicalVector, Seq.length bools))

        let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.logicalPointer @@@ vec)

        for i = 0 to Seq.length bools - 1 do
            match Seq.item i bools with
            | Some true -> 1
            | Some false -> 0
            | None -> NAs.intNa
            |> fun v -> Marshal.WriteInt32(ptr, i * sizeof<int>, v)

        vec

    let complexVector (engine: RInterop.RInstance) values : SymbolicExpression =

        let n = Seq.length values
        let vec =
            engine.invoke(fun e -> e.Api.allocVector.Invoke(typeAsInt ComplexVector, n))

        let ptr = engine.invokeIntPtr(fun e -> e.Api.pointers.complexPointer @@@ vec)

        values
        |> Seq.fold (fun offset c ->
            let na = engine.invokeFloat(fun e -> e.Api.naReal)
            let c = c |> Option.defaultValue { Real = na; Imag = na }
            Marshal.WriteInt64(ptr, offset, BitConverter.DoubleToInt64Bits c.Real)
            Marshal.WriteInt64(ptr, offset + sizeof<double>, BitConverter.DoubleToInt64Bits c.Imag)
            offset + 2 * sizeof<double>
        ) 0 |> ignore

        vec
