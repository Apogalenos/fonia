module Fonia.Resample.Tests.ConvertTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Resample
open Fonia.Resample.Tests.Support

/// <summary>
/// Converts a signal in pieces and gathers every output.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="pieces">The blocks of input, in order, any of them empty.</param>
/// <returns>The outputs of all the blocks, one after the other.</returns>
let convertInPieces plan pieces =
    let workspace = Workspace.make plan

    let _, gathered =
        pieces
        |> List.fold
            (fun (stream, gathered) piece ->
                let needed = Conversion.outputCount plan stream (Array.length piece)
                let output = Array.zeroCreate needed

                match Conversion.step plan workspace stream (ReadOnlySpan piece) (Span output) with
                | Ok next -> next, output :: gathered
                | Error fault -> failwith $"refused: %A{fault}")
            (Stream.start plan, [])

    gathered |> List.rev |> Array.concat

/// <summary>
/// The pieces of a signal cut at the given points, then the flush of zeros.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="signal">The signal.</param>
/// <param name="cuts">The indices at which the signal is cut, ascending, each from 0 to its length.</param>
/// <returns>The blocks, the last being the flush of as many zeros as the latency.</returns>
let cutAt plan signal cuts =
    let edges = Array.concat [ [| 0 |]; Array.ofList cuts; [| Array.length signal |] ]

    [ for index in 0 .. Array.length edges - 2 -> Array.sub signal edges[index] (edges[index + 1] - edges[index]) ]
    @ [ Array.zeroCreate (Plan.latency plan) ]

/// <summary>
/// The bits of float32 values, for comparing them exactly.
/// </summary>
/// <param name="values">The values.</param>
/// <returns>Their bit patterns.</returns>
let private bitsOf values =
    Array.map BitConverter.SingleToInt32Bits values

let private storedSignal =
    storedVector "resample/signal-300" |> Array.map float32

/// <summary>
/// The conversion of the stored signal in one piece with its flush equals the stored conversion bit for bit, and has the
/// count the closed form gives: ceil(L up / down).
/// </summary>
/// <remarks>
/// The stored outputs are the independent Python's, in the converter's order of summation (eight lanes of float64, the
/// tree, one rounding to float32), so equality is exact.
/// </remarks>
[<Fact>]
let ``the conversion of the stored signal equals the stored conversion bit for bit`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let stored = storedVector $"resample/converted-{inRate}-{outRate}" |> Array.map float32
        let made = convertInPieces plan (cutAt plan storedSignal [])
        let up, down = int64 (Plan.upFactor plan), int64 (Plan.downFactor plan)
        same ((300L * up + down - 1L) / down) (int64 (Array.length made))
        same (bitsOf stored) (bitsOf made))

/// <summary>
/// The sum of the products of each output, before the rounding to float32, equals the independent Python's float64 sum
/// bit for bit: the eight lanes and the tree are the order the handoff states.
/// </summary>
/// <remarks>
/// The rounding to float32 hides the order of a float64 sum except at a tie, so the order is pinned on the float64 values
/// themselves (a plant that regroups the tree passes the float32 comparison and fails this one).
/// </remarks>
[<Fact>]
let ``the float64 sums before the rounding equal the stored sums bit for bit`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let taps, up, down = Plan.latency plan, Plan.upFactor plan, Plan.downFactor plan
        let stored = storedVector $"resample/unrounded-{inRate}-{outRate}"
        let padded = Array.concat [ Array.zeroCreate (2 * taps); storedSignal; Array.zeroCreate (2 * taps) ]
        Assert.True(Array.length stored > 100)

        stored
        |> Array.iteri (fun output expected ->
            let centre, phase = output * down / up, output * down % up
            let start = centre - taps + 1 + 2 * taps
            let row = (Plan.table plan).Span.Slice(phase * 2 * taps, 2 * taps)
            let value = Lanes.scalar row (ReadOnlySpan(padded, start, 2 * taps))

            if BitConverter.DoubleToInt64Bits expected <> BitConverter.DoubleToInt64Bits value then
                Assert.Fail $"{inRate} to {outRate}: output {output} sums to {value}, stored {expected}"))

/// <summary>
/// Every cut of the signal into two blocks gives the same bits as the signal in one piece.
/// </summary>
[<Fact>]
let ``every cut of the signal into two blocks gives the bits of the one piece`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let whole = convertInPieces plan (cutAt plan storedSignal []) |> bitsOf

        [ 0..300 ]
        |> List.iter (fun cut ->
            let cutOnce = convertInPieces plan (cutAt plan storedSignal [ cut ]) |> bitsOf

            if cutOnce <> whole then
                Assert.Fail $"{inRate} to {outRate}: a cut at {cut} changes the output"))

/// <summary>
/// Cuts into many blocks, some empty, some of a single sample, give the same bits as the one piece.
/// </summary>
[<Property>]
let ``a signal cut into many blocks gives the bits of the one piece`` () =
    let pairs = Gen.elements storedPairs
    let cuts = Gen.choose (0, 300) |> Gen.listOf |> Gen.map (List.sort >> List.truncate 40)

    Prop.forAll (Arb.fromGen (Gen.zip pairs cuts)) (fun ((inRate, outRate), cutPoints) ->
        let plan = standardPlan inRate outRate
        let whole = convertInPieces plan (cutAt plan storedSignal [])
        bitsOf whole = bitsOf (convertInPieces plan (cutAt plan storedSignal cutPoints)))

/// <summary>
/// A signal longer than the workspace's chunk, cut at the chunk's edges and off them, gives the bits of the one piece.
/// </summary>
[<Fact>]
let ``a signal longer than the chunk is converted the same whatever the cuts`` () =
    let plan = standardPlan 44100 48000
    let length = 5 * Workspace.chunk () + 17
    let signal = Array.init length (fun index -> float32 (sin (float index * 0.37)))
    let whole = convertInPieces plan (cutAt plan signal []) |> bitsOf

    [ [ 1024 ]
      [ 1023; 2047; 2048 ]
      [ 1; 2; 3; 4097 ]
      [ 0; 0; 1024; 1024; length ] ]
    |> List.iter (fun cuts -> same whole (convertInPieces plan (cutAt plan signal cuts) |> bitsOf))

/// <summary>
/// The count of outputs a block completes is the number of outputs whose centre input plus the latency lies in the signal
/// so far, counted here one output at a time.
/// </summary>
[<Fact>]
let ``the count of outputs before the flush is the count by the definition`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let up, down, taps = int64 (Plan.upFactor plan), int64 (Plan.downFactor plan), int64 (Plan.latency plan)

        [ 0; 1; 2; 77; 78; 79; 80; 157; 158; 159; 300 ]
        |> List.iter (fun length ->
            let byDefinition =
                Seq.initInfinite int64
                |> Seq.takeWhile (fun output -> output * down / up + taps <= int64 length - 1L)
                |> Seq.length

            let signal = Array.sub storedSignal 0 length
            same byDefinition (convertInPieces plan [ signal ] |> Array.length)))

/// <summary>
/// The identity gives the input back exactly, with no delay, whatever the cuts.
/// </summary>
[<Fact>]
let ``equal rates give the input back exactly`` () =
    let plan = standardPlan 48000 48000
    same (bitsOf storedSignal) (convertInPieces plan [ storedSignal ] |> bitsOf)
    same (bitsOf storedSignal) (convertInPieces plan [ Array.sub storedSignal 0 100; [||]; Array.sub storedSignal 100 200 ] |> bitsOf)

/// <summary>
/// A block whose output does not fit the block lent is refused and nothing is written.
/// </summary>
[<Fact>]
let ``an output block that is too short is refused with the counts`` () =
    let plan = standardPlan 44100 48000
    let workspace = Workspace.make plan
    let signal = Array.zeroCreate 400
    let needed = Conversion.outputCount plan (Stream.start plan) 400
    let lent = Array.create (needed - 1) 7.0f

    match Conversion.step plan workspace (Stream.start plan) (ReadOnlySpan signal) (Span lent) with
    | Error(OutputTooShort(wanted, given)) ->
        same (needed, needed - 1) (wanted, given)
        same true (Array.forall ((=) 7.0f) lent)
    | Ok _
    | Error WorkspaceForAnotherPlan
    | Error StreamForAnotherPlan -> Assert.Fail "expected OutputTooShort"

/// <summary>
/// A workspace or a state made for another plan is refused.
/// </summary>
[<Fact>]
let ``a workspace or a state of another plan is refused`` () =
    let plan = standardPlan 44100 48000
    let other = standardPlan 48000 24000
    let signal = Array.zeroCreate 10
    let output = Array.zeroCreate 100

    let refusal workspace stream =
        match Conversion.step plan workspace stream (ReadOnlySpan signal) (Span output) with
        | Error fault -> Some fault
        | Ok _ -> None

    same (Some WorkspaceForAnotherPlan) (refusal (Workspace.make other) (Stream.start plan))
    same (Some StreamForAnotherPlan) (refusal (Workspace.make plan) (Stream.start other))

/// <summary>
/// A unit impulse gives the table: output j is the coefficient of its phase at the index where the impulse falls in the
/// window, exactly, and zero elsewhere.
/// </summary>
/// <remarks>
/// The impulse is at index 10. Output j has centre c = floor(j down / up) and phase r; the window starts at c - T + 1, so
/// the impulse meets tap i = 10 - (c - T + 1). One float32 times 1.0 is exact in float64, the other lanes add zero, and the
/// narrowing returns the float32.
/// </remarks>
[<Fact>]
let ``an impulse gives the coefficients of the table exactly`` () =
    [ 44100, 48000; 48000, 44100; 48000, 24000; 24000, 48000 ]
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let taps = Plan.latency plan
        let up, down = Plan.upFactor plan, Plan.downFactor plan
        let table = tableOf plan
        let signal = Array.zeroCreate 400
        signal[10] <- 1.0f
        let made = convertInPieces plan (cutAt plan signal [])

        made
        |> Array.iteri (fun output value ->
            let centre, phase = (output * down) / up, (output * down) % up
            let tap = 10 - (centre - taps + 1)

            let expected =
                match tap >= 0 && tap < 2 * taps with
                | true -> table[phase * 2 * taps + tap]
                | false -> 0.0f

            if BitConverter.SingleToInt32Bits expected <> BitConverter.SingleToInt32Bits value then
                Assert.Fail $"{inRate} to {outRate}: output {output} is {value}, expected {expected}"))

/// <summary>
/// A whole signal converted at once is what the same signal gives in one block followed by the flush, for every length at the edges, and covers the same time rounded up.
/// </summary>
[<Fact>]
let ``a whole signal is converted as in pieces and covers the same time`` () =
    for inRate, outRate in [ 48000, 44100; 48000, 96000; 44100, 48000; 48000, 48000 ] do
        let plan = standardPlan inRate outRate

        for length in [ 0; 1; 2; 7; 1023; 1024; 1025; 4801 ] do
            let signal = Array.init length (fun index -> float32 (index % 31) * 0.03f)
            let whole = Conversion.whole plan signal
            let pieces = convertInPieces plan [ signal; Array.zeroCreate (Plan.latency plan) ]

            same (int ((int64 length * int64 outRate + int64 inRate - 1L) / int64 inRate)) whole.Length
            same (Array.map BitConverter.SingleToInt32Bits pieces) (Array.map BitConverter.SingleToInt32Bits whole)
