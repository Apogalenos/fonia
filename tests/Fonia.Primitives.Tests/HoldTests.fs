module Fonia.Primitives.Tests.HoldTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.EffectSupport
open Fonia.Vectors

let private hashedPeriods = [ 1; 2; 3; 5; 7; 64 ]

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

/// <summary>
/// The period of the tests, which must be valid.
/// </summary>
/// <param name="count">The number of samples a value is held for.</param>
/// <returns>The period.</returns>
let private periodOf count =
    match HoldPeriod.create count with
    | Ok period -> period
    | Error error -> failwith $"a period of the tests is refused: %A{error}"

/// <summary>
/// One block held by the vector form from a state.
/// </summary>
/// <param name="period">The period.</param>
/// <param name="state">The state before the block.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results and the state after.</returns>
let private byLanes period state source =
    let target = Array.zeroCreate (Array.length source)
    let after = Hold.apply period state (ReadOnlyMemory<float32> source) (Span<float32> target)
    target, after

/// <summary>
/// One block held by the scalar form from a state.
/// </summary>
/// <param name="period">The period.</param>
/// <param name="state">The state before the block.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results and the state after.</returns>
let private byNumbers period state source =
    let target = Array.zeroCreate (Array.length source)
    let after = Hold.applyNumbers period state (ReadOnlyMemory<float32> source) (Span<float32> target)
    target, after

/// <summary>
/// The held version of a whole signal built by hand: the sample at the start of each group of the period, repeated.
/// </summary>
/// <param name="count">The period.</param>
/// <param name="source">The signal.</param>
/// <returns>The held signal.</returns>
let private heldByHand count source =
    Array.init (Array.length source) (fun index -> Array.item (index - index % count) source)

/// <summary>
/// A signal that is distinct at every sample, with a negative zero and a large number among them.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <returns>The signal.</returns>
let private signal length =
    Array.init length (fun index ->
        match index with
        | 6 -> -0.0f
        | 13 -> 3.0e38f
        | _ -> float32 index * 0.37f - 5.0f)

/// <summary>
/// The held signal of a run in blocks cut at the given points, state passed from block to block.
/// </summary>
/// <param name="run">The form: the vector form or the scalar form.</param>
/// <param name="period">The period.</param>
/// <param name="cuts">The sizes of the successive blocks.</param>
/// <param name="source">The signal.</param>
/// <returns>The concatenated results and the final state.</returns>
let private inBlocks run period cuts source =
    let folder (state, parts, position) size =
        let result, after = run period state (Array.sub source position size)
        after, result :: parts, position + size

    let state, parts, _ = List.fold folder (Hold.start, [], 0) cuts
    parts |> List.rev |> Array.concat, state

/// <summary>
/// The period is checked once, by its maker: one or more is a period, anything else is a typed error that carries the
/// number.
/// </summary>
[<Fact>]
let ``a hold period is made from one up and refused below`` () =
    for count in [ 1; 2; 5; 1000000; Int32.MaxValue ] do
        match HoldPeriod.create count with
        | Ok(HoldPeriod.Samples kept) -> same count kept
        | Error error -> Assert.Fail $"{count} samples are refused: %A{error}"

    same (Error(PeriodBelowOne 0)) (HoldPeriod.create 0 |> Result.map (fun _ -> ()))
    same (Error(PeriodBelowOne -1)) (HoldPeriod.create -1 |> Result.map (fun _ -> ()))
    same (Error(PeriodBelowOne Int32.MinValue)) (HoldPeriod.create Int32.MinValue |> Result.map (fun _ -> ()))

/// <summary>
/// Quantised to six bits and held for five samples, the stored noise gives the stored column.
/// </summary>
[<Fact>]
let ``six bits held for five samples give the stored column`` () =
    let noise = match Vector.load (IO.Path.Combine(AppContext.BaseDirectory, "vectors")) "signals/noise-512" with
                | Ok values -> values
                | Error error -> failwith $"%A{error}"

    let stored = match Vector.load (IO.Path.Combine(AppContext.BaseDirectory, "vectors")) "effects/bitcrush-hold" with
                 | Ok values -> values
                 | Error error -> failwith $"%A{error}"

    let depth = match BitDepth.create 6 with
                | Ok depth -> depth
                | Error error -> failwith $"%A{error}"

    let crushed = Array.zeroCreate noise.Length
    Quantiser.applyNumbers (Quantiser.ofBitDepth depth) (ReadOnlySpan<float32>(Array.map float32 noise)) (Span<float32> crushed)
    let held, _ = byLanes (periodOf 5) Hold.start crushed
    same 512 held.Length
    same (Array.map float32 stored |> patternsOf) (patternsOf held)

/// <summary>
/// A whole signal held in one block is the signal built by hand, every period from one to nine and 64, by both forms.
/// </summary>
[<Fact>]
let ``a block is the first sample of each group repeated`` () =
    let source = signal 100

    for count in [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 64 ] do
        let expected = patternsOf (heldByHand count source)
        same expected (patternsOf (fst (byLanes (periodOf count) Hold.start source)))
        same expected (patternsOf (fst (byNumbers (periodOf count) Hold.start source)))

/// <summary>
/// A block cut anywhere gives the same bits and the same final state as the whole block: every cut point of a signal of 37
/// samples, every period from one to nine, so that each phase of the period meets the seam.
/// </summary>
[<Fact>]
let ``holding across a seam is the same at every phase of the period`` () =
    let source = signal 37

    for count in 1..9 do
        let period = periodOf count
        let whole, wholeState = byNumbers period Hold.start source

        for cut in 0..37 do
            for run in [ byNumbers; byLanes ] do
                let parts, state = inBlocks run period [ cut; 37 - cut ] source
                same (patternsOf whole) (patternsOf parts)
                same (patternsOf [| wholeState.Held |]) (patternsOf [| state.Held |])
                same wholeState.Position state.Position

/// <summary>
/// Three blocks of any sizes give the same bits and state as one, for a period of five at every pair of cuts.
/// </summary>
[<Fact>]
let ``three blocks of any sizes give the same bits and state as one`` () =
    let source = signal 29
    let period = periodOf 5
    let whole, wholeState = byLanes period Hold.start source

    for first in 0..29 do
        for second in 0 .. 29 - first do
            let parts, state = inBlocks byLanes period [ first; second; 29 - first - second ] source
            same (patternsOf whole) (patternsOf parts)
            same wholeState.Position state.Position

/// <summary>
/// The state after a block is a value: running again from the state in the middle gives the same bits as before, and the
/// state that was given is not changed.
/// </summary>
[<Fact>]
let ``the state is a value that can be replayed`` () =
    let source = signal 30
    let period = periodOf 4
    let first, middle = byNumbers period Hold.start (Array.sub source 0 13)
    let before = middle
    let again, _ = byNumbers period middle (Array.sub source 13 17)
    let replay, _ = byLanes period middle (Array.sub source 13 17)
    same (patternsOf again) (patternsOf replay)
    same (patternsOf (Array.append first again)) (patternsOf (heldByHand 4 source))
    same before middle

/// <summary>
/// A block held in place, the target the source, gives the same bits as a separate target, and an empty block leaves the
/// state as it was.
/// </summary>
[<Fact>]
let ``holding in place gives the same bits and an empty block keeps the state`` () =
    let source = signal 41

    for count in [ 1; 3; 5 ] do
        let period = periodOf count
        let separate, state = byNumbers period Hold.start source
        let inPlace = Array.copy source
        let after = Hold.apply period Hold.start (ReadOnlyMemory<float32> inPlace) (Span<float32> inPlace)
        same (patternsOf separate) (patternsOf inPlace)
        same state.Position after.Position
        let empty, kept = byNumbers period state [||]
        same 0 empty.Length
        same state kept

/// <summary>
/// The vector form equals the scalar form from every starting state of a period of seven, on every length around the
/// vector widths.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length and start`` () =
    for length in lengths do
        let source = signal length

        for position in 0..6 do
            let state = { Held = 99.5f; Position = position }
            let numbers, afterNumbers = byNumbers (periodOf 7) state source
            let lanes, afterLanes = byLanes (periodOf 7) state source
            same (patternsOf numbers) (patternsOf lanes)
            same afterNumbers.Position afterLanes.Position
            same (patternsOf [| afterNumbers.Held |]) (patternsOf [| afterLanes.Held |])

/// <summary>
/// From a state in the middle of a hold, the first samples are the held value of the state until the next capture.
/// </summary>
[<Fact>]
let ``a state in the middle of a hold gives its held value until the next capture`` () =
    let source = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |]
    let result, after = byNumbers (periodOf 4) { Held = 7.5f; Position = 2 } source
    same [| 7.5f; 7.5f; 3.0f; 3.0f; 3.0f; 3.0f |] result
    same 0 after.Position

/// <summary>
/// The vector form equals the scalar form on random blocks, periods and starting positions, and any cut gives the same.
/// </summary>
[<Property>]
let ``random blocks, periods and cuts agree`` () =
    let numbers = Gen.map (fun count -> float32 count / 17.0f) (Gen.choose (-100000, 100000))
    let cases = Gen.choose (1, 40) |> Gen.bind (fun count -> Gen.arrayOfLength count numbers |> Gen.map (fun block -> count, block))
    let inputs = Gen.map3 (fun period cut (count, block) -> period, cut % (count + 1), block) (Gen.choose (1, 12)) (Gen.choose (0, 1000)) cases

    Prop.forAll (Arb.fromGen inputs) (fun (count, cut, block) ->
        let period = periodOf count
        let whole, wholeState = byNumbers period Hold.start block
        let parts, state = inBlocks byLanes period [ cut; block.Length - cut ] block
        patternsOf whole = patternsOf parts && wholeState.Position = state.Position)

/// <summary>
/// Each stored period gives its stored hash over the stored input, held in one block and held in blocks of seven samples
/// with the state passed between them.
/// </summary>
[<Fact>]
let ``each period gives its stored hash over the stored input`` () =
    let input = storedInput "hold"
    same true (input.Length > 1000)

    for count in hashedPeriods do
        let period = periodOf count
        let sizes = List.replicate (input.Length / 7) 7 @ [ input.Length % 7 ]
        StoredHash.expectHash (storedHash $"hold-{count}") (fst (byLanes period Hold.start input))
        StoredHash.expectHash (storedHash $"hold-{count}") (fst (byNumbers period Hold.start input))
        StoredHash.expectHash (storedHash $"hold-{count}") (fst (inBlocks byLanes period sizes input))
