module Fonia.Engine.Tests.ParameterSourceTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Engine

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand or stored.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The patterns of numbers, so that the comparison is bit for bit.
/// </summary>
/// <param name="numbers">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf numbers = Array.map BitConverter.SingleToUInt32Bits numbers

/// <summary>
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// A line as a source.
/// </summary>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The source.</returns>
let private lineOf startSample startValue endSample endValue =
    ParameterSource.Line(rampOf startSample startValue endSample endValue)

/// <summary>
/// The value of a source at a clock given in samples.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private at source clock = ParameterSource.valueAt source (LanguagePrimitives.Int64WithMeasure clock)

/// <summary>
/// The new source of a change that must be accepted.
/// </summary>
/// <param name="source">The source in force.</param>
/// <param name="sample">The clock of the change.</param>
/// <param name="target">The target.</param>
/// <param name="duration">The duration.</param>
/// <returns>The new source.</returns>
let private changed source sample target duration =
    match ParameterSource.retarget source (LanguagePrimitives.Int64WithMeasure sample) target (LanguagePrimitives.Int64WithMeasure duration) with
    | Ok next -> next
    | Error error -> failwith $"a change of the test is refused: %A{error}"

/// <summary>
/// A range of a source filled in blocks of a stated length, each at its own clock.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="first">The clock of the first sample.</param>
/// <param name="count">The samples.</param>
/// <param name="cut">The length of each block, at least one.</param>
/// <returns>The samples.</returns>
let private filled source first count cut =
    let block = Array.zeroCreate count

    let store = ParameterSource.flowStore ()

    for position in 0 .. cut .. count - 1 do
        ParameterSource.fillBlock source store (LanguagePrimitives.Int64WithMeasure(first + int64 position)) block position (min cut (count - position))

    block

/// <summary>
/// A source that holds one value, filled at any clock, gives that value in every sample, its sign and payload kept.
/// </summary>
[<Fact>]
let ``a constant fills every sample with its value whatever the clock`` () =
    let odd = BitConverter.UInt32BitsToSingle 0x7FC00123u

    for value in [ 0.5f; -0.0f; 0.0f; Single.MaxValue; Single.Epsilon; odd ] do
        for first in [ 0L; 1L; 5000L; 1L <<< 40 ] do
            for count in [ 0; 1; 3; 4; 5; 127; 128; 129 ] do
                same (Array.create count (BitConverter.SingleToUInt32Bits value)) (patternsOf (filled (ParameterSource.Constant value) first count 128))

    same (BitConverter.SingleToUInt32Bits -0.0f) (BitConverter.SingleToUInt32Bits (at (ParameterSource.Constant -0.0f) 7L))

/// <summary>
/// A line by hand: the start value up to its start, the straight line in between, the end value from its end.
/// </summary>
[<Fact>]
let ``a line is worked by hand`` () =
    let line = lineOf 2L 1.0 6L 2.0
    same [| 1.0f; 1.0f; 1.0f; 1.25f; 1.5f; 1.75f; 2.0f; 2.0f; 2.0f |] (Array.init 9 (int64 >> at line))
    same [| 1.0f; 1.25f; 1.5f; 1.75f; 2.0f |] (filled line 2L 5 2)
    same [| 1.0f; 1.0f; 1.0f; 1.25f |] (filled line 0L 4 4)

/// <summary>
/// A line of no length is a step: the start value before its sample, the end value from it on.
/// </summary>
[<Fact>]
let ``a line of no length is a step`` () =
    let step = lineOf 3L 1.0 3L 4.0
    same [| 1.0f; 1.0f; 1.0f; 4.0f; 4.0f |] (Array.init 5 (int64 >> at step))

/// <summary>
/// The stored hashes of the oracle's Python, which shares no code with the engine: a line, a constant and nine changes, filled in blocks of every length that matters.
/// </summary>
/// <param name="name">The scenario's name.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let private stored name =
    IO.File.ReadAllText(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"source-{name}.sha256")).Trim()

/// <summary>
/// The SHA-256 of the bit patterns of a block, four bytes each, little-endian.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let private hashOf block =
    block
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> Security.Cryptography.SHA256.HashData
    |> Convert.ToHexStringLower

let private scenarios =
    let short = lineOf 100L 0.5 200L 1.5

    [ "line", lineOf 100L -0.25 1100L 3.5, [], 1500
      "constant", ParameterSource.Constant 0.75f, [], 300
      "line-retargeted", lineOf 100L 0.0 1100L 1.0, [ 400L, 5.0f, 300L ], 1500
      "constant-retargeted", ParameterSource.Constant 0.75f, [ 250L, -2.0f, 500L ], 1024
      "jump", lineOf 100L 0.0 1100L 1.0, [ 128L, -3.0f, 0L ], 400
      "chain", lineOf 0L 1.0 1000L 0.0, [ 300L, 2.0f, 400L; 450L, -1.5f, 100L; 500L, 0.25f, 0L; 900L, 8.0f, 5L ], 1200
      "before-the-start", short, [ 50L, 4.0f, 10L ], 400
      "on-the-start", short, [ 100L, 4.0f, 10L ], 400
      "inside", short, [ 150L, 4.0f, 10L ], 400
      "on-the-end", short, [ 200L, 4.0f, 10L ], 400
      "after-the-end", short, [ 300L, 4.0f, 10L ], 400
      "minus-zero", ParameterSource.Constant -0.0f, [ 10L, 1.0f, 20L ], 64 ]

/// <summary>
/// The samples of a scenario: the first source until the first change, then from the sample of each change the source it makes, filled in blocks of a stated length.
/// </summary>
/// <param name="first">The first source.</param>
/// <param name="changes">The changes in order.</param>
/// <param name="length">The samples.</param>
/// <param name="cut">The length of each block.</param>
/// <returns>The samples.</returns>
let private played first changes length cut =
    let sources =
        changes
        |> List.fold
            (fun made (sample, target, duration) -> made @ [ sample, changed (snd (List.last made)) sample target duration ])
            [ 0L, first ]

    let ends = (sources |> List.tail |> List.map (fst >> int)) @ [ length ]

    List.zip sources ends
    |> List.collect (fun ((start, source), finish) -> filled source start (finish - int start) cut |> List.ofArray)
    |> Array.ofList

/// <summary>
/// Every scenario of the oracle's Python gives its stored hash, at block lengths of one, a few, around the inner block and the whole.
/// </summary>
[<Fact>]
let ``every scenario has the hash the oracle's Python stored`` () =
    for name, first, changes, length in scenarios do
        for cut in [ 1; 3; 7; 64; 127; 128; 129; 1000; 100000 ] do
            same (stored name) (hashOf (played first changes length cut))

/// <summary>
/// A change from a running line begins at the line's value there, whether the sample is before the line, on its start, inside, on its end or after it, and ends at the target.
/// </summary>
[<Fact>]
let ``a change begins at the running line's value at its sample`` () =
    let running = lineOf 100L 220.0 900L 1760.0

    for sample in [ 0L; 50L; 100L; 101L; 500L; 899L; 900L; 901L; 5000L ] do
        let next = changed running sample 55.0f 480L
        same (BitConverter.SingleToUInt32Bits(at running sample)) (BitConverter.SingleToUInt32Bits(at next sample))
        same 55.0f (at next (sample + 480L))
        same 55.0f (at next (sample + 100000L))

/// <summary>
/// A change by hand: the middle of a line is five, a fall to nought in fifty samples is worked out, a constant becomes a line, and no duration is a jump at that sample.
/// </summary>
[<Fact>]
let ``changes are worked by hand`` () =
    let falling = changed (lineOf 0L 0.0 100L 10.0) 50L 0.0f 50L
    same [| 5.0f; 5.0f; 5.0f; 2.5f; 0.0f; 0.0f |] [| at falling 0L; at falling 49L; at falling 50L; at falling 75L; at falling 100L; at falling 101L |]

    let rising = changed (ParameterSource.Constant 2.0f) 10L 4.0f 4L
    same [| 2.0f; 2.0f; 2.5f; 3.0f; 3.5f; 4.0f; 4.0f |] (Array.map (at rising) [| 9L; 10L; 11L; 12L; 13L; 14L; 20L |])

    let jump = changed (ParameterSource.Constant 2.0f) 10L 7.0f 0L
    same [| 2.0f; 7.0f; 7.0f |] (Array.map (at jump) [| 9L; 10L; 11L |])

    let jumped = changed (lineOf 0L 0.0 100L 10.0) 50L 1.0f 0L
    same [| 5.0f; 1.0f |] [| at jumped 49L; at jumped 50L |]

/// <summary>
/// A change that cannot be is refused with the maker's fact, and a minus zero or a large clock is carried.
/// </summary>
[<Fact>]
let ``a change that cannot be is refused and the edges are carried`` () =
    let running = ParameterSource.Constant 1.0f
    let result sample target duration = ParameterSource.retarget running (sample * 1L<sample>) target (duration * 1L<sample>) |> Result.map ignore
    same (Error(SampleBeforeClock -1L)) (result -1L 1.0f 1L)
    same (Error(EndBeforeStart(5L, 4L))) (result 5L 1.0f -1L)
    same (Error(ValueNotFinite Double.PositiveInfinity)) (result 5L Single.PositiveInfinity 1L)
    same (Error(ValueNotFinite Double.NegativeInfinity)) (result 5L Single.NegativeInfinity 1L)
    same (Ok()) (result 0L 0.0f 0L)
    same (Ok()) (result Int64.MaxValue 1.0f 10L)
    same (Ok()) (result 10L 1.0f Int64.MaxValue)
    same (Ok()) (result Int64.MaxValue 1.0f Int64.MaxValue)
    same (Error(EndBeforeStart(0L, Int64.MinValue))) (result 0L 1.0f Int64.MinValue)
    same (Error(SampleBeforeClock Int64.MinValue)) (result Int64.MinValue 1.0f Int64.MinValue)

    let nowhere = ParameterSource.retarget (ParameterSource.Constant nanf) 5L<sample> 1.0f 5L<sample> |> Result.map ignore
    Assert.True(Result.isError nowhere)

    let far = changed running 10L 3.0f Int64.MaxValue
    same 1.0f (at far 10L)
    same 1.0f (at far 1000000L)
    same 2.0f (at far (1L <<< 62))

    let negativeZero = changed (ParameterSource.Constant -0.0f) 10L 1.0f 20L
    same (BitConverter.SingleToUInt32Bits -0.0f) (BitConverter.SingleToUInt32Bits(at negativeZero 10L))

/// <summary>
/// The values a clock is tried at on a line: its ends on both sides and the middle, and the clocks around them.
/// </summary>
/// <param name="startSample">Where the line starts.</param>
/// <param name="endSample">Where it ends.</param>
/// <returns>The clocks, none of them before zero.</returns>
let private pinned startSample endSample =
    [ 0L; startSample - 1L; startSample; startSample + 1L; (startSample + endSample) / 2L; endSample - 1L; endSample; endSample + 1L; endSample + 5000L ]
    |> List.filter (fun clock -> clock >= 0L)

let private runnings =
    let values = Gen.elements [ 0.0; -0.0; 1.0; -1.0; 0.1; 440.0; -3.75; 1.0e6; 1.0e-6; 0.7 ]

    let lines =
        Gen.map2
            (fun (start, length) (first, last) -> lineOf start first (start + length) last)
            (Gen.zip (Gen.choose (0, 10000) |> Gen.map int64) (Gen.frequency [ 1, Gen.constant 0L; 6, Gen.choose (1, 3000) |> Gen.map int64 ]))
            (Gen.zip values values)

    Gen.frequency [ 1, Gen.map (fun value -> ParameterSource.Constant(float32 value)) values; 4, lines ]

let private changes =
    let samples = Gen.frequency [ 3, Gen.choose (0, 14000) |> Gen.map int64; 2, Gen.elements [ 0L; 1L ] ]
    let targets = Gen.elements [ 0.0f; -0.0f; 1.0f; -2.5f; 0.3f; 1000.5f; Single.MaxValue; Single.Epsilon ]
    let durations = Gen.frequency [ 1, Gen.constant 0L; 1, Gen.constant 1L; 5, Gen.choose (1, 3000) |> Gen.map int64 ]
    Gen.zip3 samples targets durations

/// <summary>
/// For any running source and any change, at the sample of the change and at the pinned samples of a line the new source's value is the old one's, bit for bit, unless the duration is none, which is a jump to the target at that sample exactly.
/// </summary>
[<Property(MaxTest = 1500)>]
let ``a change is continuous bit for bit at its sample`` () =
    Prop.forAll (Arb.fromGen (Gen.zip runnings changes)) (fun (running, (sample, target, duration)) ->
        let next = changed running sample target duration

        let starts =
            match duration with
            | 0L -> BitConverter.SingleToUInt32Bits target = BitConverter.SingleToUInt32Bits(at next sample)
            | _ -> BitConverter.SingleToUInt32Bits(at running sample) = BitConverter.SingleToUInt32Bits(at next sample)

        let ends = BitConverter.SingleToUInt32Bits target = BitConverter.SingleToUInt32Bits(at next (sample + duration))
        let after = BitConverter.SingleToUInt32Bits target = BitConverter.SingleToUInt32Bits(at next (sample + duration + 77L))

        starts && ends && after)

/// <summary>
/// The first sample of a block filled from the new source at the sample of a change is the old source's value there, bit for bit.
/// </summary>
[<Property(MaxTest = 600)>]
let ``a block filled from a change begins at the old value`` () =
    Prop.forAll (Arb.fromGen (Gen.zip runnings changes)) (fun (running, (sample, target, duration)) ->
        let next = changed running sample target (max 1L duration)
        let block = filled next sample 70 33
        BitConverter.SingleToUInt32Bits block[0] = BitConverter.SingleToUInt32Bits(at running sample))

/// <summary>
/// A change is continuous at each of the pinned samples of a line: its ends on both sides, the middle, and the samples next to them.
/// </summary>
[<Fact>]
let ``a change is continuous at every pinned sample of a line`` () =
    for startSample, endSample in [ 100L, 900L; 0L, 10L; 7L, 7L; 3L, 4L ] do
        let running = lineOf startSample 220.0 endSample 1760.0

        for sample in pinned startSample endSample do
            for duration in [ 0L; 1L; 480L ] do
                let next = changed running sample 55.0f duration

                let expected =
                    match duration with
                    | 0L -> 55.0f
                    | _ -> at running sample

                same (BitConverter.SingleToUInt32Bits expected) (BitConverter.SingleToUInt32Bits(at next sample))

/// <summary>
/// A chain of changes, each made while the one before runs, is continuous at every one of them, bit for bit.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a chain of changes is continuous at each of them`` () =
    let chains = Gen.zip runnings (Gen.listOf changes |> Gen.map (List.truncate 6 >> List.sortBy (fun (sample, _, _) -> sample)))

    Prop.forAll (Arb.fromGen chains) (fun (first, events) ->
        events
        |> List.fold
            (fun (running, continuous) (sample, target, duration) ->
                let next = changed running sample target (max 1L duration)
                next, continuous && BitConverter.SingleToUInt32Bits(at running sample) = BitConverter.SingleToUInt32Bits(at next sample))
            (first, true)
        |> snd)

/// <summary>
/// Filling in blocks of any lengths, from any clock, gives the bits of one fill, and of the value at each clock narrowed once.
/// </summary>
[<Property(MaxTest = 800)>]
let ``filling in blocks of any length gives the same bits`` () =
    let cases = Gen.zip3 runnings (Gen.choose (0, 12000) |> Gen.map int64) (Gen.zip (Gen.choose (0, 700)) (Gen.choose (1, 200)))

    Prop.forAll (Arb.fromGen cases) (fun (source, first, (count, cut)) ->
        let whole = patternsOf (filled source first count (max 1 count))
        let cuts = patternsOf (filled source first count cut)
        let each = patternsOf (Array.init count (fun index -> at source (first + int64 index)))
        whole = cuts && whole = each)
