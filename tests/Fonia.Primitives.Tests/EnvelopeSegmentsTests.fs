[<Xunit.Collection("allocation")>]
module Fonia.Primitives.Tests.EnvelopeSegmentsTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors
open Fonia.Tests.Allocation
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bit pattern of one single-precision number.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf value = BitConverter.SingleToUInt32Bits value

/// <summary>
/// The patterns of a block of single-precision numbers, so that comparisons are bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The value of an envelope at a clock.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private at envelope clock = Envelope.valueAt envelope (clock * 1L<sample>)

/// <summary>
/// Fails the test when the value of an envelope at a clock differs from the value stated by hand.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock.</param>
/// <param name="expected">The value stated by hand.</param>
let private sameAt envelope clock expected =
    let actual = at envelope clock

    if expected <> actual then
        Assert.Fail $"at clock {clock}: expected %A{expected} but got %A{actual}"

/// <summary>
/// An envelope that must be valid.
/// </summary>
/// <param name="made">The result of a maker.</param>
/// <returns>The envelope.</returns>
let private valid made =
    match made with
    | Ok envelope -> envelope
    | Error error -> failwith $"an envelope of the test is refused: %A{error}"

/// <summary>
/// The closed form of a straight segment at a clock by hand: the start value plus the difference times the distance over
/// the length in double, then one rounding to single precision.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private straightValue startSample startValue endSample endValue clock =
    let value =
        match clock >= endSample, clock <= startSample with
        | true, _ -> endValue
        | false, true -> startValue
        | false, false ->
            startValue
            + ((endValue - startValue) * float (clock - startSample)) / float (endSample - startSample)

    float32 value

/// <summary>
/// The closed form of an exponential segment at a clock in double: the start value times two to the power of the octaves
/// times the position over the length.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="octaves">The octaves from the start to the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The reference value.</returns>
let private exponentialReference startSample startValue endSample octaves clock =
    let position = clock - startSample
    let length = endSample - startSample

    let exponent =
        match position >= length, position <= 0L with
        | true, _ -> octaves
        | false, true -> 0.0
        | false, false -> (octaves * float position) / float length

    startValue * (2.0 ** exponent)

/// <summary>
/// Whether a single-precision value lies within two units in the last place of a double reference.
/// </summary>
/// <param name="reference">The reference in double.</param>
/// <param name="actual">The value.</param>
/// <returns>True when the distance is at most two units in the last place.</returns>
let private withinTwo reference actual = unitsOfError reference (float actual) <= 2.0

/// <summary>
/// Whether a single-precision value agrees with the closed form of an exponential segment: within two units in the last
/// place, or exactly positive zero when the closed form is below the cut-off, or within two units of it.
/// </summary>
/// <param name="reference">The closed form in double.</param>
/// <param name="actual">The value.</param>
/// <returns>True when the value agrees.</returns>
let private sameExponential reference actual =
    match abs reference < Math.Pow(2.0, -100.0) with
    | true -> bitsOf actual = 0u || withinTwo reference actual
    | false -> withinTwo reference actual

/// <summary>
/// Fails the test when an envelope at a clock is not within two units in the last place of an exponential closed form.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock.</param>
/// <param name="reference">The closed form in double.</param>
let private sameExponentialAt envelope clock reference =
    let actual = at envelope clock

    if not (sameExponential reference actual) then
        Assert.Fail $"at clock {clock}: expected within 2 ulp of %A{reference} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

/// <summary>
/// A block of an envelope by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockOf form envelope clock length =
    let target = Array.create length -99.0f

    match form with
    | ByNumbers -> Envelope.fillNumbers envelope (clock * 1L<sample>) (Span<float32> target)
    | ByLanes -> Envelope.fillLanes envelope (clock * 1L<sample>) (Span<float32> target)

    target

/// <summary>
/// The clock where a segment starts.
/// </summary>
/// <param name="specification">The segment.</param>
/// <returns>The clock of the start.</returns>
let private startOf specification =
    match specification with
    | StraightSegment(startSample, _, _, _) -> startSample
    | ExponentialSegment(startSample, _, _, _) -> startSample

/// <summary>
/// The clock where a segment ends.
/// </summary>
/// <param name="specification">The segment.</param>
/// <returns>The clock of the end.</returns>
let private endOf specification =
    match specification with
    | StraightSegment(_, _, endSample, _) -> endSample
    | ExponentialSegment(_, _, endSample, _) -> endSample

/// <summary>
/// The last segment of a list whose start is at or before a clock.
/// </summary>
/// <param name="specifications">The segments in the order of their start.</param>
/// <param name="clock">The absolute sample clock.</param>
/// <returns>The last started segment, or nothing before the first.</returns>
let private lastStartedBy specifications clock =
    specifications
    |> List.fold
        (fun found specification ->
            match startOf specification <= clock with
            | true -> Some specification
            | false -> found)
        None

/// <summary>
/// Whether the code's value at a clock agrees with the hand evaluation of one segment.
/// </summary>
/// <param name="specification">The segment in force at the clock.</param>
/// <param name="clock">The absolute sample clock.</param>
/// <param name="actual">The value the code produced.</param>
/// <returns>True when the value agrees by the closed forms of the test.</returns>
let private agreesAt specification clock actual =
    match specification with
    | StraightSegment(startSample, startValue, endSample, endValue) ->
        bitsOf actual = bitsOf (straightValue startSample startValue endSample endValue clock)
    | ExponentialSegment(startSample, startValue, endSample, octaves) ->
        sameExponential (exponentialReference startSample startValue endSample octaves clock) actual

/// <summary>
/// Whether the code's value before the first segment agrees with the hand evaluation of that segment's start value.
/// </summary>
/// <param name="specification">The first segment of the list.</param>
/// <param name="actual">The value the code produced.</param>
/// <returns>True when the value agrees.</returns>
let private agreesBefore specification actual =
    match specification with
    | StraightSegment(_, startValue, _, _) -> bitsOf actual = bitsOf (float32 startValue)
    | ExponentialSegment(_, startValue, _, _) -> sameExponential startValue actual

let private valueGenerator = Gen.map (fun hundredths -> float hundredths / 100.0) (Gen.choose (-10000, 10000))

let private octaveGenerator = Gen.map (fun hundredths -> float hundredths / 100.0) (Gen.choose (-2000, 2000))

let private lengthGenerator = Gen.choose (0, 500)

let private gapGenerator = Gen.choose (0, 50)

let private straightChoice = Gen.elements [ true; false ]

/// <summary>
/// A well-formed segment starting at a clock, with finite values from minus one hundred to one hundred, a length up to
/// five hundred and either a straight or an exponential shape.
/// </summary>
/// <param name="start">The clock of the start.</param>
/// <returns>The generator of the segment.</returns>
let private segmentFrom start =
    Gen.zip lengthGenerator (Gen.zip valueGenerator (Gen.zip valueGenerator (Gen.zip octaveGenerator straightChoice)))
    |> Gen.map (fun (length, (startValue, (endValue, (octaves, straight)))) ->
        let endSample = start + int64 length

        match straight with
        | true -> StraightSegment(start, startValue, endSample, endValue)
        | false -> ExponentialSegment(start, startValue, endSample, octaves))

/// <summary>
/// A list of well-formed segments from a start clock, each starting at or after the end of the one before with a gap of
/// up to fifty samples.
/// </summary>
/// <param name="start">The clock where the first segment starts.</param>
/// <param name="remaining">How many segments remain to make.</param>
/// <returns>The generator of the list.</returns>
let rec private segmentsFrom start remaining =
    match remaining with
    | 0 -> Gen.constant []
    | _ ->
        Gen.zip gapGenerator (segmentFrom start)
        |> Gen.bind (fun (gap, specification) ->
            Gen.map (fun rest -> specification :: rest) (segmentsFrom (endOf specification + int64 gap) (remaining - 1)))

let private generatedSegments =
    Gen.choose (0, 8)
    |> Gen.bind (fun count ->
        Gen.choose (0, 50)
        |> Gen.bind (fun first -> segmentsFrom (int64 first) count))

/// <summary>
/// The double whose bit pattern is two uint32 words, the low half first.
/// </summary>
/// <param name="low">The low 32 bits.</param>
/// <param name="high">The high 32 bits.</param>
/// <returns>The double.</returns>
let private doubleOfWords low high =
    let low, high = low &&& 0xFFFFFFFFu, high &&& 0xFFFFFFFFu
    BitConverter.Int64BitsToDouble((int64 high <<< 32) ||| int64 low)

/// <summary>
/// The stored input words of one hash case, each as a uint32 read little-endian.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The words.</returns>
let private storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash of one hash case.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The hash, trimmed of its line ending.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// One segment specification of a stored hash case from its seven words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="index">The index of the first word of the operation.</param>
/// <returns>The segment specification.</returns>
let private specificationOf words index =
    let kind = Array.item index words
    let startSample = int64 (Array.item (index + 1) words)
    let endSample = int64 (Array.item (index + 2) words)
    let first = doubleOfWords (Array.item (index + 3) words) (Array.item (index + 4) words)
    let second = doubleOfWords (Array.item (index + 5) words) (Array.item (index + 6) words)

    match kind with
    | 0u -> StraightSegment(startSample, first, endSample, second)
    | 1u -> ExponentialSegment(startSample, first, endSample, second)
    | tag -> failwith $"a stored envelope piece has an unknown operation kind {tag}"

/// <summary>
/// The ring-pair envelope of the reference renders: a straight rise to one at clock 2205 and a straight fall to zero at
/// clock 22050.
/// </summary>
/// <returns>The envelope.</returns>
let private ringPairEnvelope () =
    valid
        (Envelope.ofSegments
            [ StraightSegment(0L, 0.0, 2205L, 1.0)
              StraightSegment(2205L, 1.0, 22050L, 0.0) ])

/// <summary>
/// The ring-pair envelope rises over its first segment, falls over its second and holds zero from its end, at every clock.
/// </summary>
[<Fact>]
let ``the ring-pair envelope follows its two straight segments and holds zero after its end`` () =
    let envelope = ringPairEnvelope ()

    for clock in 0L .. 22049L do
        let expected =
            match clock <= 2205L with
            | true -> float32 (float clock / 2205.0)
            | false -> straightValue 2205L 1.0 22050L 0.0 clock

        sameAt envelope clock expected

    sameAt envelope 2204L (float32 (2204.0 / 2205.0))
    sameAt envelope 2205L 1.0f
    sameAt envelope 2206L (float32 (1.0 + ((0.0 - 1.0) * 1.0) / 19845.0))

    for clock in [ 22050L; 22051L; 100000L ] do
        sameAt envelope clock 0.0f

/// <summary>
/// Where one segment ends and the next starts the later gives the value, whether the next starts with a step or after a
/// gap.
/// </summary>
[<Fact>]
let ``the later segment gives the value where one ends and the next starts`` () =
    let step =
        valid
            (Envelope.ofSegments
                [ StraightSegment(0L, 0.0, 100L, 1.0)
                  StraightSegment(100L, 5.0, 200L, 6.0) ])

    let firstAt99 = at step 99L
    same true (firstAt99 > 0.0f && firstAt99 < 1.0f)
    sameAt step 99L (straightValue 0L 0.0 100L 1.0 99L)
    sameAt step 100L 5.0f
    same true (at step 100L <> 1.0f)
    sameAt step 101L (straightValue 100L 5.0 200L 6.0 101L)

    let gapped =
        valid
            (Envelope.ofSegments
                [ StraightSegment(0L, 0.0, 100L, 1.0)
                  StraightSegment(150L, 7.0, 200L, 8.0) ])

    for clock in 100L .. 149L do
        sameAt gapped clock 1.0f

    sameAt gapped 150L 7.0f

/// <summary>
/// A segment of no length takes over at its clock with its end value, and when several segments start at the same clock
/// the last in the list gives the value.
/// </summary>
[<Fact>]
let ``a segment of no length takes over with its end value and the last started wins`` () =
    let step =
        valid
            (Envelope.ofSegments
                [ StraightSegment(0L, 0.0, 50L, 1.0)
                  StraightSegment(50L, 2.0, 50L, 3.0) ])

    sameAt step 49L (straightValue 0L 0.0 50L 1.0 49L)
    sameAt step 50L 3.0f
    sameAt step 51L 3.0f

    let stacked =
        valid
            (Envelope.ofSegments
                [ StraightSegment(0L, 0.0, 50L, 1.0)
                  StraightSegment(50L, 2.0, 50L, 3.0)
                  StraightSegment(50L, 4.0, 60L, 5.0) ])

    sameAt stacked 50L 4.0f
    sameAt stacked 51L (straightValue 50L 4.0 60L 5.0 51L)
    sameAt stacked 60L 5.0f

/// <summary>
/// Before the first segment the envelope holds that segment's start value, and an empty list is the same silence as
/// Envelope.silence bit for bit.
/// </summary>
[<Fact>]
let ``before the first segment the envelope holds the first start value and an empty list is silence`` () =
    let later = valid (Envelope.ofSegments [ StraightSegment(10L, 0.25, 20L, 1.0) ])

    for clock in 0L .. 9L do
        sameAt later clock 0.25f

    let empty = valid (Envelope.ofSegments [])
    let silent = Envelope.silence

    for clock in [ 0L; 1L; 123456789L ] do
        same (bitsOf (at silent clock)) (bitsOf (at empty clock))
        same 0u (bitsOf (at empty clock))

/// <summary>
/// A list of one segment gives the same bits as the single-segment maker at its pinned clocks, the decay's end is within
/// two units in the last place of its closed form, and a step to a straight segment takes over at its boundary.
/// </summary>
[<Fact>]
let ``a list of one segment agrees bit for bit with its single maker and a stepped pair follows both shapes`` () =
    let decayed = valid (Envelope.ofSegments [ ExponentialSegment(0L, 1.0, 24000L, -10.0) ])
    let loneExponential = valid (Envelope.exponential 0L 1.0 24000L -10.0)

    for clock in [ 0L; 1L; 2L; 11999L; 12000L; 23999L; 24000L; 24001L; 40000L ] do
        same (bitsOf (at loneExponential clock)) (bitsOf (at decayed clock))

    same true (withinTwo (2.0 ** -10.0) (at decayed 24000L))

    let straight = valid (Envelope.ofSegments [ StraightSegment(0L, 1.0, 2400L, 0.0) ])
    let loneStraight = valid (Envelope.linear 0L 1.0 2400L 0.0)

    for clock in [ 0L; 1L; 1200L; 2399L; 2400L; 2401L; 48000L ] do
        same (bitsOf (at loneStraight clock)) (bitsOf (at straight clock))

    let stepped =
        valid
            (Envelope.ofSegments
                [ ExponentialSegment(0L, 1.0, 1000L, -4.0)
                  StraightSegment(1000L, 0.5, 2000L, 0.0) ])

    for clock in [ 0L; 1L; 999L ] do
        sameExponentialAt stepped clock (exponentialReference 0L 1.0 1000L -4.0 clock)

    sameAt stepped 1000L 0.5f
    same true (at stepped 1000L <> float32 (2.0 ** -4.0))
    sameAt stepped 1001L (straightValue 1000L 0.5 2000L 0.0 1001L)
    sameAt stepped 1999L (straightValue 1000L 0.5 2000L 0.0 1999L)
    sameAt stepped 2000L 0.0f
    sameAt stepped 2001L 0.0f

/// <summary>
/// Both fill forms hold the bits of the value at every clock, on every pinned length and from several clocks, for the
/// envelope lists of the earlier tests.
/// </summary>
[<Fact>]
let ``both fill forms hold the value at each clock on every pinned length`` () =
    let envelopes =
        [ ringPairEnvelope ()
          valid
              (Envelope.ofSegments
                  [ StraightSegment(0L, 0.0, 100L, 1.0)
                    StraightSegment(100L, 5.0, 200L, 6.0) ])
          valid
              (Envelope.ofSegments
                  [ StraightSegment(0L, 0.0, 100L, 1.0)
                    StraightSegment(150L, 7.0, 200L, 8.0) ])
          valid (Envelope.ofSegments [ ExponentialSegment(0L, 1.0, 24000L, -10.0) ])
          valid (Envelope.ofSegments [ StraightSegment(0L, 1.0, 2400L, 0.0) ])
          valid
              (Envelope.ofSegments
                  [ ExponentialSegment(0L, 1.0, 1000L, -4.0)
                    StraightSegment(1000L, 0.5, 2000L, 0.0) ]) ]

    for envelope in envelopes do
        for first in [ 0L; 1L; 2204L; 2205L; 99L; 100L; 23999L ] do
            for length in lengths do
                let expected = [| for index in 0 .. length - 1 -> bitsOf (at envelope (first + int64 index)) |]

                for form in [ ByNumbers; ByLanes ] do
                    same expected (patternsOf (blockOf form envelope first length))

/// <summary>
/// Every fault of a segment list is reported in the order of the list, with its position, and a refused segment does not
/// hide an overlap of the next segment with the last good one.
/// </summary>
[<Fact>]
let ``every fault of a segment list is reported in order and a refused segment does not hide an overlap`` () =
    same
        (Error [ SegmentRefused(0, SegmentStartsBeforeClock -1L) ])
        (Envelope.ofSegments [ StraightSegment(-1L, 0.0, 5L, 1.0) ])

    same
        (Error [ SegmentRefused(0, SegmentEndsBeforeStart(5L, 4L)) ])
        (Envelope.ofSegments [ StraightSegment(5L, 1.0, 4L, 0.0) ])

    same
        (Error [ SegmentRefused(0, LevelNotFinite Double.PositiveInfinity) ])
        (Envelope.ofSegments [ StraightSegment(0L, Double.PositiveInfinity, 5L, 1.0) ])

    same
        (Error [ SegmentRefused(0, LevelNotFinite Double.MaxValue) ])
        (Envelope.ofSegments [ StraightSegment(0L, Double.MaxValue, 5L, 1.0) ])

    same
        (Error [ SegmentRefused(0, LevelNotFinite Double.PositiveInfinity) ])
        (Envelope.ofSegments [ StraightSegment(0L, 0.0, 5L, Double.PositiveInfinity) ])

    same
        (Error [ SegmentRefused(0, LevelNotFinite Double.MaxValue) ])
        (Envelope.ofSegments [ StraightSegment(0L, 0.0, 5L, Double.MaxValue) ])

    let refusedOctaves =
        match Envelope.ofSegments [ ExponentialSegment(0L, 1.0, 5L, Double.NaN) ] with
        | Error [ SegmentRefused(0, OctavesRefused octaves) ] -> Double.IsNaN octaves
        | _ -> false

    same true refusedOctaves

    same
        (Error [ SegmentRefused(0, OctavesRefused 2000.0) ])
        (Envelope.ofSegments [ ExponentialSegment(0L, 1.0, 5L, 2000.0) ])

    same
        (Error [ SegmentsOverlap(1, 100L, 99L) ])
        (Envelope.ofSegments
            [ StraightSegment(0L, 0.0, 100L, 1.0)
              StraightSegment(99L, 0.0, 200L, 1.0) ])

    same
        (Error [ SegmentsOverlap(1, 200L, 50L) ])
        (Envelope.ofSegments
            [ StraightSegment(100L, 0.0, 200L, 1.0)
              StraightSegment(50L, 0.0, 60L, 1.0) ])

    same
        (Error
            [ SegmentRefused(0, SegmentStartsBeforeClock -1L)
              SegmentRefused(2, LevelNotFinite Double.PositiveInfinity)
              SegmentsOverlap(3, 100L, 99L) ])
        (Envelope.ofSegments
            [ StraightSegment(-1L, 0.0, 10L, 1.0)
              StraightSegment(0L, 0.0, 100L, 1.0)
              StraightSegment(20L, Double.PositiveInfinity, 40L, 1.0)
              StraightSegment(99L, 0.0, 200L, 1.0) ])

/// <summary>
/// A generated list of well-formed segments is accepted and gives the hand-evaluated value at every clock from zero to
/// its last end and five samples after.
/// </summary>
[<Property(MaxTest = 200)>]
let ``every well-formed list of segments gives the hand-evaluated value at every clock`` () =
    Prop.forAll (Arb.fromGen generatedSegments) (fun specifications ->
        let envelope = valid (Envelope.ofSegments specifications)

        let lastEnd =
            match List.tryLast specifications with
            | Some specification -> endOf specification
            | None -> 0L

        [ 0L .. lastEnd + 5L ]
        |> List.forall (fun clock ->
            let actual = at envelope clock

            match lastStartedBy specifications clock with
            | Some specification -> agreesAt specification clock actual
            | None ->
                match specifications with
                | first :: _ -> agreesBefore first actual
                | [] -> bitsOf actual = 0u))

/// <summary>
/// The same generated list reversed is refused with at least one overlap whenever it has two or more distinct starts.
/// </summary>
[<Property(MaxTest = 200)>]
let ``a reversed list with two or more distinct starts is refused with an overlap`` () =
    Prop.forAll (Arb.fromGen generatedSegments) (fun specifications ->
        let distinctStarts = specifications |> List.map startOf |> List.distinct |> List.length

        match distinctStarts >= 2 with
        | true ->
            match Envelope.ofSegments (List.rev specifications) with
            | Error faults ->
                faults
                |> List.exists (fun fault ->
                    match fault with
                    | SegmentsOverlap _ -> true
                    | SegmentRefused _ -> false)
            | Ok _ -> false
        | false -> true)

/// <summary>
/// The stored pieces case, rebuilt from its words by Envelope.ofSegments, gives its stored hash by both forms.
/// </summary>
[<Fact>]
let ``the pieces case gives its stored hash by both forms`` () =
    let words = storedInput "envelope-pieces"
    let clock = int64 (Array.item 0 words)
    let length = int (Array.item 1 words)
    let count = int (Array.item 2 words)
    let specifications = List.init count (fun index -> specificationOf words (3 + 7 * index))
    let envelope = valid (Envelope.ofSegments specifications)
    let expected = storedHash "envelope-pieces"
    StoredHash.expectHash expected (blockOf ByNumbers envelope clock length)
    StoredHash.expectHash expected (blockOf ByLanes envelope clock length)

/// <summary>
/// Filling blocks of the ring-pair envelope by either form allocates nothing over two hundred calls.
/// </summary>
[<Fact>]
let ``filling a block of the ring-pair envelope allocates nothing`` () =
    let envelope = ringPairEnvelope ()
    let target = Array.create 1027 0.0f
    let numbers () = Envelope.fillNumbers envelope 0L<sample> (Span<float32> target)
    let lanes () = Envelope.fillLanes envelope 0L<sample> (Span<float32> target)
    same 0L (bytesOverRuns 200 numbers)
    same 0L (bytesOverRuns 200 lanes)
