module Fonia.Primitives.Tests.EnvelopeCursorTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// A straight segment as the test states it.
/// </summary>
type private Hand =
    {
        /// The clock where the segment starts.
        BeginsAt: int64
        /// The value at the start.
        BeginsWith: float
        /// The clock where the segment ends.
        EndsAt: int64
        /// The value at the end.
        EndsWith: float
    }

/// <summary>
/// A straight segment from its four numbers.
/// </summary>
/// <param name="beginsAt">The clock where it starts.</param>
/// <param name="beginsWith">The value at the start.</param>
/// <param name="endsAt">The clock where it ends.</param>
/// <param name="endsWith">The value at the end.</param>
/// <returns>The segment.</returns>
let private straight beginsAt beginsWith endsAt endsWith =
    { BeginsAt = beginsAt
      BeginsWith = beginsWith
      EndsAt = endsAt
      EndsWith = endsWith }

/// <summary>
/// The value of one straight segment at a clock, by the closed form written out: the end value at or after the end, the
/// start value at or before the start, otherwise the start value plus the difference times the distance over the length in
/// double.
/// </summary>
/// <param name="segment">The segment.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value in double.</returns>
let private handValue segment clock =
    match clock >= segment.EndsAt, clock <= segment.BeginsAt with
    | true, _ -> segment.EndsWith
    | false, true -> segment.BeginsWith
    | false, false ->
        segment.BeginsWith
        + ((segment.EndsWith - segment.BeginsWith) * float (clock - segment.BeginsAt))
          / float (segment.EndsAt - segment.BeginsAt)

/// <summary>
/// The value of a list of straight segments at a clock, found by walking the whole list from its head: the last segment
/// that has started, the first segment's start value before it, zero for no segment.
/// </summary>
/// <param name="segments">The segments in the order of their start.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value rounded once to single precision.</returns>
let private naiveAt segments clock =
    let started =
        segments
        |> List.fold
            (fun found segment ->
                match segment.BeginsAt <= clock with
                | true -> Some segment
                | false -> found)
            None

    match started, segments with
    | Some segment, _ -> float32 (handValue segment clock)
    | None, first :: _ -> float32 first.BeginsWith
    | None, [] -> 0.0f

/// <summary>
/// The block a list of straight segments gives by the naive walk.
/// </summary>
/// <param name="segments">The segments.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private naiveBlock segments clock length = Array.init length (fun index -> naiveAt segments (clock + int64 index))

/// <summary>
/// An envelope of straight segments the test states.
/// </summary>
/// <param name="segments">The segments.</param>
/// <returns>The envelope; the test fails when it is refused.</returns>
let private envelopeOf segments =
    let specifications =
        segments
        |> List.map (fun segment -> StraightSegment(segment.BeginsAt, segment.BeginsWith, segment.EndsAt, segment.EndsWith))

    match Envelope.ofSegments specifications with
    | Ok envelope -> envelope
    | Error faults -> failwith $"an envelope of the test is refused: %A{faults}"

/// <summary>
/// The patterns of a block, so that a comparison is bit for bit.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// A block of an envelope by one of the two forms.
/// </summary>
/// <param name="form">The form.</param>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block, started from a value no envelope gives.</returns>
let private blockOf form envelope clock length =
    let target = Array.create length -99.0f

    match form with
    | ByNumbers -> Envelope.fillNumbers envelope (clock * 1L<sample>) (Span<float32> target)
    | ByLanes -> Envelope.fillLanes envelope (clock * 1L<sample>) (Span<float32> target)

    target

/// <summary>
/// Fails the test when a block differs from the naive block in any bit.
/// </summary>
/// <param name="name">The name of the case.</param>
/// <param name="form">The form.</param>
/// <param name="segments">The segments of the case.</param>
/// <param name="envelope">The envelope made from them.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
let private sameAsNaive name form segments envelope clock length =
    let expected = patternsOf (naiveBlock segments clock length)
    let actual = patternsOf (blockOf form envelope clock length)

    if expected <> actual then
        let first = Array.findIndex id (Array.map2 (<>) expected actual)
        Assert.Fail $"{name} {form} clock {clock} length {length}: first difference at index {first}: expected {expected[first]:x8} but got {actual[first]:x8}"

let private lengths = [ 0; 1; 2; 3; 4; 5; 127; 128; 129 ]

let private chain = [ straight 10L 0.0 20L 1.0; straight 20L 1.0 30L 0.25; straight 30L 0.25 50L 0.75; straight 50L 0.75 50L 0.1 ]

let private shorterThanASample =
    [ straight 5L 0.0 6L 1.0; straight 6L 0.5 7L 2.0; straight 7L 3.0 7L 4.0; straight 7L 5.0 9L 6.0; straight 9L 6.0 9L 7.0; straight 10L 7.0 11L 8.0 ]

let private coincidentStarts = [ straight 3L 1.0 3L 2.0; straight 3L 3.0 3L 4.0; straight 3L 5.0 12L 6.0; straight 12L 6.5 12L 7.0 ]

let private startsAtZero = [ straight 0L 1.0 4L 2.0; straight 4L 2.0 8L 3.0 ]

let private zeroLength = [ straight 8L 2.0 8L 3.0 ]

let private withGaps = [ straight 20L 1.0 30L 2.0; straight 70L 2.0 90L 0.0; straight 130L 3.0 131L 4.0 ]

let private dense = [ for k in 0L .. 7L -> straight (40L * k) (float k) (40L * k + 40L) (float k + 1.0) ]

let private silent = []

let private cases =
    [ "chain", chain
      "shorter than a sample", shorterThanASample
      "coincident starts", coincidentStarts
      "starts at zero", startsAtZero
      "zero length", zeroLength
      "with gaps", withGaps
      "dense", dense
      "silent", silent ]

/// <summary>
/// The last clock worth starting a block at for a list of segments: a little after its last start.
/// </summary>
/// <param name="segments">The segments.</param>
/// <returns>The clock.</returns>
let private lastClockOf segments =
    match List.tryLast segments with
    | Some last -> max last.BeginsAt last.EndsAt + 3L
    | None -> 5L

/// <summary>
/// For every case, every call length and every clock to just after the last segment, so that a block starts on a boundary,
/// ends on one, holds two and three of them, or none, the lane form and the scalar form give the bits of a walk from the
/// head for every sample.
/// </summary>
[<Fact>]
let ``every block of every case has the bits of a walk from the head for each sample`` () =
    for name, segments in cases do
        let envelope = envelopeOf segments

        for length in lengths do
            for clock in 0L .. lastClockOf segments do
                sameAsNaive name ByLanes segments envelope clock length
                sameAsNaive name ByNumbers segments envelope clock length

/// <summary>
/// A block cut in two at any index gives the bits of the whole.
/// </summary>
[<Fact>]
let ``a block cut anywhere in two gives the bits of the whole`` () =
    for name, segments in cases do
        let envelope = envelopeOf segments

        for clock in 0L .. lastClockOf segments do
            let whole = blockOf ByLanes envelope clock 129

            for cut in [ 0; 1; 2; 3; 4; 63; 64; 126; 127; 128; 129 ] do
                let second = blockOf ByLanes envelope (clock + int64 cut) (129 - cut)
                let joined = Array.append (blockOf ByLanes envelope clock cut) second

                if patternsOf whole <> patternsOf joined then
                    Assert.Fail $"{name} clock {clock} cut {cut}: the two parts differ from the whole"

/// <summary>
/// A release put into a running envelope: its new segment starts from the value the running one has there, and the
/// segments that start at or after it are dropped.
/// </summary>
/// <param name="segments">The running envelope's segments.</param>
/// <param name="release">The clock where the release starts.</param>
/// <returns>The segments after the release, by the naive evaluation of the value it starts from.</returns>
let private releasedHand segments release =
    let kept = segments |> List.filter (fun segment -> segment.BeginsAt < release)
    kept @ [ straight release (float (naiveAt segments release)) (release + 7L) 0.0 ]

/// <summary>
/// A release arriving at the first, a middle and the last sample of a block, at every clock of a sweep, leaves the block
/// with the bits of a walk from the head over the released segments.
/// </summary>
[<Fact>]
let ``a release arriving at the first, a middle or the last sample of a block gives the bits of the naive walk`` () =
    for name, segments in cases do
        let running = envelopeOf segments

        for length in [ 1; 2; 127; 128; 129 ] do
            for clock in 0L .. lastClockOf segments do
                for arrival in [ 0; length / 2; length - 1 ] do
                    let release = clock + int64 arrival
                    let released = releasedHand segments release

                    match Envelope.linearFrom running release (release + 7L) 0.0 with
                    | Ok envelope -> sameAsNaive $"{name} released at {release}" ByLanes released envelope clock length
                    | Error fault -> failwith $"a release of the test is refused: %A{fault}"

/// <summary>
/// The one-by-one evaluation of an envelope that holds exponential segments, by the function that walks from the head.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private walkedBlock envelope clock length =
    Array.init length (fun index -> Envelope.valueAt envelope ((clock + int64 index) * 1L<sample>))

/// <summary>
/// Exponential segments among straight ones, and an exponential release, are filled with the bits of the value at each
/// clock.
/// </summary>
[<Fact>]
let ``exponential segments among straight ones give the bits of the value at each clock`` () =
    let specifications =
        [ StraightSegment(4L, 0.5, 9L, 1.0)
          ExponentialSegment(9L, 1.0, 40L, -6.0)
          ExponentialSegment(40L, 0.01, 41L, 3.0)
          StraightSegment(41L, 0.2, 200L, 0.9)
          ExponentialSegment(200L, 1.0, 330L, -9.0) ]

    match Envelope.ofSegments specifications with
    | Error faults -> failwith $"an envelope of the test is refused: %A{faults}"
    | Ok envelope ->
        for length in lengths do
            for clock in 0L .. 340L do
                let expected = patternsOf (walkedBlock envelope clock length)
                let actual = patternsOf (blockOf ByLanes envelope clock length)

                if expected <> actual then
                    Assert.Fail $"clock {clock} length {length}: the block differs from the values one by one"

                match Envelope.exponentialFrom envelope (clock + int64 (length / 2)) (clock + int64 length + 9L) -4.0 with
                | Ok released ->
                    let expectedReleased = patternsOf (walkedBlock released clock length)
                    let actualReleased = patternsOf (blockOf ByLanes released clock length)

                    if expectedReleased <> actualReleased then
                        Assert.Fail $"clock {clock} length {length}: the released block differs from the values one by one"
                | Error fault -> failwith $"a release of the test is refused: %A{fault}"

/// <summary>
/// The stretches of a block as the fill walks them, each as its first index and the index after its last.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The stretches in order.</returns>
let private stretchesOf envelope clock length =
    let at = clock * 1L<sample>

    Envelope.firstStretch envelope at length
    |> List.unfold (function
        | ValueNone -> None
        | ValueSome stretch -> Some((stretch.BlockFrom, stretch.BlockStop), Envelope.nextStretch at length stretch))

/// <summary>
/// The stretches a block must have, written from the starts of the segments: one from the block's first sample, then one
/// at each distinct start that falls after the first sample and before the end, and no stretch for a block of no samples.
/// </summary>
/// <param name="segments">The segments of the case.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The stretches in order.</returns>
let private handStretches segments clock length =
    let cuts =
        segments
        |> List.map (fun segment -> segment.BeginsAt - clock)
        |> List.filter (fun cut -> cut > 0L && cut < int64 length)
        |> List.distinct
        |> List.map int

    match length with
    | 0 -> []
    | _ -> List.pairwise (0 :: cuts @ [ length ])

/// <summary>
/// A block is cut into stretches at the starts of the segments that fall inside it and nowhere else: every case, every
/// call length and every clock to just after the last segment give exactly the stretches written from the starts, so that
/// the segments are passed once, never more than one stretch for each segment and one, whatever the length of the block.
/// </summary>
[<Fact>]
let ``a block is cut into stretches at the starts of the segments inside it and nowhere else`` () =
    for name, segments in cases do
        let envelope = envelopeOf segments

        for length in lengths do
            for clock in 0L .. lastClockOf segments do
                let stretches = stretchesOf envelope clock length

                if stretches <> handStretches segments clock length then
                    Assert.Fail $"{name} clock {clock} length {length}: stretches %A{stretches}, expected %A{handStretches segments clock length}"

                if List.length stretches > List.length segments + 1 then
                    Assert.Fail $"{name} clock {clock} length {length}: {List.length stretches} stretches for {List.length segments} segments"

/// <summary>
/// Segments that start at every offset within a group of four samples of the block, to a group of eight and beyond.
/// </summary>
/// <param name="clock">The clock of the block's first sample.</param>
/// <param name="offset">The offset of the first start from it.</param>
/// <returns>The segments.</returns>
let private startingAt clock offset =
    let first = clock + int64 offset

    [ straight first 0.0 (first + 6L) 1.0
      straight (first + 6L) 1.0 (first + 9L) 0.5
      straight (first + 13L) 2.0 (first + 200L) 3.0 ]

/// <summary>
/// The lane fill gives the bits of the scalar fill at every block length that exercises a path: none, one, one less and
/// one more than the lane width and its double, and a length that is no multiple of four; with a stretch boundary at every
/// offset within a group of four samples, and in every case of the file.
/// </summary>
[<Fact>]
let ``the lane fill equals the number fill bit for bit at every length and every offset of a boundary`` () =
    let blockLengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129 ]

    let compare name segments clock length =
        let envelope = envelopeOf segments
        let numbers = patternsOf (blockOf ByNumbers envelope clock length)
        let lanes = patternsOf (blockOf ByLanes envelope clock length)

        if numbers <> lanes then
            Assert.Fail $"{name} clock {clock} length {length}: the lane fill differs from the number fill"

    for clock in [ 0L; 1L; 2L; 3L; 4L; 5L ] do
        for offset in 0..9 do
            for length in blockLengths do
                compare $"boundary at offset {offset}" (startingAt clock offset) clock length

    for name, segments in cases do
        for length in blockLengths do
            for clock in 0L .. lastClockOf segments do
                compare name segments clock length

let private generatedSegments =
    gen {
        let! count = Gen.choose (0, 6)
        let! parts = Gen.listOfLength count (gen {
            let! gap = Gen.choose (0, 5)
            let! length = Gen.choose (0, 8)
            let! first = Gen.choose (0, 16)
            let! second = Gen.choose (0, 16)
            return gap, length, float first / 8.0, float second / 8.0
        })

        return
            parts
            |> List.fold
                (fun (reached, made) (gap, length, first, second) ->
                    let startSample = reached + int64 gap
                    let segment = straight startSample first (startSample + int64 length) second
                    startSample + int64 length, made @ [ segment ])
                (0L, [])
            |> snd
    }

/// <summary>
/// Any list of straight segments with any block gives the bits of the naive walk.
/// </summary>
[<Property(MaxTest = 300)>]
let ``any list of straight segments gives the bits of the naive walk for any block`` () =
    let blocks = gen {
        let! segments = generatedSegments
        let! clock = Gen.choose (0, 80)
        let! length = Gen.elements lengths
        return segments, int64 clock, length
    }

    Prop.forAll (Arb.fromGen blocks) (fun (segments, clock, length) ->
        let envelope = envelopeOf segments
        patternsOf (naiveBlock segments clock length) = patternsOf (blockOf ByLanes envelope clock length))
