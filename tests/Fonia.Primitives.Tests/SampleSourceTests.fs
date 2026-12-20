module Fonia.Primitives.Tests.SampleSourceTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

let private odd =
    [| 1.5f
       -0.0f
       BitConverter.UInt32BitsToSingle 0x7FC12345u
       Single.PositiveInfinity
       BitConverter.UInt32BitsToSingle 1u
       -3.25f
       0.0f |]

/// <summary>
/// The block a recording gives from a clock, written by hand: the sample at each clock inside the recording and positive zero outside it.
/// </summary>
/// <param name="samples">The samples recorded.</param>
/// <param name="clock">The clock of the first sample of the block.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private expectedBlock samples clock length =
    Array.init length (fun index ->
        let position = clock + int64 index

        match position >= 0L && position < int64 (Array.length samples) with
        | true -> samples[int position]
        | false -> 0.0f)

/// <summary>
/// The block a kernel form writes from a clock, in a block pre-filled with a sentinel that no sample equals.
/// </summary>
/// <param name="lanes">Whether the vector form is used.</param>
/// <param name="recording">The recording.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private written lanes recording clock length =
    let target = Array.create length (BitConverter.UInt32BitsToSingle 0xFFFF0001u)

    match lanes with
    | true -> SampleSource.fillLanes recording (clock * 1L<sample>) (Span<float32> target)
    | false -> SampleSource.fillNumbers recording (clock * 1L<sample>) (Span<float32> target)

    target

let private lengths = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

/// <summary>
/// A recording gives its samples from the clock, in both forms and at every length, and positive zero after its end.
/// </summary>
[<Fact>]
let ``a recording is read from its first sample and is silent after its end`` () =
    let recording = Clip.ofSamples 48000 odd

    for clock in [ 0L; 1L; 3L; 6L; 7L; 8L; 100L ] do
        for length in lengths do
            let expected = patternsOf (expectedBlock odd clock length)
            same expected (patternsOf (written true recording clock length))
            same expected (patternsOf (written false recording clock length))

/// <summary>
/// A not-a-number's payload, a minus zero, an infinity and a subnormal come out as they went in.
/// </summary>
[<Fact>]
let ``the samples come out as the bits that went in`` () =
    let recording = Clip.ofSamples 48000 odd
    let block = written true recording 0L 7
    same (patternsOf odd) (patternsOf block)
    same 0x7FC12345u (BitConverter.SingleToUInt32Bits block[2])
    same 0x80000000u (BitConverter.SingleToUInt32Bits block[1])
    same 0u (BitConverter.SingleToUInt32Bits (Array.head (written true recording 7L 1)))

/// <summary>
/// An empty recording is legal and silent; a recording of one sample has the sample and then silence.
/// </summary>
[<Fact>]
let ``an empty recording is silent and one of a single sample ends at once`` () =
    let empty = Clip.ofSamples 48000 [||]
    same 0 (Clip.length empty)

    for lanes in [ true; false ] do
        same (Array.create 9 0u) (patternsOf (written lanes empty 0L 9))
        same (Array.create 9 0u) (patternsOf (written lanes empty 5L 9))

    let single = Clip.ofSamples 48000 [| 0.75f |]
    same [| 0.75f; 0.0f; 0.0f; 0.0f; 0.0f |] (written true single 0L 5)
    same [| 0.0f; 0.0f |] (written true single 1L 2)

/// <summary>
/// The rate, the length and each sample's bits are read back as given.
/// </summary>
[<Fact>]
let ``a recording gives back its rate its length and its patterns`` () =
    let recording = Clip.ofSamples 44100 odd
    same 44100 (Clip.rate recording)
    same (Array.length odd) (Clip.length recording)
    same (patternsOf odd) (Array.init (Clip.length recording) (fun index -> Clip.patternAt index recording))
    same 0 (Clip.rate (Clip.ofSamples 0 odd))
    same -5 (Clip.rate (Clip.ofSamples -5 odd))

/// <summary>
/// Two recordings are equal and compare as equal exactly when their rates and their sample bits are equal.
/// </summary>
[<Fact>]
let ``recordings are equal by content`` () =
    let one = Clip.ofSamples 48000 odd
    same one (Clip.ofSamples 48000 (Array.copy odd))
    same 0 (compare one (Clip.ofSamples 48000 (Array.copy odd)))
    Assert.NotEqual(one, Clip.ofSamples 44100 odd)
    Assert.NotEqual(one, Clip.ofSamples 48000 (Array.append odd [| 0.0f |]))
    Assert.NotEqual(one, Clip.ofSamples 48000 (Array.truncate 6 odd))

    for index in 0 .. Array.length odd - 1 do
        let changed = Array.copy odd
        changed[index] <- BitConverter.UInt32BitsToSingle (BitConverter.SingleToUInt32Bits odd[index] ^^^ 1u)
        Assert.NotEqual(one, Clip.ofSamples 48000 changed)
        Assert.NotEqual(0, compare one (Clip.ofSamples 48000 changed))

    Assert.NotEqual(Clip.ofSamples 48000 [| 0.0f |], Clip.ofSamples 48000 [| -0.0f |])
    Assert.NotEqual(Clip.ofSamples 48000 [||], Clip.ofSamples 0 [||])

/// <summary>
/// The recording copies what it is given: changing the array afterwards changes nothing.
/// </summary>
[<Fact>]
let ``a recording is not changed by the array it was made from`` () =
    let samples = [| 1.0f; 2.0f; 3.0f |]
    let recording = Clip.ofSamples 48000 samples
    samples[1] <- 99.0f
    same [| 1.0f; 2.0f; 3.0f; 0.0f |] (written true recording 0L 4)

/// <summary>
/// The vector form equals the scalar form, and a block cut anywhere gives the bits of the block whole.
/// </summary>
[<Property(MaxTest = 200)>]
let ``a block cut anywhere is the block whole and the forms agree`` () =
    let blocks =
        Gen.zip3 (Gen.choose (0, 60)) (Gen.choose (0, 80)) (Gen.choose (0, 80))
        |> Gen.bind (fun (recorded, clock, length) ->
            Gen.arrayOfLength recorded (Gen.map BitConverter.UInt32BitsToSingle (Gen.choose (0, Int32.MaxValue) |> Gen.map2 (fun sign low -> uint32 low ||| sign) (Gen.elements [ 0u; 0x80000000u ])))
            |> Gen.map (fun samples -> samples, clock, length))

    Prop.forAll (Arb.fromGen blocks) (fun (samples, clock, length) ->
        let recording = Clip.ofSamples 48000 samples
        let whole = written true recording (int64 clock) length
        let cut = length / 3
        let first = written false recording (int64 clock) cut
        let second = written true recording (int64 (clock + cut)) (length - cut)

        patternsOf whole = patternsOf (Array.append first second)
        && patternsOf whole = patternsOf (written false recording (int64 clock) length)
        && patternsOf whole = patternsOf (expectedBlock samples (int64 clock) length))
