module Fonia.Wav.Tests.WavWriterRoundTripTests

open System
open FsCheck.Xunit
open Xunit
open Fonia.Wav

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The recording a test states, or a failed test when it is not one.
/// </summary>
/// <param name="rate">The sample rate.</param>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The recording.</returns>
let private recordingOf rate channels =
    match Recording.create rate channels with
    | Ok recording -> recording
    | Error error -> failwithf "the recording was refused with %A" error

/// <summary>
/// The bytes the writer makes, or a failed test when it refuses.
/// </summary>
/// <param name="format">The format of the samples.</param>
/// <param name="recording">The recording to write.</param>
/// <returns>The bytes of the file.</returns>
let private written format recording =
    match WavWriter.write recording format with
    | Ok memory -> memory.ToArray()
    | Error error -> failwithf "the writer refused with %A" error

/// <summary>
/// The recording the reader reads from bytes, or a failed test when it refuses.
/// </summary>
/// <param name="octets">The bytes of the file.</param>
/// <returns>The recording.</returns>
let private readBack octets =
    match WavReader.read (ReadOnlyMemory(Array.copy octets)) with
    | Ok recording -> recording
    | Error error -> failwithf "the reader refused with %A" error

/// <summary>
/// Writes a recording and reads it back.
/// </summary>
/// <param name="format">The format of the samples.</param>
/// <param name="recording">The recording to round-trip.</param>
/// <returns>The recording the reader gives.</returns>
let private roundTrip format recording =
    written format recording |> readBack

/// <summary>
/// The 32 bits of every sample of every channel.
/// </summary>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The bits of each sample.</returns>
let private bitsOf channels =
    channels |> Array.map (Array.map BitConverter.SingleToInt32Bits)

/// <summary>
/// Fails the test when two recordings differ in rate, channel count, frame count or the bits of any sample.
/// </summary>
/// <param name="expected">The recording stated by hand.</param>
/// <param name="actual">The recording the code produced.</param>
let private sameRecording expected actual =
    if not (Recording.sameBits expected actual) then
        Assert.Fail $"expected %A{bitsOf (Recording.channels expected)} but got %A{bitsOf (Recording.channels actual)}"

/// <summary>
/// Fails the test when a recording does not have the stated rate, channel count and frame count.
/// </summary>
/// <param name="rate">The sample rate stated by hand.</param>
/// <param name="channelCount">The channel count stated by hand.</param>
/// <param name="frameCount">The frame count stated by hand.</param>
/// <param name="recording">The recording to check.</param>
let private expectShape rate channelCount frameCount recording =
    same rate (Recording.sampleRate recording)
    same channelCount (Recording.channelCount recording)
    same frameCount (Recording.frameCount recording)

/// <summary>
/// Whether a sample read back from an integer format is on the grid, in range and within half a step or clipped as stated.
/// </summary>
/// <param name="bits">The bits of the integer format.</param>
/// <param name="step">One integer step.</param>
/// <param name="sample">The sample written.</param>
/// <param name="found">The sample read back.</param>
/// <returns>True when the read-back sample obeys the stated quantisation rules.</returns>
let private quantisationHolds bits step sample found =
    let x = float sample
    let r = float found
    let scale = Math.Pow(2.0, float (bits - 1))
    let units = r * scale
    let onGrid = units = Math.Truncate units
    let inRange = r >= -1.0 && r <= 1.0 - step

    let within =
        match x with
        | _ when x >= -1.0 && x <= 1.0 - step -> abs (r - x) <= step / 2.0
        | _ when x > 1.0 - step -> r = 1.0 - step
        | _ when x < -1.0 -> r = -1.0
        | _ -> false

    onGrid && inRange && within

/// <summary>
/// Whether every finite sample of a list written in an integer format reads back within its quantisation rules.
/// </summary>
/// <param name="format">The integer format.</param>
/// <param name="bits">The bits of the integer format.</param>
/// <param name="step">One integer step.</param>
/// <param name="values">The sample values; those not finite are dropped.</param>
/// <returns>True when every sample reads back within the stated rules.</returns>
let private quantises format bits step values =
    let samples = values |> List.filter Single.IsFinite |> List.toArray
    let read = roundTrip format (recordingOf 44100 [| samples |])
    let readChannels = Recording.channels read

    Array.forall2 (fun sample found -> quantisationHolds bits step sample found) samples readChannels[0]

let private rates = [ 8000; 44100; 48000; 96000 ]

/// <summary>
/// Finite float32 samples of one channel round-trip bit for bit at every standard rate with the shape unchanged.
/// </summary>
/// <param name="values">The sample values; those not finite are dropped.</param>
[<Property>]
let ``finite float32 mono samples round-trip bit for bit at every rate`` values =
    let finite = values |> List.filter Single.IsFinite
    let channels = [| List.toArray finite |]

    rates
    |> List.forall (fun rate ->
        let recording = recordingOf rate channels
        let read = roundTrip Float32 recording
        expectShape rate 1 (List.length finite) read
        Recording.sameBits recording read)

/// <summary>
/// Finite float32 samples of two channels with equal frames round-trip bit for bit at every standard rate.
/// </summary>
/// <param name="values">The interleaved sample values; those not finite are dropped.</param>
[<Property>]
let ``finite float32 stereo samples round-trip bit for bit at every rate`` values =
    let finite = values |> List.filter Single.IsFinite
    let frames = List.length finite / 2
    let interleaved = List.take (2 * frames) finite

    let channel start =
        interleaved
        |> List.indexed
        |> List.filter (fun (index, _) -> index % 2 = start)
        |> List.map snd
        |> List.toArray

    let channels = [| channel 0; channel 1 |]

    rates
    |> List.forall (fun rate ->
        let recording = recordingOf rate channels
        let read = roundTrip Float32 recording
        expectShape rate 2 frames read
        Recording.sameBits recording read)

/// <summary>
/// Finite float32 samples written as pcm16 read back on the grid, within half a step or clipped to the range.
/// </summary>
/// <param name="values">The sample values; those not finite are dropped.</param>
[<Property>]
let ``pcm16 quantises finite samples within half a step or clips to the range`` values =
    quantises Pcm16 16 (1.0 / 32768.0) values

/// <summary>
/// Finite float32 samples written as pcm24 read back on the grid, within half a step or clipped to the range.
/// </summary>
/// <param name="values">The sample values; those not finite are dropped.</param>
[<Property>]
let ``pcm24 quantises finite samples within half a step or clips to the range`` values =
    quantises Pcm24 24 (1.0 / 8388608.0) values

/// <summary>
/// Writing back what pcm16 or pcm24 reads gives the same bytes as the first write for one and two channels.
/// </summary>
/// <param name="values">The interleaved sample values; those not finite are dropped.</param>
[<Property>]
let ``writing back what pcm16 or pcm24 reads gives the same bytes`` values =
    let finite = values |> List.filter Single.IsFinite
    let frames = List.length finite / 2
    let interleaved = List.take (2 * frames) finite

    let channel start =
        interleaved
        |> List.indexed
        |> List.filter (fun (index, _) -> index % 2 = start)
        |> List.map snd
        |> List.toArray

    let mono = [| List.toArray finite |]
    let stereo = [| channel 0; channel 1 |]

    let holds format channels =
        let first = written format (recordingOf 44100 channels)
        let second = written format (readBack first)
        first = second

    [ Pcm16; Pcm24 ]
    |> List.forall (fun format -> holds format mono && holds format stereo)

/// <summary>
/// A recording with no frames round-trips unchanged in each format for one and two channels.
/// </summary>
[<Fact>]
let ``a recording with no frames round-trips in each format for one and two channels`` () =
    [ Float32; Pcm16; Pcm24 ]
    |> List.iter (fun format ->
        [ 1; 2 ]
        |> List.iter (fun channelCount ->
            let recording = recordingOf 44100 (Array.create channelCount Array.empty)
            let read = roundTrip format recording
            expectShape 44100 channelCount 0 read
            sameRecording recording read))

/// <summary>
/// A recording of one frame round-trips unchanged in each format for one and two channels with exact half values.
/// </summary>
[<Fact>]
let ``a recording of one frame round-trips in each format for one and two channels`` () =
    let mono = [| [| 0.5f |] |]
    let stereo = [| [| 0.25f |]; [| -0.5f |] |]

    [ Float32; Pcm16; Pcm24 ]
    |> List.iter (fun format ->
        [ 1, mono; 2, stereo ]
        |> List.iter (fun (channelCount, channels) ->
            let recording = recordingOf 48000 channels
            let read = roundTrip format recording
            expectShape 48000 channelCount 1 read
            sameRecording recording read))

/// <summary>
/// The largest and smallest float32 samples read back as the ends of the integer ranges and unchanged as float32.
/// </summary>
[<Fact>]
let ``the largest and smallest float32 samples read back as the ends of the range in each format`` () =
    let channels = [| [| Single.MaxValue; Single.MinValue |] |]

    let expected format =
        match format with
        | Float32 -> channels
        | Pcm16 -> [| [| 1.0f - 1.0f / 32768.0f; -1.0f |] |]
        | Pcm24 -> [| [| 1.0f - 1.0f / 8388608.0f; -1.0f |] |]

    [ Float32; Pcm16; Pcm24 ]
    |> List.iter (fun format ->
        let read = roundTrip format (recordingOf 96000 channels)
        expectShape 96000 1 2 read
        sameRecording (recordingOf 96000 (expected format)) read)

/// <summary>
/// One and minus one read back as the upper end and minus one in the integer formats and unchanged as float32.
/// </summary>
[<Fact>]
let ``one and minus one read back as the ends of the range in each format`` () =
    let channels = [| [| 1.0f; -1.0f |] |]

    let expected format =
        match format with
        | Float32 -> channels
        | Pcm16 -> [| [| 1.0f - 1.0f / 32768.0f; -1.0f |] |]
        | Pcm24 -> [| [| 1.0f - 1.0f / 8388608.0f; -1.0f |] |]

    [ Float32; Pcm16; Pcm24 ]
    |> List.iter (fun format ->
        let read = roundTrip format (recordingOf 44100 channels)
        expectShape 44100 1 2 read
        sameRecording (recordingOf 44100 (expected format)) read)

/// <summary>
/// The smallest positive subnormal reads back as zero in the integer formats and unchanged as float32.
/// </summary>
[<Fact>]
let ``the smallest positive subnormal reads back as zero in the integer formats and unchanged as float32`` () =
    let channels = [| [| BitConverter.Int32BitsToSingle 1 |] |]

    let expected format =
        match format with
        | Float32 -> channels
        | Pcm16
        | Pcm24 -> [| [| 0.0f |] |]

    [ Float32; Pcm16; Pcm24 ]
    |> List.iter (fun format ->
        let read = roundTrip format (recordingOf 44100 channels)
        expectShape 44100 1 1 read
        sameRecording (recordingOf 44100 (expected format)) read)

/// <summary>
/// Pcm16 samples exactly between two integer steps read back to the even step as the seven hand-built values state.
/// </summary>
[<Fact>]
let ``pcm16 samples exactly between two steps read back to the even step as stated by hand`` () =
    let samples =
        [|
            -7.62939453125e-05f
            -4.57763671875e-05f
            -1.52587890625e-05f
            1.52587890625e-05f
            4.57763671875e-05f
            7.62939453125e-05f
            1.068115234375e-04f
        |]

    let expected =
        [|
            -6.103515625e-05f
            -6.103515625e-05f
            0.0f
            0.0f
            6.103515625e-05f
            6.103515625e-05f
            0.0001220703125f
        |]

    let read = roundTrip Pcm16 (recordingOf 44100 [| samples |])
    expectShape 44100 1 7 read
    sameRecording (recordingOf 44100 [| expected |]) read

/// <summary>
/// Pcm24 samples exactly between two integer steps read back to the even step as the seven hand-built values state.
/// </summary>
[<Fact>]
let ``pcm24 samples exactly between two steps read back to the even step as stated by hand`` () =
    let samples =
        [|
            -2.98023223876953125e-07f
            -1.78813934326171875e-07f
            -5.9604644775390625e-08f
            5.9604644775390625e-08f
            1.78813934326171875e-07f
            2.98023223876953125e-07f
            4.17232513427734375e-07f
        |]

    let expected =
        [|
            -2.384185791015625e-07f
            -2.384185791015625e-07f
            0.0f
            0.0f
            2.384185791015625e-07f
            2.384185791015625e-07f
            4.76837158203125e-07f
        |]

    let read = roundTrip Pcm24 (recordingOf 44100 [| samples |])
    expectShape 44100 1 7 read
    sameRecording (recordingOf 44100 [| expected |]) read

/// <summary>
/// A recording of one channel more than the block align holds is refused with its channel count in every format.
/// </summary>
[<Fact>]
let ``one channel more than the block align holds is refused with the channel count in every format`` () =
    [ Float32, 16384; Pcm16, 32768; Pcm24, 21846 ]
    |> List.iter (fun (format, channels) ->
        let recording = recordingOf 44100 (Array.create channels [| 0.0f |])

        same
            (Error(ChannelCountUnsupported channels))
            (WavWriter.write recording format |> Result.map (fun memory -> memory.ToArray())))
