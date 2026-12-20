module Fonia.Play.Tests.ReplayTests

open System
open Xunit
open Fonia
open Fonia.Resample
open Fonia.Wav
open Fonia.Play.Tests.PacedDevice

/// <summary>
/// A recording from a rate and the samples of each channel, which must be a recording.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The recording.</returns>
let private recordingOf rate channels =
    match Recording.create rate channels with
    | Ok recording -> recording
    | Error fault -> failwith $"the recording was refused: %A{fault}"

/// <summary>
/// A replay that must be made.
/// </summary>
/// <param name="rate">The device's rate.</param>
/// <param name="channels">The device's channels.</param>
/// <param name="recording">The recording.</param>
/// <returns>The replay.</returns>
let private replayOf rate channels recording =
    match Replay.make rate channels recording with
    | Ok replay -> replay
    | Error fault -> failwith $"the replay was refused: %A{fault}"

/// <summary>
/// Everything a replay gives when it is asked for blocks of a size in turn, until it gives none.
/// </summary>
/// <param name="block">The frames asked each time.</param>
/// <param name="channels">The channels of the device's frame.</param>
/// <param name="replay">The replay.</param>
/// <returns>The samples, interleaved by channel.</returns>
let private drained block channels replay =
    let target = Array.create (block * channels) 99.0f

    let rec go position gathered =
        let given = Replay.fill replay position (Span<float32>(target))

        match given with
        | 0 -> List.rev gathered |> Array.concat
        | _ -> go (position + given) (Array.sub target 0 (given * channels) :: gathered)

    go 0 []

/// <summary>
/// The largest sum of the magnitudes of a row of the plan's table: the most a unit input can move an output.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>The sum.</returns>
let private rowMagnitude plan =
    (Plan.table plan).ToArray()
    |> Array.chunkBySize (2 * Plan.latency plan)
    |> Array.map (Array.sumBy (abs >> float))
    |> Array.max

/// <summary>
/// The resampler's own stated bound on the difference between an output and the ideal output, for inputs whose amplitudes add to at most one: the number of images times the stop-band figure, and three roundings to float32.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>up delta + 2^-24 (2 S + 2), with delta the stop-band figure as an amplitude.</returns>
let private stageBound plan =
    let delta = Math.Pow(10.0, -Quality.standard.StopBandDecibels / 20.0)
    float (Plan.upFactor plan) * delta + Math.Pow(2.0, -24.0) * (2.0 * rowMagnitude plan + 2.0)

/// <summary>
/// The plan of the standard quality, which must be made.
/// </summary>
/// <param name="inRate">The recording's rate.</param>
/// <param name="outRate">The device's rate.</param>
/// <returns>The plan.</returns>
let private planOf inRate outRate =
    match Plan.make Quality.standard inRate outRate with
    | Ok plan -> plan
    | Error fault -> failwith $"the plan was refused: %A{fault}"

/// <summary>
/// Whether the whole window of an output lies inside the recording, so that no edge reaches it.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="length">The frames of the recording.</param>
/// <param name="output">The index of the output.</param>
/// <returns>Whether the window c - T + 1 to c + T is inside zero to length - 1.</returns>
let private interior plan length output =
    let centre = int (int64 output * int64 (Plan.downFactor plan) / int64 (Plan.upFactor plan))
    centre - Plan.latency plan + 1 >= 0 && centre + Plan.latency plan <= length - 1

let private pairs = [ 44100, 48000; 48000, 44100; 32000, 44100; 8000, 48000; 96000, 44100 ]

/// <summary>
/// A recording with no frame has no frame at the device's rate, and nothing is given however much is asked, and the same at the same rate.
/// </summary>
[<Fact>]
let ``an empty recording gives nothing`` () =
    for inRate, outRate in [ 44100, 48000; 48000, 48000 ] do
        let replay = replayOf outRate 2 (recordingOf inRate [| [||] |])
        same 0 (Replay.frames replay)
        same [||] (drained 64 2 replay)
        same 0 (Replay.fill replay 0 (Span<float32>(Array.zeroCreate 8)))

/// <summary>
/// A recording of one frame is two frames at 48000 from 44100, since the second falls at 0.92 of the first's time, which is inside the recording's span; its first is the filter's own response at its centre: the cut-off is 38 fortieths of the lower Nyquist frequency (the plan's own statement), so the ideal low-pass impulse peaks at 38 / 40 of the frame, here 0.475 of 0.5, within the stated bound.
/// </summary>
[<Fact>]
let ``a recording of one frame has the frames its span covers`` () =
    let replay = replayOf 48000 1 (recordingOf 44100 [| [| 0.5f |] |])
    same 2 (Replay.frames replay)
    let heard = drained 8 1 replay
    same 2 heard.Length
    Assert.InRange(abs (float heard[0] - 0.5 * 38.0 / 40.0), 0.0, stageBound (planOf 44100 48000))
    Assert.True(Single.IsFinite heard[1])

/// <summary>
/// At the same rate the recording is given back unchanged, bit for bit, in as many frames as it has.
/// </summary>
[<Fact>]
let ``at the same rate the recording is the same bits`` () =
    let samples = Array.init 1000 (fun index -> float32 (sin (0.01 * float index)) * 0.7f)
    let replay = replayOf 48000 1 (recordingOf 48000 [| samples |])
    same 1000 (Replay.frames replay)
    same (Array.map BitConverter.SingleToInt32Bits samples) (drained 64 1 replay |> Array.map BitConverter.SingleToInt32Bits)

/// <summary>
/// The length at the device's rate is the length of the span the recording covers, rounded up: frames times the new rate over the old.
/// </summary>
[<Fact>]
let ``the frames at the device's rate cover the recording's span`` () =
    for inRate, outRate in pairs do
        for length in [ 1; 2; 1500; 44100 ] do
            let expected = int ((int64 length * int64 outRate + int64 inRate - 1L) / int64 inRate)
            let replay = replayOf outRate 1 (recordingOf inRate [| Array.zeroCreate length |])
            same expected (Replay.frames replay)
            same expected (Array.length (drained 480 1 replay))

/// <summary>
/// A constant comes out the same constant at every output whose window lies inside the recording, within the resampler's stated bound.
/// </summary>
[<Fact>]
let ``a constant is the same constant within the stated bound`` () =
    let length = 1500

    for inRate, outRate in pairs do
        let plan = planOf inRate outRate
        let heard = drained 480 1 (replayOf outRate 1 (recordingOf inRate [| Array.create length 1.0f |]))
        let compared = [ 0 .. heard.Length - 1 ] |> List.filter (interior plan length)
        Assert.True(2 * compared.Length > heard.Length, $"{inRate} to {outRate}: only {compared.Length} of {heard.Length} compared")

        for output in compared do
            let difference = abs (float heard[output] - 1.0)

            if difference > stageBound plan then
                Assert.Fail $"{inRate} to {outRate}, output {output}: {difference} above {stageBound plan}"

/// <summary>
/// A sine inside the pass band, at a tenth, a half and nine tenths of the lower Nyquist frequency, comes out as the same sine at the device's rate, at each interior output within the stated bound plus the error of the ideal's argument.
/// </summary>
[<Fact>]
let ``a sine is the same sine at the new rate within the stated bound`` () =
    let length = 1500

    for inRate, outRate in pairs do
        let plan = planOf inRate outRate

        for fraction in [ 0.1; 0.5; 0.9 ] do
            let frequency = fraction * 0.5 * min 1.0 (float outRate / float inRate)
            let ideal time = sin (2.0 * Math.PI * frequency * time + 0.3)
            let samples = Array.init length (fun index -> float32 (ideal (float index)))
            let heard = drained 480 1 (replayOf outRate 1 (recordingOf inRate [| samples |]))
            let compared = [ 0 .. heard.Length - 1 ] |> List.filter (interior plan length)
            Assert.True(2 * compared.Length > heard.Length, $"{inRate} to {outRate}: only {compared.Length} compared")
            let bound = stageBound plan + 2.0 * Math.PI * frequency * float length * Math.Pow(2.0, -52.0)

            for output in compared do
                let time = float output * float (Plan.downFactor plan) / float (Plan.upFactor plan)
                let difference = abs (float heard[output] - ideal time)

                if difference > bound then
                    Assert.Fail $"{inRate} to {outRate} at {fraction}, output {output}: {difference} above {bound}"

/// <summary>
/// A pair of rates whose ratio has large factors (44101 to 48000, coprime) is refused as a value by the resampler's own limit, with the factor that is too large, and no replay is made.
/// </summary>
[<Fact>]
let ``a ratio that is no simple fraction is refused with its factor`` () =
    match Replay.make 48000 1 (recordingOf 44101 [| Array.zeroCreate 10 |]) with
    | Error(RateRefused(RatioTooLarge factor)) -> same 48000 factor
    | other -> Assert.Fail $"expected the ratio to be refused, got %A{other.IsOk}"

/// <summary>
/// A rate that is not positive on the device's side is refused, as is a device with no channel.
/// </summary>
[<Fact>]
let ``a rate or a channel count that is not positive is refused`` () =
    match Replay.make 0 1 (recordingOf 48000 [| [| 0.0f |] |]) with
    | Error(RateRefused(RateNotPositive 0)) -> ()
    | other -> Assert.Fail $"expected the rate to be refused, got %A{other.IsOk}"

    match Replay.make 48000 0 (recordingOf 48000 [| [| 0.0f |] |]) with
    | Error(DeviceChannelsNotPositive 0) -> ()
    | other -> Assert.Fail $"expected the channels to be refused, got %A{other.IsOk}"

/// <summary>
/// One channel is copied to every channel of the device, as the backends' spread does; the channels are the same bits.
/// </summary>
[<Fact>]
let ``one channel is copied to every channel of the device`` () =
    for channels in [ 1; 2; 6 ] do
        let replay = replayOf 48000 channels (recordingOf 48000 [| [| 0.25f; -0.5f; 0.75f |] |])
        same CopiedToEveryChannel (Replay.placement replay)
        same (Array.collect (fun sample -> Array.create channels sample) [| 0.25f; -0.5f; 0.75f |]) (drained 8 channels replay)

/// <summary>
/// As many channels as the device has go to the same channels; fewer go to the first channels and the rest of the frame is silent, as the Windows backend's channel map does.
/// </summary>
[<Fact>]
let ``channels go to the first channels of the device and the rest are silent`` () =
    let two = recordingOf 48000 [| [| 0.25f; 0.5f |]; [| -0.25f; -0.5f |] |]
    let straight = replayOf 48000 2 two
    same FirstChannelsThenSilence (Replay.placement straight)
    same [| 0.25f; -0.25f; 0.5f; -0.5f |] (drained 8 2 straight)
    let wider = replayOf 48000 6 two
    same [| 0.25f; -0.25f; 0.0f; 0.0f; 0.0f; 0.0f; 0.5f; -0.5f; 0.0f; 0.0f; 0.0f; 0.0f |] (drained 8 6 wider)

/// <summary>
/// Several channels on a device of one channel are averaged, in double and narrowed once, the rule of the measures' mono mix; more channels than a device of more than one has are refused with both counts, since no rule states a fold.
/// </summary>
[<Fact>]
let ``several channels on one channel are averaged and too many for more are refused`` () =
    let three = recordingOf 48000 [| [| 0.25f; 1.0f |]; [| 0.75f; -1.0f |]; [| 0.5f; 0.5f |] |]
    let one = replayOf 48000 1 three
    same AveragedThenCopied (Replay.placement one)
    same [| 0.5f; float32 (0.5 / 3.0) |] (drained 8 1 one)

    match Replay.make 48000 2 three with
    | Error(ChannelsDoNotFit(3, 2)) -> ()
    | other -> Assert.Fail $"expected the three channels to be refused on two, got %A{other.IsOk}"

/// <summary>
/// However the recording is cut into blocks, with the last block ending inside the recording or after it, the samples are the same bits; the last block is short by exactly what is left, and nothing is given after the end.
/// </summary>
[<Fact>]
let ``any cut into blocks gives the same bits and the end falls inside a block`` () =
    let samples = Array.init 3000 (fun index -> float32 (sin (0.003 * float index)))
    let replay = replayOf 48000 2 (recordingOf 44100 [| samples |])
    let whole = drained 100000 2 replay
    same (2 * Replay.frames replay) whole.Length

    for block in [ 1; 7; 479; 480; 481; 4096 ] do
        same (Array.map BitConverter.SingleToInt32Bits whole) (drained block 2 replay |> Array.map BitConverter.SingleToInt32Bits)

    let frames = Replay.frames replay
    let target = Array.create (2 * (frames + 5)) 7.0f
    same frames (Replay.fill replay 0 (Span<float32>(target)))
    same 0 (Replay.fill replay frames (Span<float32>(target)))
    same 3 (Replay.fill replay (frames - 3) (Span<float32>(target)))
    same 0 (Replay.fill replay (frames + 10) (Span<float32>(target)))

/// <summary>
/// A replay is a value: the same call twice gives the same bits, whatever was filled in between.
/// </summary>
[<Fact>]
let ``the same position gives the same frames every time`` () =
    let replay = replayOf 48000 2 (recordingOf 44100 [| Array.init 2000 (fun index -> float32 (cos (0.02 * float index))) |])
    let first = Array.zeroCreate 64
    let second = Array.zeroCreate 64
    Replay.fill replay 100 (Span<float32>(first)) |> ignore
    Replay.fill replay 0 (Span<float32>(Array.zeroCreate 64)) |> ignore
    Replay.fill replay 100 (Span<float32>(second)) |> ignore
    same (Array.map BitConverter.SingleToInt32Bits first) (Array.map BitConverter.SingleToInt32Bits second)

/// <summary>
/// A recording of a WAV file written and read back plays through the port on a device of another rate: what the device is given is what the replay gives offline, bit for bit, and the device is released.
/// </summary>
[<Fact>]
let ``a wav file is played through the port at the device's rate`` () =
    let samples = Array.init 4410 (fun index -> 0.5f * float32 (sin (2.0 * Math.PI * 440.0 * float index / 44100.0)))
    let original = recordingOf 44100 [| samples |]

    match WavWriter.write original Float32 with
    | Error fault -> Assert.Fail $"the file was not written: %A{fault}"
    | Ok bytes ->
        match WavReader.read bytes with
        | Error fault -> Assert.Fail $"the file was not read: %A{fault}"
        | Ok read ->
            let pacing = paced 48000 true
            same (Ok()) (Playing.recording pacing.Backend PlaySettings.standard read)
            same 1 (pacing.Released())
            let expected = drained 512 1 (replayOf 48000 1 original)
            same (Array.map BitConverter.SingleToInt32Bits expected) (pacing.Heard() |> Array.truncate expected.Length |> Array.map BitConverter.SingleToInt32Bits)
            same expected.Length (pacing.Heard() |> Array.length |> min expected.Length)

/// <summary>
/// A recording the device cannot take, here three channels on a device of one with no fold stated for two, is a typed fault, and the device is released.
/// </summary>
[<Fact>]
let ``a recording that does not fit is a fault and the device is released`` () =
    let pacing = paced 48000 true
    let wide = recordingOf 48000 [| [| 0.0f |]; [| 0.0f |] |]

    match Playing.recording pacing.Backend PlaySettings.standard wide with
    | Ok() -> same 1 (pacing.Released())
    | Error fault -> Assert.Fail $"a recording of two channels is averaged on a device of one, got %A{fault}"

    let impossible = recordingOf 44101 [| [| 0.0f |] |]

    match Playing.recording pacing.Backend PlaySettings.standard impossible with
    | Error(RecordingRefused(RateRefused(RatioTooLarge 48000))) -> same 2 (pacing.Released())
    | other -> Assert.Fail $"expected the ratio to be refused, got %A{other}"
