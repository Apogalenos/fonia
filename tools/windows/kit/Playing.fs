module Fonia.WindowsKit.Playing

open System
open System.Diagnostics
open System.Threading
open Fonia.Output
open Fonia.Place
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Engine
open Fonia.Engine.Tests

let longestPeak = 0.09f

/// <summary>
/// The samples of the score played, three quarters of a second at any rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <returns>The samples.</returns>
let lengthSamples rate = rate * 3 / 4

let scratchFrames = 16384

/// <summary>
/// What the render thread saw of each fill of the source, kept in arrays made before the stream starts: the clock's ticks and the thread's allocated bytes at the start of each fill, and the number of fills in a cell of one element.
/// </summary>
type Fills =
    {
        /// The ticks of the system's stopwatch at the start of each fill.
        Ticks: int64[]
        /// The bytes the thread had allocated at the start of each fill.
        Allocated: int64[]
        /// The fills so far, written by the render thread only.
        Count: int[]
    }

/// <summary>
/// What the tap was told of each buffer, kept in arrays made before the stream starts: the bytes of each buffer, how many buffers, and the bytes in all in cells of one element.
/// </summary>
type Sizes =
    {
        /// The bytes of each buffer told to the tap.
        Lengths: int[]
        /// The buffers told so far, written by the render thread only.
        Seen: int[]
        /// The bytes told so far, written by the render thread only.
        Total: int64[]
    }

/// <summary>
/// A tap that notes the size of each buffer it is told and passes the bytes on to the port's tap that keeps them.
/// </summary>
/// <param name="sizes">Where the sizes are noted.</param>
/// <param name="tapped">The port's tap with its readers.</param>
/// <returns>The tap.</returns>
let sizing sizes tapped =
    { new ITap with
        /// <summary>Notes the length and gives the bytes to the tap that keeps them.</summary>
        /// <param name="written">The bytes handed to the system.</param>
        member _.Observe written =
            let index = sizes.Seen[0]

            match index < sizes.Lengths.Length with
            | true ->
                sizes.Lengths[index] <- written.Length
                sizes.Seen[0] <- index + 1
            | false -> ()

            Volatile.Write(&sizes.Total[0], sizes.Total[0] + int64 written.Length)
            tapped.Tap.Observe written }

/// <summary>
/// The samples of bytes that are float32, little-endian.
/// </summary>
/// <param name="bytes">The bytes.</param>
/// <returns>The samples.</returns>
let samplesOf bytes =
    Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToSingle(bytes, index * 4))

/// <summary>
/// A source of one channel, which the source of many channels is made over.
/// </summary>
type Mono =
    {
        /// The source of one channel.
        Source: IFrameSource
    }

/// <summary>
/// A device of many channels, which the device of one channel is made over.
/// </summary>
type Wide =
    {
        /// The device of the endpoint's channels.
        Device: IDevice
    }

/// <summary>
/// A source of many channels over a source of one: each mono frame is scaled by a gain and copied to every channel, the rest of the buffer is silence, and the start of each fill is timed.
/// </summary>
/// <param name="channels">The channels of the buffer the system lends.</param>
/// <param name="gain">The gain, a float32.</param>
/// <param name="fills">Where the fills are noted.</param>
/// <param name="inner">The source of one channel.</param>
/// <returns>The source of many channels.</returns>
let spreadOver channels gain fills inner =
    let scratch = Array.zeroCreate<float32> scratchFrames

    { new IFrameSource with
        /// <summary>Fills the buffer in chunks from the inner source, copies each frame to every channel and clears the rest.</summary>
        /// <param name="target">The span lent by the loop over the system's buffer.</param>
        /// <returns>The frames of the buffer, all of them.</returns>
        member _.Fill target =
            let allocated = GC.GetAllocatedBytesForCurrentThread()
            let ticks = Stopwatch.GetTimestamp()
            let frames = target.Length / channels
            let index = fills.Count[0]

            for written in 0 .. scratchFrames .. frames - 1 do
                let wanted = min scratchFrames (frames - written)
                let given = max 0 (min wanted (inner.Source.Fill(Span<float32>(scratch, 0, wanted))))

                for frame in 0 .. given - 1 do
                    for channel in 0 .. channels - 1 do
                        target[channels * (written + frame) + channel] <- scratch[frame] * gain

                for sample in channels * (written + given) .. channels * (written + wanted) - 1 do
                    target[sample] <- 0.0f

            match index < fills.Ticks.Length with
            | true ->
                fills.Ticks[index] <- ticks
                fills.Allocated[index] <- allocated
                fills.Count[0] <- index + 1
            | false -> ()

            frames }

/// <summary>
/// A device of one channel over a device of many: what the player is started on, so the engine's mono render is spread to every channel by the source.
/// </summary>
/// <param name="channels">The channels of the endpoint.</param>
/// <param name="gain">The gain.</param>
/// <param name="fills">Where the fills are noted.</param>
/// <param name="inner">The device of many channels.</param>
/// <returns>The device.</returns>
let monoOver channels gain fills inner =
    { new IDevice with
        /// <summary>The inner device's offer.</summary>
        member _.Offered = inner.Device.Offered
        /// <summary>The inner device's grant, with one channel.</summary>
        member _.Granted = { inner.Device.Granted with GrantedChannels = 1 }
        /// <summary>The inner device's state.</summary>
        /// <returns>The state.</returns>
        member _.State() = inner.Device.State()
        /// <summary>Starts the inner device with the source spread to every channel.</summary>
        /// <param name="source">The player's source.</param>
        /// <returns>The inner device's answer.</returns>
        member _.Start source = inner.Device.Start(spreadOver channels gain fills { Source = source })
        /// <summary>Stops the inner device.</summary>
        /// <returns>The inner device's answer.</returns>
        member _.Stop() = inner.Device.Stop()
        /// <summary>The inner device's events of the port.</summary>
        /// <returns>The events, oldest first.</returns>
        member _.TakeEvents() = inner.Device.TakeEvents()
        /// <summary>What the device holds of the sound it was handed.</summary>
        /// <returns>The reading.</returns>
        member _.Ahead() = inner.Device.Ahead()
        /// <summary>The platform's means to run a thread ahead of others.</summary>
        /// <param name="frames">The frames of a turn.</param>
        /// <returns>The means.</returns>
        member _.Urgency frames = inner.Device.Urgency frames
        /// <summary>The inner device's latency.</summary>
        /// <returns>The answer.</returns>
        member _.Latency() = inner.Device.Latency() }

/// <summary>
/// How a play is paced: the wait for the sound to reach the system's buffers, and the frames the player holds ready before the device starts.
/// </summary>
type Pacing =
    {
        /// The milliseconds to wait for the whole sound to reach the system's buffers before the tap is read.
        PatienceMilliseconds: int
        /// The frames of the player's ring, all of which are rendered before the device starts.
        RingFrames: int
    }

let realTime = { PatienceMilliseconds = 6000; RingFrames = 8192 }

/// <summary>
/// The index of the first sample at which two arrays differ in bits, if they do.
/// </summary>
/// <param name="expected">The samples expected.</param>
/// <param name="actual">The samples heard.</param>
/// <returns>The index, or nothing when they are the same bit for bit as far as the shorter goes.</returns>
let firstDifference expected actual =
    let common = min (Array.length expected) (Array.length actual)

    Array.zip (Array.truncate common expected) (Array.truncate common actual)
    |> Array.tryFindIndex (fun (first, second) -> BitConverter.SingleToUInt32Bits first <> BitConverter.SingleToUInt32Bits second)

/// <summary>
/// Plays the reference score through the Windows backend with a tap at the seam and compares what the backend copied into the system's buffers with the offline render.
/// </summary>
/// <param name="calls">The system's calls: the real ones, or a fake.</param>
/// <param name="pacing">How long to wait for the sound and how much of it to hold ready before the device starts.</param>
/// <param name="request">What is asked of the device.</param>
/// <returns>The report lines and whether the tap equals the render and the player stopped cleanly, or why not.</returns>
let playOver calls pacing request =
    match calls.Read() with
    | Error failure -> Error $"the endpoint could not be read: %A{failure}"
    | Ok reading ->
        let channels = reading.Mix.Channels
        let rate = reading.Mix.Rate
        let length = lengthSamples rate
        let sizes = { Lengths = Array.zeroCreate 100000; Seen = [| 0 |]; Total = [| 0L |] }

        match Tap.make ((length + 8 * 16384) * channels * 4) with
        | Error fault -> Error $"the tap was refused: %A{fault}"
        | Ok tapped ->

        match WindowsDevice.openWith (SeamTaps.over (sizing sizes tapped) channels calls) request with
        | Error fault -> Error $"the device was not opened: %A{fault}"
        | Ok opened ->
            let granted = opened.Device.Granted

            match Score.render granted.GrantedRate 4 0.01 4096 ReadmeScore.definitions ReadmeScore.melody length with
            | Error fault -> Error $"the offline render was refused: %A{fault}"
            | Ok(rendered, _) ->
                let peak = rendered |> Array.fold (fun most sample -> max most (abs sample)) 0.0f
                let gain = longestPeak * 0.99f / peak
                let expected = rendered |> Array.collect (fun sample -> Array.create channels (sample * gain))
                let fills = { Ticks = Array.zeroCreate 100000; Allocated = Array.zeroCreate 100000; Count = [| 0 |] }

                match Score.definitions granted.GrantedRate ReadmeScore.definitions |> Result.mapError (fun faults -> $"%A{faults}") with
                | Error text -> Error text
                | Ok defined ->
                    match Engine.create granted.GrantedRate 4 0.01 defined with
                    | Error fault -> Error $"the engine was refused: %A{fault}"
                    | Ok engine ->
                        match Score.scheduleChecked engine ReadmeScore.melody with
                        | Error fault -> Error $"the score was refused: %A{fault}"
                        | Ok scheduled ->
                            let entered = Engine.enter scheduled engine
                            let layout = Result.defaultWith (fun fault -> failwith $"%A{fault}") StandardLayout.mono
                            let started = Stopwatch.GetTimestamp()

                            match Player.start (Player.settings layout pacing.RingFrames 1024) (LateStage.identity ()) entered (monoOver channels gain fills { Device = opened.Device }) with
                            | Error fault -> Error $"the player was refused: %A{fault}"
                            | Ok player ->
                                SpinWait.SpinUntil((fun () -> Volatile.Read(&sizes.Total[0]) >= int64 ((length + 2048) * channels * 4)), millisecondsTimeout = pacing.PatienceMilliseconds) |> ignore
                                let stopped = Player.stop player
                                opened.Poll()
                                let closed = opened.Close()
                                let heard = samplesOf (tapped.Captured()) |> Array.truncate (length * channels)
                                let buffers = sizes.Seen[0]
                                let frameCounts = Array.sub sizes.Lengths 0 buffers |> Array.map (fun bytes -> bytes / (channels * 4))
                                let count = fills.Count[0]
                                let intervals = [ for index in 1 .. min 20 count - 1 -> Stopwatch.GetElapsedTime(fills.Ticks[index - 1], fills.Ticks[index]).TotalMilliseconds ]
                                let firstFill = Stopwatch.GetElapsedTime(started, fills.Ticks[0]).TotalMilliseconds
                                let deltas = [ for index in 2 .. count - 1 -> fills.Allocated[index] - fills.Allocated[index - 1] ] |> List.distinct |> List.sort

                                let starved =
                                    match stopped with
                                    | Ok _ -> Player.underruns player
                                    | Error _ -> -1

                                let stoppedText =
                                    match stopped with
                                    | Ok _ -> "ok"
                                    | Error fault -> $"%A{fault}"

                                let difference = firstDifference expected heard
                                let equal = difference.IsNone && heard.Length = expected.Length
                                let wentWell = equal && stopped.IsOk

                                Ok(
                                    [ $"granted: {granted.GrantedRate} Hz, {granted.GrantedChannels} channels of the endpoint, {granted.GrantedEncoding}; the player's engine: 1 channel copied to all {channels}, gain {gain} (peak {peak * gain})"
                                      $"endpoint: {opened.Reading.EndpointId}; mix {opened.Reading.Mix}"
                                      $"stream: buffer {opened.Stream.BufferFrames} frames, period {opened.Stream.PeriodFrames} frames, latency {opened.Stream.LatencyHns} x 100 ns"
                                      $"offline render: {length} samples at {granted.GrantedRate} Hz ({float length / float granted.GrantedRate:F3} s) of ReadmeScore.melody"
                                      $"buffers handed to the system: {buffers}, frames in all {Array.sum frameCounts}, sizes seen: {frameCounts |> Array.distinct |> Array.sort |> Array.truncate 12 |> List.ofArray}"
                                      $"backend counts: {opened.Counts()}; ring starved blocks: {starved}"
                                      $"first fill {firstFill:F2} ms after the start (a timing, taken on whatever load this machine had); the next intervals between fills in ms: {intervals}"
                                      $"allocation on the render thread, bytes between the starts of consecutive fills (from the third): {deltas}"
                                      $"latency the system reports, in the unit it gives (the buffer in frames, the others in seconds): {opened.Device.Latency()}"
                                      $"the port's events (after one poll of the endpoint at the end; expected: none): {opened.Device.TakeEvents()}"
                                      $"the backend's account of events (expected: none): {opened.TakeEvents()}"
                                      $"player stopped: {stoppedText}; device closed: {closed}"
                                      (match difference with
                                       | None when equal -> $"TAP EQUALS THE RENDER: {heard.Length} samples ({length} frames, {channels} channels) bit for bit"
                                       | None -> $"TAP SHORT: {heard.Length} samples recorded of {expected.Length} expected, and equal as far as they go"
                                       | Some index -> $"TAP DIFFERS from the render at sample {index}") ],
                                    wentWell
                                )

/// <summary>
/// Plays the reference score through the Windows backend over the machine's real calls, with a tap at the seam, and compares what the backend copied into the system's buffers with the offline render.
/// </summary>
/// <param name="request">What is asked of the device.</param>
/// <returns>The report lines and whether the tap equals the render and the player stopped cleanly, or why not.</returns>
let play request = playOver System.real realTime request
