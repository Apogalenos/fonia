module Fonia.IosPlay.Program

open System
open System.Threading
open Foundation
open UIKit
open Fonia.Output
open Fonia.Place
open Fonia.Device
open Fonia.Device.Ios
open Fonia.Device.Ios.System
open Fonia.Engine
open Fonia.Engine.Tests

let longestPeak = 0.09f

let scratchFrames = 16384

/// <summary>
/// Prints a line and flushes, so that a run that ends abruptly has still said what it did.
/// </summary>
/// <param name="line">The line.</param>
let say line =
    Console.WriteLine(string line)
    Console.Out.Flush()

/// <summary>
/// The samples of the score played, three quarters of a second at any rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <returns>The samples.</returns>
let lengthSamples rate = rate * 3 / 4

/// <summary>
/// What the callback left for the system, taken in the managed side after the ring: every sample of every block in order, the size of each block, and the thread's allocated bytes at the start of each call.
/// </summary>
type Capture =
    {
        /// The interleaved samples left for the system, in order.
        Samples: float32[]
        /// The frames asked in each call.
        Blocks: int[]
        /// The allocated bytes of the calling thread at the start of each call.
        Allocated: int64[]
        /// The calls and the samples so far, written by the callback's thread only.
        Counts: int[]
    }

/// <summary>
/// An empty capture with room for a number of frames and of calls.
/// </summary>
/// <param name="frames">The frames of room.</param>
/// <param name="calls">The calls of room.</param>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The capture.</returns>
let captureOf frames calls channels =
    {
        Samples = Array.zeroCreate (frames * channels)
        Blocks = Array.zeroCreate calls
        Allocated = Array.zeroCreate calls
        Counts = [| 0; 0 |]
    }

/// <summary>
/// A source of one channel, which the source of two channels is made over.
/// </summary>
type Mono =
    {
        /// The source of one channel.
        Source: IFrameSource
    }

/// <summary>
/// A device of two channels, which the device of one channel is made over.
/// </summary>
type Stereo =
    {
        /// The device of two channels.
        Device: IDevice
    }

/// <summary>
/// A source of two channels over a source of one: each mono frame is copied to both channels and scaled by a gain, the rest of the block is silence, and what is left in the block is recorded: the tap, the last managed point before the system.
/// </summary>
/// <param name="gain">The gain, a float32.</param>
/// <param name="capture">Where the block is recorded.</param>
/// <param name="inner">The source of one channel.</param>
/// <returns>The source of two channels.</returns>
let stereoOver gain capture inner =
    let scratch = Array.zeroCreate<float32> scratchFrames

    { new IFrameSource with
        /// <summary>Fills the block in chunks from the inner source, copies each frame to both channels, clears the rest and records the block.</summary>
        /// <param name="target">The span lent by the system.</param>
        /// <returns>The frames of the block, all of them.</returns>
        member _.Fill target =
            let allocated = GC.GetAllocatedBytesForCurrentThread()
            let frames = target.Length / 2
            let call = capture.Counts[0]
            let position = capture.Counts[1]

            for written in 0..scratchFrames .. frames - 1 do
                let wanted = min scratchFrames (frames - written)
                let given = max 0 (min wanted (inner.Source.Fill(Span<float32>(scratch, 0, wanted))))

                for index in 0 .. given - 1 do
                    target[2 * (written + index)] <- scratch[index] * gain
                    target[2 * (written + index) + 1] <- scratch[index] * gain

                for index in 2 * (written + given) .. 2 * (written + wanted) - 1 do
                    target[index] <- 0.0f

            match call < capture.Blocks.Length && (position + frames) * 2 <= capture.Samples.Length with
            | true ->
                target.CopyTo(Span<float32>(capture.Samples, position * 2, frames * 2))
                capture.Blocks[call] <- frames
                capture.Allocated[call] <- allocated
                capture.Counts[0] <- call + 1
                capture.Counts[1] <- position + frames
            | false -> ()

            frames }

/// <summary>
/// A device of one channel over a device of two: what the player is started on, so the engine's mono render is copied to both channels by the source.
/// </summary>
/// <param name="gain">The gain.</param>
/// <param name="capture">Where the blocks are recorded.</param>
/// <param name="inner">The device of two channels.</param>
/// <returns>The device.</returns>
let monoOver gain capture inner =
    { new IDevice with
        /// <summary>The inner device's offer.</summary>
        member _.Offered = inner.Device.Offered
        /// <summary>The inner device's grant, with one channel.</summary>
        member _.Granted = { inner.Device.Granted with GrantedChannels = 1 }
        /// <summary>The inner device's state.</summary>
        /// <returns>The state.</returns>
        member _.State() = inner.Device.State()
        /// <summary>Starts the inner device with the source copied to both channels.</summary>
        /// <param name="source">The player's source.</param>
        /// <returns>The inner device's answer.</returns>
        member _.Start source = inner.Device.Start(stereoOver gain capture { Source = source })
        /// <summary>Stops the inner device.</summary>
        /// <returns>The inner device's answer.</returns>
        member _.Stop() = inner.Device.Stop()
        /// <summary>The inner device's events.</summary>
        /// <returns>The events.</returns>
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
/// The index of the first sample at which two arrays differ in bits, if they do.
/// </summary>
/// <param name="expected">The samples expected.</param>
/// <param name="actual">The samples heard.</param>
/// <returns>The index, or nothing when they are the same bit for bit.</returns>
let firstDifference expected actual =
    Array.zip expected actual
    |> Array.tryFindIndex (fun (first, second) -> BitConverter.SingleToUInt32Bits first <> BitConverter.SingleToUInt32Bits second)

/// <summary>
/// Plays the reference score through the iOS backend and compares what the callback left for the system with the offline render.
/// </summary>
/// <param name="request">What is asked of the device.</param>
/// <returns>The report lines, or why not.</returns>
let play request =
    match IosSystem.openDefault Ambient request with
    | Error fault -> Error $"the device was not opened: %A{fault}"
    | Ok opened ->
        let granted = opened.Device.Granted
        let rate = granted.GrantedRate
        let length = lengthSamples rate

        match Score.render rate 4 0.01 4096 ReadmeScore.definitions ReadmeScore.melody length with
        | Error fault -> Error $"the offline render was refused: %A{fault}"
        | Ok(rendered, _) ->
            let peak = rendered |> Array.fold (fun most sample -> max most (abs sample)) 0.0f
            let gain = longestPeak * 0.99f / peak
            let expected = rendered |> Array.collect (fun sample -> [| sample * gain; sample * gain |])
            let capture = captureOf (length + 4 * 16384) 100000 2

            match Score.definitions rate ReadmeScore.definitions |> Result.mapError (fun faults -> $"%A{faults}") with
            | Error text -> Error text
            | Ok defined ->
                match Engine.create rate 4 0.01 defined with
                | Error fault -> Error $"the engine was refused: %A{fault}"
                | Ok engine ->
                    match Score.scheduleChecked engine ReadmeScore.melody with
                    | Error fault -> Error $"the score was refused: %A{fault}"
                    | Ok scheduled ->
                        let entered = Engine.enter scheduled engine
                        let layout = Result.defaultWith (fun fault -> failwith $"%A{fault}") StandardLayout.mono

                        match Player.start (Player.settings layout 8192 1024) (LateStage.identity ()) entered (monoOver gain capture { Device = opened.Device }) with
                        | Error fault -> Error $"the player was refused: %A{fault}"
                        | Ok player ->
                            SpinWait.SpinUntil((fun () -> Volatile.Read(&capture.Counts[1]) >= length + 2048), 4000) |> ignore
                            let stopped = Player.stop player
                            let closed = opened.Close()
                            let heard = Array.sub capture.Samples 0 (length * 2)
                            let calls = capture.Counts[0]
                            let blocks = capture.Blocks[0 .. calls - 1]
                            let deltas = [ for call in 2 .. calls - 1 -> capture.Allocated[call] - capture.Allocated[call - 1] ] |> List.distinct |> List.sort

                            let starved =
                                match stopped with
                                | Ok _ -> Player.underruns player
                                | Error _ -> -1

                            let stoppedText =
                                match stopped with
                                | Ok _ -> "ok"
                                | Error fault -> $"%A{fault}"

                            Ok
                                [ $"session claims {opened.Session.ClaimedRate} Hz, buffer {opened.Session.BufferSeconds} s, route {opened.Session.Route}; the unit's hardware side {opened.Hardware.Hertz} Hz, {opened.Hardware.ChannelCount} channels"
                                  $"granted: {rate} Hz, {granted.GrantedChannels} channels, {granted.GrantedEncoding}; the player's engine: 1 channel copied to both, gain {gain} (peak {peak * gain})"
                                  $"offline render: {length} samples at {rate} Hz ({float length / float rate:F3} s) of ReadmeScore.melody"
                                  $"callbacks: {calls}, frames asked in total {Array.sum blocks}, sizes seen: {blocks |> Array.distinct |> Array.sort |> Array.truncate 12 |> List.ofArray}"
                                  $"backend counts: {opened.Counts()}; ring starved blocks: {starved}"
                                  $"allocation on the system's thread, bytes between the starts of consecutive calls (from the third call): {deltas}; before the second call: {capture.Allocated[1] - capture.Allocated[0]}"
                                  $"events: {opened.TakeEvents()}"
                                  $"port events: {opened.Device.TakeEvents()}; latency: {opened.Device.Latency()}"
                                  $"player stopped: {stoppedText}; device closed: {closed}"
                                  (match firstDifference expected heard with
                                   | None -> $"CAPTURED SAMPLES EQUAL THE RENDER: {heard.Length} samples ({length} frames, two channels) bit for bit"
                                   | Some index -> $"CAPTURED SAMPLES DIFFER from the render at sample {index}") ]

/// <summary>
/// Runs what the launch asks for: the play when the argument `play=1` is given, and nothing otherwise.
/// </summary>
/// <param name="arguments">The launch arguments.</param>
let private execute arguments =
    say "PLAY-START"

    match Array.contains "play=1" arguments with
    | false -> say "Nothing is played. Launch with the argument play=1 to play the reference score for 0.75 s at a peak of 0.0891 of full scale."
    | true ->
        match play (Request.automatic 7UL) with
        | Ok lines -> lines |> List.iter say
        | Error text -> say text

    say "PLAY-DONE"

/// <summary>
/// The application delegate iOS requires: it runs the play on a thread of its own and ends the process.
/// </summary>
[<Register("AppDelegate")>]
type AppDelegate() =
    inherit UIApplicationDelegate()

    /// <summary>
    /// Runs the play on a thread of its own, so that the launch returns.
    /// </summary>
    /// <returns>True.</returns>
    override _.FinishedLaunching(_, _) =
        let arguments = NSProcessInfo.ProcessInfo.Arguments

        Thread(fun () ->
            execute arguments
            exit 0)
            .Start()

        true

/// <summary>
/// The program's entry: hands the process to the application loop.
/// </summary>
/// <param name="arguments">The command line.</param>
/// <returns>The loop's result.</returns>
[<EntryPoint>]
let main arguments =
    UIApplication.Main(arguments, null, typeof<AppDelegate>)
    0
