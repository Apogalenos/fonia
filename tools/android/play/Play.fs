namespace Fonia.AndroidPlay

open System
open System.Threading
open Fonia.Output
open Fonia.Place
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Android
open Fonia.Engine
open Fonia.Engine.Tests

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

module Play =

    let longestPeak = 0.09f

    let scratchFrames = 16384

    /// <summary>
    /// The samples of the score played, three quarters of a second at any rate.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <returns>The samples.</returns>
    let lengthSamples rate = rate * 3 / 4

    /// <summary>
    /// A source of two channels over a source of one: each mono frame is copied to both channels and scaled by a gain, the rest of the block is silence.
    /// </summary>
    /// <param name="gain">The gain, a float32.</param>
    /// <param name="inner">The source of one channel.</param>
    /// <returns>The source of two channels.</returns>
    let stereoOver gain inner =
        let scratch = Array.zeroCreate<float32> scratchFrames

        { new IFrameSource with
            /// <summary>Fills the block in chunks from the inner source, copies each frame to both channels and clears the rest.</summary>
            /// <param name="target">The span lent by the writing thread.</param>
            /// <returns>The frames of the block, all of them.</returns>
            member _.Fill target =
                let frames = target.Length / 2

                for written in 0 .. scratchFrames .. frames - 1 do
                    let wanted = min scratchFrames (frames - written)
                    let given = max 0 (min wanted (inner.Source.Fill(Span<float32>(scratch, 0, wanted))))

                    for index in 0 .. given - 1 do
                        target[2 * (written + index)] <- scratch[index] * gain
                        target[2 * (written + index) + 1] <- scratch[index] * gain

                    for index in 2 * (written + given) .. 2 * (written + wanted) - 1 do
                        target[index] <- 0.0f

                frames }

    /// <summary>
    /// A device of one channel over a device of two: what the player is started on, so the engine's mono render is copied to both channels by the source.
    /// </summary>
    /// <param name="gain">The gain.</param>
    /// <param name="inner">The device of two channels.</param>
    /// <returns>The device.</returns>
    let monoOver gain inner =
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
            member _.Start source = inner.Device.Start(stereoOver gain { Source = source })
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
    /// The index of the first byte at which two arrays differ, if they do.
    /// </summary>
    /// <param name="expected">The bytes expected.</param>
    /// <param name="actual">The bytes taken.</param>
    /// <returns>The index, or nothing when they are the same.</returns>
    let firstDifference expected actual =
        Array.zip expected actual |> Array.tryFindIndex (fun (first, second) -> first <> second)

    /// <summary>
    /// Opens a stream by the route asked for, each route over its own tap.
    /// </summary>
    /// <param name="route">The route: aaudio, track, or anything else for the selector.</param>
    /// <param name="room">The bytes each tap can keep.</param>
    /// <param name="request">What is asked of the device.</param>
    /// <returns>The route taken, the opened stream, its tap and the reader of the floats the AudioTrack took, or why not.</returns>
    let openRoute route room request =
        let aaudioTap, aaudioCalls = Tap.over room Interop.real
        let kept = Array.zeroCreate<byte> room
        let length = ref 0

        let taken () = Array.sub kept 0 length.Value

        let trackTap, trackCalls =
            Tap.over
                room
                (AudioTrackSystem.createListening (fun floats count ->
                    match length.Value + count * 4 <= kept.Length with
                    | true ->
                        Buffer.BlockCopy(floats, 0, kept, length.Value, count * 4)
                        length.Value <- length.Value + count * 4
                    | false -> ()))
        let text fault = $"%A{fault}"

        match route with
        | "aaudio" ->
            AaudioDevice.openWith aaudioCalls request
            |> Result.map (fun stream -> AaudioRoute, stream, aaudioTap, taken)
            |> Result.mapError text
        | "track" ->
            AaudioDevice.openWith trackCalls request
            |> Result.map (fun stream -> TrackRoute, stream, trackTap, taken)
            |> Result.mapError text
        | _ ->
            Selection.openWith (AaudioDevice.openWith aaudioCalls) (AaudioDevice.openWith trackCalls) request
            |> Result.map (fun chosen ->
                match chosen.Route with
                | AaudioRoute -> chosen.Route, chosen.Stream, aaudioTap, taken
                | TrackRoute -> chosen.Route, chosen.Stream, trackTap, taken)
            |> Result.mapError text

    /// <summary>
    /// Plays the reference score through the backend and compares what the system was handed with the offline render converted by the library's own format function.
    /// </summary>
    /// <param name="route">The route: aaudio, track, or anything else for the selector.</param>
    /// <returns>The report lines, or why not.</returns>
    let play route =
        let request = Request.automatic 7UL

        match openRoute route (48000 * 8 * 8) request with
        | Error text -> Error $"the stream was not opened: {text}"
        | Ok(taken, opened, tap, floatsTaken) ->
            let granted = opened.Device.Granted
            let rate = granted.GrantedRate
            let length = lengthSamples rate

            match granted.GrantedChannels, Score.render rate 4 0.01 4096 ReadmeScore.definitions ReadmeScore.melody length with
            | channels, _ when channels <> 2 -> Error $"the stream has {channels} channels; the tool plays two"
            | _, Error fault -> Error $"the offline render was refused: %A{fault}"
            | _, Ok(rendered, _) ->
                let peak = rendered |> Array.fold (fun most sample -> max most (abs sample)) 0.0f
                let gain = longestPeak * 0.99f / peak
                let stereo = rendered |> Array.collect (fun sample -> [| sample * gain; sample * gain |])
                let expected = Array.zeroCreate<byte> (int (Frames.byteCount granted length))

                match Frames.pack granted 0UL<sample> (ReadOnlySpan<float32>(stereo)) (Span<byte>(expected)) with
                | Error fault -> Error $"the render could not be converted: %A{fault}"
                | Ok() ->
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

                                match Player.start (Player.settings layout 8192 1024) (LateStage.identity ()) entered (monoOver gain { Device = opened.Device }) with
                                | Error fault -> Error $"the player was refused: %A{fault}"
                                | Ok player ->
                                    SpinWait.SpinUntil((fun () -> tap.Count() >= expected.Length + 4096 * 8), 8000) |> ignore
                                    let stopped = Player.stop player
                                    let closed = opened.Close()
                                    let heard = tap.Taken()
                                    let floats = floatsTaken ()
                                    let growth = tap.AllocatedAtWrite() |> Array.pairwise |> Array.map (fun (before, after) -> after - before) |> Array.skip 3 |> Array.countBy id |> Array.sortBy fst |> Array.truncate 8 |> Array.map (fun (bytes, writes) -> $"{bytes} x{writes}") |> String.concat ", "
                                    let starved = match stopped with Ok _ -> Player.underruns player | Error _ -> -1
                                    let reading = opened.Reading

                                    let comparison =
                                        match heard.Length >= expected.Length with
                                        | false -> $"TOO FEW BYTES: the tap kept {heard.Length}, the render needs {expected.Length}"
                                        | true ->
                                            match firstDifference expected (Array.sub heard 0 expected.Length) with
                                            | None -> $"THE BYTES HANDED TO THE SYSTEM EQUAL THE RENDER: {expected.Length} bytes ({length} frames, {granted.GrantedChannels} channels, {granted.GrantedEncoding}) bit for bit"
                                            | Some index -> $"THE BYTES HANDED TO THE SYSTEM DIFFER from the render at byte {index}"

                                    let atTrack =
                                        match taken with
                                        | AaudioRoute -> "the AudioTrack route was not used: nothing to compare below the loop"
                                        | TrackRoute ->
                                            match floats.Length >= expected.Length with
                                            | false -> $"TOO FEW BYTES AT AUDIOTRACK: the listener kept {floats.Length}, the render needs {expected.Length}"
                                            | true ->
                                                match firstDifference expected (Array.sub floats 0 expected.Length) with
                                                | None -> $"THE FLOATS HANDED TO AUDIOTRACK EQUAL THE RENDER: {expected.Length} bytes bit for bit"
                                                | Some index -> $"THE FLOATS HANDED TO AUDIOTRACK DIFFER from the render at byte {index}"

                                    Ok
                                        [ $"route: {taken}; granted: {rate} Hz, {granted.GrantedChannels} channels, {granted.GrantedEncoding}; the player's engine: 1 channel copied to both, gain {gain} (peak {peak * gain})"
                                          $"stream reading: {reading}"
                                          $"offline render: {length} samples at {rate} Hz ({float length / float rate:F3} s) of ReadmeScore.melody"
                                          $"tap: {heard.Length} bytes kept, overflowed {tap.Overflowed()}; backend counts: {opened.Counts()}; ring starved blocks: {starved}"
                                          $"allocation of the writing thread between the starts of consecutive writes (bytes x writes, from the fourth write): {growth}"
                                          $"events: {opened.TakeEvents()}"
                                          $"player stopped: %A{stopped |> Result.map ignore}; stream closed: {closed}"
                                          comparison
                                          atTrack ]
