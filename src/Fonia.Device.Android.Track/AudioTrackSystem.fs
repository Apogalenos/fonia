namespace Fonia.Device.Android

open System
open Android.Media
open Fonia.Output

module AudioTrackSystem =

    /// <summary>
    /// The result code of the library's own family that an AudioTrack error stands for, so that the loop reads one kind of code.
    /// </summary>
    /// <param name="code">The negative code AudioTrack answered.</param>
    /// <returns>The code of the header: a dead object is a disconnect, an invalid operation an invalid state, a bad value an illegal argument, anything else internal.</returns>
    let codeOfTrackError code =
        match code with
        | -6 -> -899
        | -3 -> -895
        | -2 -> -898
        | _ -> -896

    /// <summary>
    /// Opens an AudioTrack for a request, in float, in the stream mode.
    /// </summary>
    /// <param name="ask">What is asked.</param>
    /// <returns>The track, or the failure.</returns>
    /// <remarks>
    /// One case for each exception type the binding documents for a builder that refuses what it is given; any other exception is a defect and propagates. A refusal is told under the name of the call that made it: a minimum buffer the class cannot give is MinimumBuffer, the builder's refusal is BuildTrack; a channel layout or a rate this function turns away before it asks the class anything is told under BuildTrack too, the build it did not attempt.
    /// </remarks>
    let private build ask =
        let refusedBy call status = Error { FailedCall = call; Outcome = Returned status }

        let rate =
            match ask.AskRate with
            | RateOf hertz -> hertz
            | RateAutomatic -> AudioTrack.GetNativeOutputSampleRate Android.Media.Stream.Music

        let mask =
            match ask.AskChannels with
            | ChannelsAutomatic
            | ChannelsOf 2 -> Some ChannelOut.Stereo
            | ChannelsOf 1 -> Some ChannelOut.Mono
            | ChannelsOf _ -> None

        match mask, rate > 0 with
        | None, _
        | _, false -> refusedBy BuildTrack IllegalArgument
        | Some channelMask, true ->
            match AudioTrack.GetMinBufferSize(rate, channelMask, Encoding.PcmFloat) with
            | minimum when minimum <= 0 -> refusedBy MinimumBuffer InvalidFormat
            | minimum ->
                try
                    let format = (new AudioFormat.Builder()).SetEncoding(Encoding.PcmFloat).SetSampleRate(rate).SetChannelMask(channelMask).Build()
                    let attributes = (new AudioAttributes.Builder()).SetUsage(AudioUsageKind.Media).SetContentType(AudioContentType.Music).Build()

                    let builder =
                        (new AudioTrack.Builder()).SetAudioAttributes(attributes).SetAudioFormat(format).SetBufferSizeInBytes(minimum).SetTransferMode(AudioTrackMode.Stream)

                    match ask.AskPerformance with
                    | LowLatency -> builder.SetPerformanceMode(AudioTrackPerformanceMode.LowLatency) |> ignore
                    | PowerSaving -> builder.SetPerformanceMode(AudioTrackPerformanceMode.PowerSaving) |> ignore
                    | PerformanceNone -> ()

                    Ok(builder.Build())
                with
                | :? Java.Lang.IllegalArgumentException -> refusedBy BuildTrack IllegalArgument
                | :? Java.Lang.UnsupportedOperationException -> refusedBy BuildTrack Unimplemented

    /// <summary>
    /// What an open track reports, in the library's terms.
    /// </summary>
    /// <param name="track">The track.</param>
    /// <returns>The facts: the burst is half the buffer, which is what a blocking write of one burst leaves the device.</returns>
    let private facts (track: AudioTrack) =
        {
            StreamRate = track.SampleRate
            StreamChannels = track.ChannelCount
            StreamEncoding = Some FloatingPoint32
            FramesPerBurst = max 1 (track.BufferSizeInFrames / 2)
            BufferSize = track.BufferSizeInFrames
            BufferCapacity = track.BufferCapacityInFrames
            StreamPerformance =
                match track.PerformanceMode with
                | AudioTrackPerformanceMode.LowLatency -> LowLatency
                | AudioTrackPerformanceMode.PowerSaving -> PowerSaving
                | _ -> PerformanceNone
            StreamSharing = Shared
        }

    let private nothing =
        {
            StreamRate = 0
            StreamChannels = 0
            StreamEncoding = None
            FramesPerBurst = 0
            BufferSize = 0
            BufferCapacity = 0
            StreamPerformance = PerformanceNone
            StreamSharing = Shared
        }

    /// <summary>
    /// The system's calls over one AudioTrack, made by the first call of Open and let go by Close, with a listener told what the track took.
    /// </summary>
    /// <param name="listen">Told after each write the track has answered, with the float array handed to the track and the count of floats from its start that the track took; the oracle's capture of the samples at the last point before the system.</param>
    /// <returns>The calls; each makes one stream at a time, and the handle is a plain number.</returns>
    /// <remarks>
    /// A write copies the frames of the loop's buffer, which holds float32 as the grant says, into a float array made when the track was opened, and writes it blocking: the call returns when the device has taken every frame, so the loop's timeout is not used; a stop pauses and flushes the track, which ends a write that waits. The first call of a binding allocates; the figures of every call after it are in the probe's note.
    /// </remarks>
    let createListening listen =
        let current = ref (None: AudioTrack option)
        let scratch = ref [||]

        let withTrack failing action =
            match current.Value with
            | Some track -> action track
            | None -> failing

        {
            Open =
                fun ask ->
                    match build ask with
                    | Error failure -> Error failure
                    | Ok track ->
                        current.Value <- Some track
                        scratch.Value <- Array.zeroCreate<float32> (track.BufferCapacityInFrames * track.ChannelCount)
                        Ok 1n
            Read = fun _ -> withTrack nothing facts
            Start =
                fun _ ->
                    withTrack (Error { FailedCall = PlayTrack; Outcome = Returned InvalidHandle }) (fun track ->
                        try
                            track.Play()
                            Ok()
                        with :? Java.Lang.IllegalStateException ->
                            Error { FailedCall = PlayTrack; Outcome = Returned InvalidState })
            Write =
                fun _ bytes offset frames _ ->
                    match current.Value with
                    | None -> -892
                    | Some track ->
                        let channels = track.ChannelCount
                        Buffer.BlockCopy(bytes, offset, scratch.Value, 0, frames * channels * 4)

                        match track.Write(scratch.Value, 0, frames * channels, WriteMode.Blocking) with
                        | failed when failed < 0 -> codeOfTrackError failed
                        | floats ->
                            listen scratch.Value floats
                            floats / channels
            Stop =
                fun _ ->
                    withTrack (Error { FailedCall = PauseTrack; Outcome = Returned InvalidHandle }) (fun track ->
                        track.Pause()
                        track.Flush()
                        Ok())
            UnderrunCount = fun _ -> withTrack 0 (fun track -> track.UnderrunCount)
            Resize =
                fun _ size ->
                    withTrack (-892) (fun track ->
                        match track.SetBufferSizeInFrames size with
                        | failed when failed < 0 -> codeOfTrackError failed
                        | granted -> granted)
            Close =
                fun _ ->
                    withTrack (Error { FailedCall = ReleaseTrack; Outcome = Returned InvalidHandle }) (fun track ->
                        track.Release()
                        current.Value <- None
                        Ok())
            Prioritise = Interop.prioritise
        }

    /// <summary>
    /// The system's calls over one AudioTrack, with nobody listening.
    /// </summary>
    /// <returns>The calls, as createListening makes them.</returns>
    let create () = createListening (fun _ _ -> ())
