namespace Fonia

open System
open Fonia.Resample
open Fonia.Wav

/// <summary>
/// Why a recording cannot be replayed on a device.
/// </summary>
type ReplayFault =
    | DeviceChannelsNotPositive of channels: int
    | RateRefused of fault: PlanFault
    | ChannelsDoNotFit of recordingChannels: int * deviceChannels: int
    | ConversionRefused of fault: ConvertFault

/// <summary>
/// How the channels of a recording are placed on the channels of a device.
/// </summary>
type Placement =
    | CopiedToEveryChannel
    | FirstChannelsThenSilence
    | AveragedThenCopied

/// <summary>
/// A recording made ready for a device: converted to the device's rate and placed on its channels, as a value that is never changed.
/// </summary>
/// <remarks>
/// Made once, before the device starts, so that what the device's thread does is a copy that allocates nothing. The conversion of the resampler allocates a history per call, which ADR-0004 rule 2 forbids on a device's thread, and the whole recording is converted ahead instead: the memory is the recording's length at the device's rate, once for each channel kept.
/// </remarks>
[<NoEquality; NoComparison>]
type Replay =
    private
        {
            /// The channels of the device's frame.
            DeviceChannels: int
            /// How the converted channels are placed.
            Placed: Placement
            /// The converted channels: one for a copied or an averaged recording, the recording's own otherwise; all of one length.
            Converted: float32[][]
            /// The frames at the device's rate.
            Length: int
        }

module Replay =

    /// <summary>
    /// The rule that places a recording's channels on a device's.
    /// </summary>
    /// <param name="recordingChannels">The channels of the recording, at least one.</param>
    /// <param name="deviceChannels">The channels of the device, at least one.</param>
    /// <returns>The placement, or the counts that no rule places.</returns>
    /// <remarks>
    /// One channel is copied to every channel of the device (the backends' spread, ADR-0004 rule E); as many channels as the device has, or fewer, fill its first channels and the rest are silent (the Windows backend's channel map); several channels on a device of one are averaged (the measures' mono mix: the mean in double, narrowed once). Several channels on a device of several, more than it has, have no rule: the documents state none, so they are refused with both counts.
    /// </remarks>
    let private placementOf recordingChannels deviceChannels =
        match recordingChannels, deviceChannels with
        | 1, _ -> Ok CopiedToEveryChannel
        | count, 1 when count > 1 -> Ok AveragedThenCopied
        | count, device when count <= device -> Ok FirstChannelsThenSilence
        | count, device -> Error(ChannelsDoNotFit(count, device))

    /// <summary>
    /// The channels a placement keeps, before the conversion.
    /// </summary>
    /// <param name="placement">The placement.</param>
    /// <param name="channels">The recording's channels.</param>
    /// <returns>The channels themselves, or one channel that is their mean.</returns>
    let private kept placement channels =
        match placement with
        | CopiedToEveryChannel
        | FirstChannelsThenSilence -> channels
        | AveragedThenCopied ->
            let count = float (Array.length channels)

            [| Array.init (Array.length (Array.head channels)) (fun frame -> float32 ((channels |> Array.sumBy (fun channel -> float channel[frame])) / count)) |]

    /// <summary>
    /// The frames at the new rate that cover a span: the length times the new rate over the old, rounded up.
    /// </summary>
    /// <param name="inRate">The recording's rate.</param>
    /// <param name="outRate">The device's rate.</param>
    /// <param name="length">The frames of the recording.</param>
    /// <returns>The frames.</returns>
    let private framesCovering inRate outRate length =
        int ((int64 length * int64 outRate + int64 inRate - 1L) / int64 inRate)

    /// <summary>
    /// Converts one channel to the plan's rate, followed by the silence that lets every output of the span be complete.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="frames">The frames to keep.</param>
    /// <param name="samples">The channel.</param>
    /// <returns>The frames, or the refusal.</returns>
    /// <remarks>
    /// An output waits for the latency's worth of input after its centre, and the recording ends: the flush is that many zeros (the resampler's own statement). The outputs whose centre input index lies inside the recording are exactly the frames of the span, so nothing past the span is made; the cut to the span's frames is the proof kept in the code.
    /// </remarks>
    let private convertedChannel plan frames samples =
        let input = Array.append samples (Array.zeroCreate (Plan.latency plan))
        let start = Stream.start plan
        let output = Array.zeroCreate (Conversion.outputCount plan start input.Length)

        Conversion.step plan (Workspace.make plan) start (ReadOnlySpan input) (Span output)
        |> Result.mapError ConversionRefused
        |> Result.map (fun _ -> Array.truncate frames output)

    /// <summary>
    /// Makes the replay of a recording on a device.
    /// </summary>
    /// <param name="deviceRate">The device's granted rate in hertz.</param>
    /// <param name="deviceChannels">The device's granted channels.</param>
    /// <param name="recording">The recording.</param>
    /// <returns>The replay, or why the recording cannot be played on that device.</returns>
    /// <remarks>
    /// The rate is converted by the resampler at its standard quality; a rate that is the recording's own is the same bits. A pair of rates whose ratio has a factor above 1024 (44101 to 48000, for example) is refused with that factor, as the resampler refuses it.
    /// </remarks>
    let make deviceRate deviceChannels recording =
        match deviceChannels with
        | count when count < 1 -> Error(DeviceChannelsNotPositive count)
        | _ ->
            placementOf (Recording.channelCount recording) deviceChannels
            |> Result.bind (fun placement ->
                Plan.make Quality.standard (Recording.sampleRate recording) deviceRate
                |> Result.mapError RateRefused
                |> Result.bind (fun plan ->
                    let frames = framesCovering (Recording.sampleRate recording) deviceRate (Recording.frameCount recording)

                    kept placement (Recording.channels recording)
                    |> Array.map (convertedChannel plan frames)
                    |> Array.fold
                        (fun gathered next ->
                            gathered
                            |> Result.bind (fun channels -> next |> Result.map (fun channel -> Array.append channels [| channel |])))
                        (Ok [||])
                    |> Result.map (fun converted ->
                        { DeviceChannels = deviceChannels
                          Placed = placement
                          Converted = converted
                          Length = frames })))

    /// <summary>
    /// The frames of a replay at the device's rate.
    /// </summary>
    /// <param name="replay">The replay.</param>
    /// <returns>The frames, zero for an empty recording.</returns>
    let frames replay = replay.Length

    /// <summary>
    /// How a replay places the recording's channels.
    /// </summary>
    /// <param name="replay">The replay.</param>
    /// <returns>The placement.</returns>
    let placement replay = replay.Placed

    /// <summary>
    /// The sample of a device channel at a frame.
    /// </summary>
    /// <param name="replay">The replay.</param>
    /// <param name="channel">The device's channel, from zero.</param>
    /// <param name="frame">The frame, from zero to one less than the length.</param>
    /// <returns>The sample: the one channel of a copied or averaged recording, the channel's own, or silence past the recording's channels.</returns>
    let private sampleAt replay channel frame =
        match replay.Placed with
        | CopiedToEveryChannel
        | AveragedThenCopied -> replay.Converted[0][frame]
        | FirstChannelsThenSilence ->
            match channel < Array.length replay.Converted with
            | true -> replay.Converted[channel][frame]
            | false -> 0.0f

    /// <summary>
    /// Writes the frames of a replay from a position into a block, as a pure function of the replay and the position.
    /// </summary>
    /// <param name="replay">The replay.</param>
    /// <param name="position">The first frame to give, from zero; at or past the end nothing is given.</param>
    /// <param name="target">The block lent, of the device's channels interleaved; a block that is not a whole number of frames has its last frame left alone.</param>
    /// <returns>The whole frames written from index zero, the block's frames or what is left, whichever is fewer; the next position is the position plus this.</returns>
    /// <remarks>The state of a play is the position, a value the caller holds: two calls with the same position give the same bits, whatever was filled between them.</remarks>
    let fill replay position (target: Span<float32>) =
        let channels = replay.DeviceChannels
        let given = max 0 (min (target.Length / channels) (replay.Length - position))

        for frame in 0 .. given - 1 do
            for channel in 0 .. channels - 1 do
                target[frame * channels + channel] <- sampleAt replay channel (position + frame)

        given
