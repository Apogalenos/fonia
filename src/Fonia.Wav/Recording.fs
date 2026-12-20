namespace Fonia.Wav

open System

/// <summary>
/// Why a set of samples is not a recording.
/// </summary>
type RecordingError =
    | NoChannels
    | SampleRateNotPositive of sampleRate: int
    | ChannelLengthDiffers of channel: int * expected: int * found: int
    | SampleNotFinite of channel: int * frame: int

/// <summary>
/// A sound as data: a sample rate and the frames of each channel as 32-bit floating-point numbers.
/// </summary>
/// <remarks>
/// Built only by Recording.create, so a recording has a positive sample rate, at least one channel, the same number of
/// frames in every channel, and only finite samples. Equality is deliberately absent: two recordings are compared
/// bit for bit with Recording.sameBits, which tells apart zeros of different signs and is not confused by the
/// arrays.
/// </remarks>
[<NoEquality; NoComparison>]
type Recording =
    private
        {
            /// The number of frames per second.
            RecordedRate: int
            /// The samples of each channel, all of one length.
            RecordedChannels: float32[][]
        }

module Recording =

    /// <summary>
    /// The first fault of a non-empty set of channels: a channel whose length differs from the first channel's, or a
    /// sample that is not finite, whichever comes first channel by channel.
    /// </summary>
    /// <param name="channels">The channels, at least one.</param>
    /// <returns>The fault, or None when the channels are sound.</returns>
    let private firstFault channels =
        let expected = Array.length (Array.head channels)

        channels
        |> Array.indexed
        |> Array.tryPick (fun (channel, samples) ->
            match Array.length samples with
            | found when found <> expected -> Some(ChannelLengthDiffers(channel, expected, found))
            | _ ->
                samples
                |> Array.tryFindIndex (fun sample -> not (Single.IsFinite sample))
                |> Option.map (fun frame -> SampleNotFinite(channel, frame)))

    /// <summary>
    /// Makes a recording from a sample rate and the samples of each channel.
    /// </summary>
    /// <param name="sampleRate">The number of frames per second, positive.</param>
    /// <param name="channels">The samples of each channel: at least one channel, all of one length, all finite.</param>
    /// <returns>The recording, or the first reason the arguments are not one.</returns>
    /// <remarks>
    /// The arrays are copied: the recording owns its samples, so the caller may change or reuse the arrays it gave and nothing the maker checked can be broken.
    /// </remarks>
    let create sampleRate channels =
        match sampleRate, channels with
        | rate, _ when rate <= 0 -> Error(SampleRateNotPositive rate)
        | _, [||] -> Error NoChannels
        | rate, _ ->
            match firstFault channels with
            | Some fault -> Error fault
            | None -> Ok { RecordedRate = rate; RecordedChannels = Array.map Array.copy channels }

    /// <summary>
    /// The number of frames per second of a recording.
    /// </summary>
    /// <param name="recording">The recording.</param>
    /// <returns>The sample rate.</returns>
    let sampleRate recording = recording.RecordedRate

    /// <summary>
    /// The samples of each channel of a recording.
    /// </summary>
    /// <param name="recording">The recording.</param>
    /// <returns>One array per channel, all of one length; the caller must not change them.</returns>
    /// <remarks>These are the recording's own arrays, handed out without a copy: writing into one breaks the invariants the maker checked (a finite sample, one length for every channel) and changes every value that shares the recording. A caller reads them and never writes them; a read-only view would need another return type, which every caller of this function would have to take.</remarks>
    let channels recording = recording.RecordedChannels

    /// <summary>
    /// The number of channels of a recording.
    /// </summary>
    /// <param name="recording">The recording.</param>
    /// <returns>The number of channels, at least one.</returns>
    let channelCount recording = Array.length recording.RecordedChannels

    /// <summary>
    /// The number of frames of a recording.
    /// </summary>
    /// <param name="recording">The recording.</param>
    /// <returns>The number of frames, the length of every channel.</returns>
    let frameCount recording = Array.length (Array.head recording.RecordedChannels)

    /// <summary>
    /// Whether two recordings have the same sample rate and the same samples bit for bit.
    /// </summary>
    /// <param name="first">The first recording.</param>
    /// <param name="second">The second recording.</param>
    /// <returns>True when the rates are equal and every sample has the same 32 bits.</returns>
    let sameBits first second =
        first.RecordedRate = second.RecordedRate
        && Array.length first.RecordedChannels = Array.length second.RecordedChannels
        && Array.forall2
            (fun left right ->
                Array.length left = Array.length right
                && Array.forall2 (fun a b -> BitConverter.SingleToInt32Bits a = BitConverter.SingleToInt32Bits b) left right)
            first.RecordedChannels
            second.RecordedChannels
