namespace Fonia.Files

open System
open Fonia.Output
open Fonia.Place
open Fonia.Wav

/// <summary>
/// Why the channels of a layout have no places a WAV file can state.
/// </summary>
type PlacesFault =
    | LayoutIsHeadphones
    | ChannelAboveOrBelow of channel: int
    | PlaceNotStatedInLayout of channel: int

/// <summary>
/// Why frames of a layout are not written as a file.
/// </summary>
type SpeakerFileFault =
    | LayoutNotExpressed of PlacesFault
    | LayoutChannelsDiffer of layout: int * granted: int
    | SpeakerFileNotWritten of WavFileError

module SpeakerFile =

    [<Literal>]
    let private FlatTolerance = 1e-9

    [<Literal>]
    let private FrontPairLimit = 0.5

    [<Literal>]
    let private SidePairLimit = -0.17364817766693033

    /// <summary>
    /// The position of a loudspeaker in the horizontal plane, from its shares.
    /// </summary>
    /// <param name="right">The share to the right of the listener.</param>
    /// <param name="front">The share in front of the listener.</param>
    /// <returns>The position a WAV file's channel mask names for it.</returns>
    /// <remarks>
    /// The sectors are this library's own rule, not a statement of any source: a loudspeaker on the front axis is the front centre, on the rear axis the back centre; otherwise, by its angle from the front, under 60 degrees is front left or right, from 60 to 100 degrees is side left or right, and beyond 100 degrees is back left or right. They map the stored 5.1 (surrounds at 110 degrees: back), the quadraphonic (back at 135) and both 7.1 layouts (sides at 90, backs at 135) as the Windows channel masks name them. Two loudspeakers that fall in one position are refused when the file's mask is made.
    /// </remarks>
    let private horizontalPosition right front =
        match right with
        | across when abs across <= FlatTolerance && front > 0.0 -> FrontCentre
        | across when abs across <= FlatTolerance -> BackCentre
        | across when across > 0.0 && front > FrontPairLimit -> FrontRight
        | across when across > 0.0 && front >= SidePairLimit -> SideRight
        | across when across > 0.0 -> BackRight
        | _ when front > FrontPairLimit -> FrontLeft
        | _ when front >= SidePairLimit -> SideLeft
        | _ -> BackLeft

    /// <summary>
    /// The top position of a loudspeaker above the horizontal plane, from its shares.
    /// </summary>
    /// <param name="right">The share to the right of the listener.</param>
    /// <param name="front">The share in front of the listener.</param>
    /// <returns>The top position a WAV file's channel mask names for it.</returns>
    /// <remarks>
    /// The sectors are this library's own rule, not a statement of any source: Microsoft names the top bits, it gives no angles. Both shares within tolerance of zero is the top centre; right within tolerance is the top front centre when front is above zero and the top back centre otherwise; to the right or left is the top front or the top back by whether front is above zero. Front zero counts as back.
    /// </remarks>
    let private topPosition right front =
        match right with
        | across when abs across <= FlatTolerance && abs front <= FlatTolerance -> TopCentre
        | across when abs across <= FlatTolerance && front > 0.0 -> TopFrontCentre
        | across when abs across <= FlatTolerance -> TopBackCentre
        | across when across > 0.0 && front > 0.0 -> TopFrontRight
        | across when across > 0.0 -> TopBackRight
        | _ when front > 0.0 -> TopFrontLeft
        | _ -> TopBackLeft

    /// <summary>
    /// What a channel of a layout is in a WAV file's channel mask.
    /// </summary>
    /// <param name="index">The index of the channel.</param>
    /// <param name="channel">The channel.</param>
    /// <returns>The position, or why the channel has none.</returns>
    /// <remarks>
    /// A loudspeaker above the plane, with lift above FlatTolerance, takes a top position by this library's own rule, not a statement of any source: Microsoft names the top bits, it gives no angles, and front zero counts as back. A loudspeaker below the plane, with lift below minus FlatTolerance, is refused with ChannelAboveOrBelow.
    /// </remarks>
    let private positionOf index channel =
        match channel with
        | Channel.LowFrequency -> Ok SpeakerPosition.LowFrequency
        | NoStatedPlace -> Error(PlaceNotStatedInLayout index)
        | Loudspeaker(Bearing.Shares(right, front, lift)) when lift > FlatTolerance -> Ok(topPosition right front)
        | Loudspeaker(Bearing.Shares(_, _, lift)) when lift < -FlatTolerance -> Error(ChannelAboveOrBelow index)
        | Loudspeaker(Bearing.Shares(right, front, _)) -> Ok(horizontalPosition right front)

    /// <summary>
    /// The places of the channels of a layout, in the layout's order.
    /// </summary>
    /// <param name="layout">The layout.</param>
    /// <returns>The stated places, or why the layout's channels have none: headphones, a loudspeaker below the horizontal plane, or a channel with no stated place, which a mask cannot leave out.</returns>
    /// <remarks>
    /// The order is the layout's; whether the file can hold it is for the writer, which refuses an order other than the order of the mask's bits. A loudspeaker above the plane is a top position by this library's own rule, not a statement of any source: Microsoft names the top bits, it gives no angles, and front zero counts as back. A loudspeaker below the plane, with lift below minus FlatTolerance, is refused with ChannelAboveOrBelow.
    /// </remarks>
    let placesOf layout =
        match layout with
        | Headphones -> Error LayoutIsHeadphones
        | Loudspeakers(Arrangement.Channels channels) ->
            channels
            |> List.indexed
            |> List.fold
                (fun collected (index, channel) ->
                    collected |> Result.bind (fun positions -> positionOf index channel |> Result.map (fun position -> position :: positions)))
                (Ok [])
            |> Result.map (List.rev >> StatedPlaces)

    /// <summary>
    /// The bytes of a WAV file holding frames of a loudspeaker layout in the granted format.
    /// </summary>
    /// <param name="grant">The grant: rate, channels, encoding and dither; the dither of each channel is its own, as the format function makes it.</param>
    /// <param name="layout">The layout the frames are rendered for.</param>
    /// <param name="samples">The samples interleaved by frame, the layout's channels of each frame in turn, as the loudspeaker renderer gives them.</param>
    /// <returns>The bytes of the whole file, with the channel mask of the layout, or why it cannot be written.</returns>
    /// <remarks>
    /// The layout's channels are written in the extensible form even for one or two channels, because only that form names a place. A layout the format cannot express is refused with a typed fault and nothing is reordered: an order of the layout that is not the order of the mask's bits (the stored 7.1 of Core Audio, whose side pair comes before the back pair) is refused by the writer as OrderNotExpressible.
    /// </remarks>
    let ofSamples grant layout samples =
        placesOf layout
        |> Result.mapError LayoutNotExpressed
        |> Result.bind (fun places ->
            match Layout.channelCount layout with
            | count when count <> grant.GrantedChannels -> Error(LayoutChannelsDiffer(count, grant.GrantedChannels))
            | _ -> WavFile.ofSamplesPlaced grant places samples |> Result.mapError SpeakerFileNotWritten)
