namespace Fonia.Wav

/// <summary>
/// A loudspeaker position of a WAV file's channel mask: the eighteen of wav-extensible-sources.md section 7, bits 0 to 17.
/// </summary>
type SpeakerPosition =
    | FrontLeft
    | FrontRight
    | FrontCentre
    | LowFrequency
    | BackLeft
    | BackRight
    | FrontLeftOfCentre
    | FrontRightOfCentre
    | BackCentre
    | SideLeft
    | SideRight
    | TopCentre
    | TopFrontLeft
    | TopFrontCentre
    | TopFrontRight
    | TopBackLeft
    | TopBackCentre
    | TopBackRight

/// <summary>
/// Why channels have no channel mask.
/// </summary>
type MaskFault =
    | NoPositionsStated
    | PositionRepeated of SpeakerPosition
    | OrderNotExpressible of required: SpeakerPosition list
    | BitNotRecorded of bit: int

/// <summary>
/// What each channel of a WAV file is.
/// </summary>
/// <remarks>
/// NoStatedPlaces is a channel mask of zero: the channels have no stated loudspeaker and a device renders the first to its first port, the second to its second and so on.
/// </remarks>
type ChannelPlaces =
    | NoStatedPlaces
    | StatedPlaces of SpeakerPosition list

module ChannelMask =

    let private inBitOrder =
        [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; FrontLeftOfCentre; FrontRightOfCentre; BackCentre; SideLeft; SideRight; TopCentre; TopFrontLeft; TopFrontCentre; TopFrontRight; TopBackLeft; TopBackCentre; TopBackRight ]

    /// <summary>
    /// The number of the mask bit of a position.
    /// </summary>
    /// <param name="position">The position.</param>
    /// <returns>Its bit number.</returns>
    let private bitOf position = inBitOrder |> List.findIndex ((=) position)

    /// <summary>
    /// The first position that appears twice.
    /// </summary>
    /// <param name="positions">The positions in the caller's order.</param>
    /// <returns>The position, or nothing when none is repeated.</returns>
    let private firstRepeated positions =
        positions
        |> List.indexed
        |> List.tryFind (fun (index, position) -> positions |> List.take index |> List.contains position)
        |> Option.map snd

    /// <summary>
    /// The positions in the order of the mask's bits.
    /// </summary>
    /// <param name="positions">The positions in the caller's order.</param>
    /// <returns>The same positions sorted by bit.</returns>
    let private required positions =
        positions |> List.sortBy bitOf

    /// <summary>
    /// The positions in the order of the mask's bits, when they are some and none is repeated.
    /// </summary>
    /// <param name="positions">The positions in the caller's order.</param>
    /// <returns>The sorted positions, or why there are none.</returns>
    let private inMaskOrder positions =
        match positions, firstRepeated positions with
        | [], _ -> Error NoPositionsStated
        | _, Some repeated -> Error(PositionRepeated repeated)
        | _, None -> Ok(required positions)

    /// <summary>
    /// The mask of channels in the given order.
    /// </summary>
    /// <param name="positions">What each channel is, in the order the channels are written.</param>
    /// <returns>The mask, or why the channels have none: none stated, a position twice, or an order other than the order of the mask's bits, which is refused with the order required and never reordered here.</returns>
    /// <remarks>Microsoft, WAVEFORMATEXTENSIBLE (mmreg.h and ksmedia.h pages) and the white paper on multiple channel audio data, as read in research/wav-extensible-sources.md section 7: the channels are in increasing bit order of the mask, and the SPEAKER_ values 0x1 to 0x20000 are bits 0 to 17.</remarks>
    let ofPositions positions =
        inMaskOrder positions
        |> Result.bind (fun ordered ->
            if ordered = positions then
                Ok(ordered |> List.sumBy (fun position -> 1u <<< bitOf position))
            else
                Error(OrderNotExpressible ordered))

    /// <summary>
    /// How to reorder channels into the order the mask's bits impose.
    /// </summary>
    /// <param name="positions">What each channel is, in the caller's order.</param>
    /// <returns>For each place of the file, the index in the caller's order of the channel written there, or why there is none.</returns>
    let permutationToMaskOrder positions =
        inMaskOrder positions
        |> Result.map (List.map (fun position -> positions |> List.findIndex ((=) position)))

    /// <summary>
    /// The positions a mask names, in the order of its bits.
    /// </summary>
    /// <param name="mask">The channel mask of a format chunk.</param>
    /// <returns>The positions (none for a mask of zero), or the lowest bit that is set and not recorded.</returns>
    /// <remarks>A mask of zero is allowed (white paper: no speaker location is desired on any channel) and names no position.</remarks>
    let positionsOf mask =
        let unrecorded = [ List.length inBitOrder .. 31 ] |> List.tryFind (fun bit -> mask &&& (1u <<< bit) <> 0u)

        match unrecorded with
        | Some bit -> Error(BitNotRecorded bit)
        | None -> Ok(inBitOrder |> List.filter (fun position -> mask &&& (1u <<< bitOf position) <> 0u))
