namespace Fonia.Output

/// <summary>
/// What a caller asks for as the rate.
/// </summary>
type RateRequest =
    | RateAutomatic
    | RateOf of hertz: int

/// <summary>
/// What a caller asks for as the number of channels.
/// </summary>
type ChannelRequest =
    | ChannelsAutomatic
    | ChannelsOf of count: int

/// <summary>
/// What a caller asks for as the encoding.
/// </summary>
type EncodingRequest =
    | EncodingAutomatic
    | EncodingOf of encoding: SampleEncoding

/// <summary>
/// What a caller asks for as the dither: the destination's choice, none, or triangular.
/// </summary>
/// <remarks>
/// The noise key is never the caller's: it comes from the render specification's seed (ADR-0004 rule H).
/// </remarks>
type DitherRequest =
    | DitherAutomatic
    | DitherNone
    | DitherTriangular

/// <summary>
/// What a caller asks for as the sound handed to the system before it is heard: the destination's choice, or a number of seconds.
/// </summary>
/// <remarks>
/// More of it lets the program be held up for longer without a gap; less of it lets a sound be heard sooner after it is asked for.
/// </remarks>
type AheadRequest =
    | AheadAutomatic
    | AheadOf of seconds: float

module AheadRequest =

    [<Literal>]
    let least = 0.02

    [<Literal>]
    let most = 0.5

    /// <summary>
    /// The seconds a destination keeps ahead for what was asked.
    /// </summary>
    /// <param name="natural">The destination's own choice, in seconds.</param>
    /// <param name="asked">What the caller asks.</param>
    /// <returns>The destination's choice when none is asked or what is asked is not a number; otherwise the seconds asked, held between the least and the most.</returns>
    let seconds natural asked =
        match asked with
        | AheadAutomatic -> natural
        | AheadOf wanted when System.Double.IsNaN wanted -> natural
        | AheadOf wanted -> max least (min most wanted)

/// <summary>
/// A request for an output format: what a caller asks, never how a backend does it.
/// </summary>
type Request =
    {
        /// The rate in hertz, or the destination's.
        AskedRate: RateRequest
        /// The number of channels, or the destination's.
        AskedChannels: ChannelRequest
        /// The encoding, or the destination's.
        AskedEncoding: EncodingRequest
        /// The dither, or the default of the granted encoding.
        AskedDither: DitherRequest
        /// The sound handed to the system before it is heard, or the destination's own; a file has none and ignores it.
        AskedAhead: AheadRequest
        /// The seed of the render specification, from which every channel's dither key is made.
        SpecificationSeed: uint64
    }

/// <summary>
/// The rates a destination takes.
/// </summary>
type RateOffer =
    | RatesUpTo of maximum: int
    | OnlyRate of hertz: int

/// <summary>
/// A description of a destination: what it offers, and what it gives when nothing is asked.
/// </summary>
/// <remarks>
/// The natural values are offered ones; the grant does not check it. A file's description is made by its container's
/// module; a device's, later, from what the device reports.
/// </remarks>
type Destination =
    {
        /// The rates the destination takes.
        RatesOffered: RateOffer
        /// The rate granted when none is asked for.
        NaturalRate: int
        /// The most channels the destination takes.
        ChannelsOffered: int
        /// The number of channels granted when none is asked for.
        NaturalChannels: int
        /// The encodings the destination takes.
        EncodingsOffered: SampleEncoding list
        /// The encoding granted when none is asked for.
        NaturalEncoding: SampleEncoding
    }

/// <summary>
/// Why the rate granted differs from the rate asked.
/// </summary>
type RateReason =
    | RateNotPositive of asked: int
    | RateNotOffered of asked: int

/// <summary>
/// Why the channels granted differ from the channels asked.
/// </summary>
type ChannelReason =
    | ChannelCountNotPositive of asked: int
    | ChannelCountNotOffered of asked: int

/// <summary>
/// Why the encoding granted differs from the encoding asked.
/// </summary>
type EncodingReason = EncodingNotOffered of asked: SampleEncoding

/// <summary>
/// Why the dither granted differs from the dither asked.
/// </summary>
type DitherReason = DitherNotApplicableTo of encoding: SampleEncoding

/// <summary>
/// The dither of a grant: none, or triangular from the seed of the specification.
/// </summary>
type Dithering =
    | Undithered
    | TriangularFrom of seed: uint64

/// <summary>
/// The format granted for a request, and the reason for each field that differs from what was asked.
/// </summary>
type Grant =
    {
        /// The rate in hertz.
        GrantedRate: int
        /// The number of channels, at least one.
        GrantedChannels: int
        /// The encoding.
        GrantedEncoding: SampleEncoding
        /// The dither.
        GrantedDither: Dithering
        /// Why the rate differs from the request, if it does.
        RateDifference: RateReason option
        /// Why the channels differ from the request, if they do.
        ChannelDifference: ChannelReason option
        /// Why the encoding differs from the request, if it does.
        EncodingDifference: EncodingReason option
        /// Why the dither differs from the request, if it does.
        DitherDifference: DitherReason option
    }

module Request =

    /// <summary>
    /// The request that asks for nothing but the destination's own choices.
    /// </summary>
    /// <param name="seed">The seed of the render specification.</param>
    /// <returns>The request.</returns>
    let automatic seed =
        {
            AskedRate = RateAutomatic
            AskedChannels = ChannelsAutomatic
            AskedEncoding = EncodingAutomatic
            AskedDither = DitherAutomatic
            AskedAhead = AheadAutomatic
            SpecificationSeed = seed
        }

    /// <summary>
    /// The rate granted for a rate request.
    /// </summary>
    /// <param name="asked">The rate asked.</param>
    /// <param name="destination">What the destination offers.</param>
    /// <returns>The granted rate and, when it differs from a specific ask, why.</returns>
    let private grantRate asked destination =
        match asked with
        | RateAutomatic -> destination.NaturalRate, None
        | RateOf hertz when hertz < 1 -> destination.NaturalRate, Some(RateNotPositive hertz)
        | RateOf hertz ->
            match destination.RatesOffered with
            | RatesUpTo maximum when hertz <= maximum -> hertz, None
            | OnlyRate offered when hertz = offered -> hertz, None
            | RatesUpTo _ | OnlyRate _ -> destination.NaturalRate, Some(RateNotOffered hertz)

    /// <summary>
    /// The channel count granted for a channel request.
    /// </summary>
    /// <param name="asked">The channels asked.</param>
    /// <param name="destination">What the destination offers.</param>
    /// <returns>The granted count and, when it differs from a specific ask, why.</returns>
    let private grantChannels asked destination =
        match asked with
        | ChannelsAutomatic -> destination.NaturalChannels, None
        | ChannelsOf count when count < 1 -> destination.NaturalChannels, Some(ChannelCountNotPositive count)
        | ChannelsOf count when count > destination.ChannelsOffered ->
            destination.NaturalChannels, Some(ChannelCountNotOffered count)
        | ChannelsOf count -> count, None

    /// <summary>
    /// The encoding granted for an encoding request.
    /// </summary>
    /// <param name="asked">The encoding asked.</param>
    /// <param name="destination">What the destination offers.</param>
    /// <returns>The granted encoding and, when it differs from a specific ask, why.</returns>
    let private grantEncoding asked destination =
        match asked with
        | EncodingAutomatic -> destination.NaturalEncoding, None
        | EncodingOf encoding when List.contains encoding destination.EncodingsOffered -> encoding, None
        | EncodingOf encoding -> destination.NaturalEncoding, Some(EncodingNotOffered encoding)

    /// <summary>
    /// The dither granted for a dither request on the encoding granted.
    /// </summary>
    /// <param name="asked">The dither asked.</param>
    /// <param name="encoding">The encoding granted.</param>
    /// <param name="seed">The seed of the render specification.</param>
    /// <returns>The granted dither and, when it differs from a specific ask, why.</returns>
    let private grantDither asked encoding seed =
        match asked, encoding with
        | DitherAutomatic, Integer16 -> TriangularFrom seed, None
        | DitherAutomatic, (FloatingPoint32 | Integer24Packed | Integer24In32 | Integer32) -> Undithered, None
        | DitherNone, (FloatingPoint32 | Integer16 | Integer24Packed | Integer24In32 | Integer32) -> Undithered, None
        | DitherTriangular, FloatingPoint32 -> Undithered, Some(DitherNotApplicableTo FloatingPoint32)
        | DitherTriangular, (Integer16 | Integer24Packed | Integer24In32 | Integer32) -> TriangularFrom seed, None

    /// <summary>
    /// The format granted for a request at a destination.
    /// </summary>
    /// <param name="request">What the caller asks.</param>
    /// <param name="destination">What the destination offers.</param>
    /// <returns>The grant: the format used, and for each field that differs from a specific ask, why.</returns>
    /// <remarks>
    /// Specification: docs/spec/output-format.md, rules R1 to R5.
    /// </remarks>
    let grant request destination =
        let rate, rateDifference = grantRate request.AskedRate destination
        let channels, channelDifference = grantChannels request.AskedChannels destination
        let encoding, encodingDifference = grantEncoding request.AskedEncoding destination
        let dither, ditherDifference = grantDither request.AskedDither encoding request.SpecificationSeed

        {
            GrantedRate = rate
            GrantedChannels = channels
            GrantedEncoding = encoding
            GrantedDither = dither
            RateDifference = rateDifference
            ChannelDifference = channelDifference
            EncodingDifference = encodingDifference
            DitherDifference = ditherDifference
        }
