module Fonia.Output.Tests.RequestTests

open Xunit
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

let private anyFile =
    {
        RatesOffered = RatesUpTo 536870911
        NaturalRate = 48000
        ChannelsOffered = 2
        NaturalChannels = 1
        EncodingsOffered = encodings
        NaturalEncoding = FloatingPoint32
    }

let private fixedDevice =
    {
        RatesOffered = OnlyRate 44100
        NaturalRate = 44100
        ChannelsOffered = 2
        NaturalChannels = 2
        EncodingsOffered = [ FloatingPoint32; Integer16 ]
        NaturalEncoding = FloatingPoint32
    }

let private monoDevice =
    {
        RatesOffered = OnlyRate 96000
        NaturalRate = 96000
        ChannelsOffered = 1
        NaturalChannels = 1
        EncodingsOffered = [ Integer24Packed; Integer32 ]
        NaturalEncoding = Integer24Packed
    }

let private seed = 0x1234UL

let private nothingDiffers =
    {
        GrantedRate = 48000
        GrantedChannels = 1
        GrantedEncoding = FloatingPoint32
        GrantedDither = Undithered
        RateDifference = None
        ChannelDifference = None
        EncodingDifference = None
        DitherDifference = None
    }

/// <summary>
/// The request that asks for nothing but a rate, channels, an encoding and a dither as given.
/// </summary>
/// <param name="rate">The rate asked.</param>
/// <param name="channels">The channels asked.</param>
/// <param name="encoding">The encoding asked.</param>
/// <param name="dither">The dither asked.</param>
/// <returns>The request, with the seed of these tests.</returns>
let private asking rate channels encoding dither =
    {
        AskedRate = rate
        AskedChannels = channels
        AskedEncoding = encoding
        AskedDither = dither
        AskedAhead = AheadAutomatic
        SpecificationSeed = seed
    }

/// <summary>
/// The request that asks for the destination's own choices except for the one field the test varies.
/// </summary>
/// <param name="request">The request.</param>
/// <param name="destination">The destination.</param>
/// <returns>The grant.</returns>
let private grantedAt destination request = Request.grant request destination

/// <summary>
/// A request for nothing is granted the destination's natural format with no reason, and the default dither of the encoding.
/// </summary>
[<Fact>]
let ``a request for nothing is granted the natural format with no reason`` () =
    same nothingDiffers (grantedAt anyFile (Request.automatic seed))

    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2 }
        (grantedAt fixedDevice (Request.automatic seed))

    same
        { nothingDiffers with
            GrantedRate = 96000
            GrantedEncoding = Integer24Packed }
        (grantedAt monoDevice (Request.automatic seed))

/// <summary>
/// A 16-bit encoding is dithered by default, from the specification's seed, with no reason given.
/// </summary>
[<Fact>]
let ``an automatic dither is triangular for 16 bits from the specification's seed and none for the others`` () =
    let granted encoding =
        grantedAt anyFile (asking RateAutomatic ChannelsAutomatic (EncodingOf encoding) DitherAutomatic)

    same
        { nothingDiffers with
            GrantedEncoding = Integer16
            GrantedDither = TriangularFrom seed }
        (granted Integer16)

    for encoding in [ FloatingPoint32; Integer24Packed; Integer24In32; Integer32 ] do
        same { nothingDiffers with GrantedEncoding = encoding } (granted encoding)

/// <summary>
/// A rate the destination takes is granted as asked.
/// </summary>
[<Fact>]
let ``a rate offered is granted as asked`` () =
    for rate in [ 1; 8000; 192000; 536870911 ] do
        same
            { nothingDiffers with GrantedRate = rate }
            (grantedAt anyFile (asking (RateOf rate) ChannelsAutomatic EncodingAutomatic DitherAutomatic))

    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2 }
        (grantedAt fixedDevice (asking (RateOf 44100) ChannelsAutomatic EncodingAutomatic DitherAutomatic))

/// <summary>
/// A rate below one is granted as the natural rate with the reason that it is not positive.
/// </summary>
[<Fact>]
let ``a rate that is not positive is refused with its reason`` () =
    for rate in [ 0; -1; System.Int32.MinValue ] do
        same
            { nothingDiffers with RateDifference = Some(RateNotPositive rate) }
            (grantedAt anyFile (asking (RateOf rate) ChannelsAutomatic EncodingAutomatic DitherAutomatic))

/// <summary>
/// A rate the destination does not take is granted as its natural rate, with the reason that it is not offered.
/// </summary>
[<Fact>]
let ``a rate the destination does not offer is refused with its reason`` () =
    same
        { nothingDiffers with RateDifference = Some(RateNotOffered 536870912) }
        (grantedAt anyFile (asking (RateOf 536870912) ChannelsAutomatic EncodingAutomatic DitherAutomatic))

    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2
            RateDifference = Some(RateNotOffered 48000) }
        (grantedAt fixedDevice (asking (RateOf 48000) ChannelsAutomatic EncodingAutomatic DitherAutomatic))

/// <summary>
/// One channel is one channel and two is two, both with no reason.
/// </summary>
[<Fact>]
let ``one channel and two channels are granted as asked`` () =
    same
        nothingDiffers
        (grantedAt anyFile (asking RateAutomatic (ChannelsOf 1) EncodingAutomatic DitherAutomatic))

    same
        { nothingDiffers with GrantedChannels = 2 }
        (grantedAt anyFile (asking RateAutomatic (ChannelsOf 2) EncodingAutomatic DitherAutomatic))

/// <summary>
/// A count of channels below one or beyond what the destination takes is granted as the natural count with its reason.
/// </summary>
[<Fact>]
let ``a channel count that cannot be granted is refused with its reason`` () =
    for count in [ 0; -3 ] do
        same
            { nothingDiffers with ChannelDifference = Some(ChannelCountNotPositive count) }
            (grantedAt anyFile (asking RateAutomatic (ChannelsOf count) EncodingAutomatic DitherAutomatic))

    for count in [ 3; 6; 1000 ] do
        same
            { nothingDiffers with ChannelDifference = Some(ChannelCountNotOffered count) }
            (grantedAt anyFile (asking RateAutomatic (ChannelsOf count) EncodingAutomatic DitherAutomatic))

    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2
            ChannelDifference = Some(ChannelCountNotOffered 6) }
        (grantedAt fixedDevice (asking RateAutomatic (ChannelsOf 6) EncodingAutomatic DitherAutomatic))

    same
        { nothingDiffers with
            GrantedRate = 96000
            GrantedEncoding = Integer24Packed
            ChannelDifference = Some(ChannelCountNotOffered 2) }
        (grantedAt monoDevice (asking RateAutomatic (ChannelsOf 2) EncodingAutomatic DitherAutomatic))

/// <summary>
/// An encoding the destination lists is granted as asked and one it does not is granted as the natural encoding with its reason.
/// </summary>
[<Fact>]
let ``an encoding is granted when offered and refused with its reason when not`` () =
    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2
            GrantedEncoding = Integer16
            GrantedDither = TriangularFrom seed }
        (grantedAt fixedDevice (asking RateAutomatic ChannelsAutomatic (EncodingOf Integer16) DitherAutomatic))

    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2
            EncodingDifference = Some(EncodingNotOffered Integer24Packed) }
        (grantedAt fixedDevice (asking RateAutomatic ChannelsAutomatic (EncodingOf Integer24Packed) DitherAutomatic))

/// <summary>
/// A triangular dither asked for float32 is granted as none with the reason that it does not apply, whether the float32 was asked or was the natural encoding.
/// </summary>
[<Fact>]
let ``a triangular dither on float32 is answered with none and its reason`` () =
    let reason = Some(DitherNotApplicableTo FloatingPoint32)

    same
        { nothingDiffers with DitherDifference = reason }
        (grantedAt anyFile (asking RateAutomatic ChannelsAutomatic (EncodingOf FloatingPoint32) DitherTriangular))

    same
        { nothingDiffers with DitherDifference = reason }
        (grantedAt anyFile (asking RateAutomatic ChannelsAutomatic EncodingAutomatic DitherTriangular))

/// <summary>
/// The dither is decided on the encoding granted: a triangular dither asked beside an encoding that is refused is answered for the natural one.
/// </summary>
[<Fact>]
let ``the dither is judged on the encoding granted`` () =
    same
        { nothingDiffers with
            GrantedRate = 44100
            GrantedChannels = 2
            EncodingDifference = Some(EncodingNotOffered Integer24Packed)
            DitherDifference = Some(DitherNotApplicableTo FloatingPoint32) }
        (grantedAt fixedDevice (asking RateAutomatic ChannelsAutomatic (EncodingOf Integer24Packed) DitherTriangular))

/// <summary>
/// None is none with no reason, and a triangular dither on an integer encoding is granted from the seed.
/// </summary>
[<Fact>]
let ``none and triangular are granted as asked on integer encodings`` () =
    same
        { nothingDiffers with GrantedEncoding = Integer16 }
        (grantedAt anyFile (asking RateAutomatic ChannelsAutomatic (EncodingOf Integer16) DitherNone))

    for encoding in [ Integer16; Integer24Packed; Integer24In32; Integer32 ] do
        same
            { nothingDiffers with
                GrantedEncoding = encoding
                GrantedDither = TriangularFrom seed }
            (grantedAt anyFile (asking RateAutomatic ChannelsAutomatic (EncodingOf encoding) DitherTriangular))

/// <summary>
/// A request that differs in every field gets one reason for each.
/// </summary>
[<Fact>]
let ``a request that fails in every field has a reason for each`` () =
    same
        {
            GrantedRate = 96000
            GrantedChannels = 1
            GrantedEncoding = Integer24Packed
            GrantedDither = Undithered
            RateDifference = Some(RateNotOffered 44100)
            ChannelDifference = Some(ChannelCountNotOffered 2)
            EncodingDifference = Some(EncodingNotOffered Integer16)
            DitherDifference = None
        }
        (grantedAt monoDevice (asking (RateOf 44100) (ChannelsOf 2) (EncodingOf Integer16) DitherNone))

    same
        {
            GrantedRate = 96000
            GrantedChannels = 1
            GrantedEncoding = Integer24Packed
            GrantedDither = Undithered
            RateDifference = Some(RateNotPositive 0)
            ChannelDifference = Some(ChannelCountNotOffered 8)
            EncodingDifference = Some(EncodingNotOffered FloatingPoint32)
            DitherDifference = None
        }
        (grantedAt monoDevice (asking (RateOf 0) (ChannelsOf 8) (EncodingOf FloatingPoint32) DitherAutomatic))

/// <summary>
/// The seed of the grant is the specification's whatever it is, including the extremes.
/// </summary>
[<Fact>]
let ``the dither's seed is the specification's seed`` () =
    for specification in [ 0UL; 1UL; System.UInt64.MaxValue ] do
        let request =
            { asking RateAutomatic ChannelsAutomatic (EncodingOf Integer16) DitherAutomatic with SpecificationSeed = specification }

        same (TriangularFrom specification) (grantedAt anyFile request).GrantedDither

/// <summary>
/// A block of five 16-bit frames takes ten bytes in one channel and twenty in two.
/// </summary>
[<Fact>]
let ``a block of five 16-bit frames takes ten bytes in one channel and twenty in two`` () =
    same 10L (Frames.byteCount { nothingDiffers with GrantedChannels = 1; GrantedEncoding = Integer16 } 5)
    same 20L (Frames.byteCount { nothingDiffers with GrantedChannels = 2; GrantedEncoding = Integer16 } 5)

/// <summary>
/// The seconds held ahead are the destination's own when none are asked or what is asked is not a number, and otherwise those asked, from a fiftieth to half a second.
/// </summary>
[<Fact>]
let ``the seconds held ahead are those asked within a fiftieth and a half of a second`` () =
    same 0.2 (AheadRequest.seconds 0.2 AheadAutomatic)
    same 0.2 (AheadRequest.seconds 0.2 (AheadOf nan))
    same 0.06 (AheadRequest.seconds 0.2 (AheadOf 0.06))
    same 0.02 (AheadRequest.seconds 0.2 (AheadOf 0.02))
    same 0.02 (AheadRequest.seconds 0.2 (AheadOf -1.0))
    same 0.5 (AheadRequest.seconds 0.2 (AheadOf 0.5))
    same 0.5 (AheadRequest.seconds 0.2 (AheadOf infinity))
    same AheadAutomatic (Request.automatic 7UL).AskedAhead
