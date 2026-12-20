module Fonia.Device.Android.Tests.OfferTests

open Xunit
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// The request goes to the system as the caller wrote it, with the low-latency mode, so that the system's answer is the grant.
/// </summary>
[<Fact>]
let ``the system is asked for what the caller asked, in low latency`` () =
    let request =
        { automatic with
            AskedRate = RateOf 44100
            AskedChannels = ChannelsOf 1
            AskedEncoding = EncodingOf Integer16 }

    same { AskRate = RateOf 44100; AskChannels = ChannelsOf 1; AskEncoding = EncodingOf Integer16; AskPerformance = LowLatency } (Offer.ask request)

    same
        { AskRate = RateAutomatic; AskChannels = ChannelsAutomatic; AskEncoding = EncodingAutomatic; AskPerformance = LowLatency }
        (Offer.ask automatic)

/// <summary>
/// A request for nothing is granted what the stream reports, without a reason for any field.
/// </summary>
[<Fact>]
let ``an automatic request is granted what the stream reports`` () =
    let granted = Offer.grant automatic emulator FloatingPoint32

    same 48000 granted.GrantedRate
    same 2 granted.GrantedChannels
    same FloatingPoint32 granted.GrantedEncoding
    same (None, None, None) (granted.RateDifference, granted.ChannelDifference, granted.EncodingDifference)

/// <summary>
/// The rate the system gives is the rate granted; a rate the system did not give is refused with the rate asked named.
/// </summary>
[<Fact>]
let ``the rate granted is the rate the stream has`` () =
    let asked = { automatic with AskedRate = RateOf 44100 }
    let met = Offer.grant asked { emulator with StreamRate = 44100 } FloatingPoint32
    let missed = Offer.grant asked emulator FloatingPoint32

    same (44100, None) (met.GrantedRate, met.RateDifference)
    same (48000, Some(RateNotOffered 44100)) (missed.GrantedRate, missed.RateDifference)

/// <summary>
/// A stream has the channels it has: a request for fewer or more than it reports is answered with its own count and the reason.
/// </summary>
[<Fact>]
let ``the channels granted are the channels the stream has`` () =
    let asked count = Offer.grant { automatic with AskedChannels = ChannelsOf count } emulator FloatingPoint32

    same (2, None) ((asked 2).GrantedChannels, (asked 2).ChannelDifference)
    same (2, Some(ChannelCountNotOffered 1)) ((asked 1).GrantedChannels, (asked 1).ChannelDifference)
    same (2, Some(ChannelCountNotOffered 6)) ((asked 6).GrantedChannels, (asked 6).ChannelDifference)
    same (2, Some(ChannelCountNotPositive 0)) ((asked 0).GrantedChannels, (asked 0).ChannelDifference)

/// <summary>
/// The encoding of the stream is the one granted; a request for another is refused with the encoding asked named.
/// </summary>
[<Fact>]
let ``the encoding granted is the encoding the stream has`` () =
    let sixteen = { emulator with StreamEncoding = Some Integer16 }
    let asked = { automatic with AskedEncoding = EncodingOf Integer16 }

    same (Integer16, None) ((Offer.grant asked sixteen Integer16).GrantedEncoding, (Offer.grant asked sixteen Integer16).EncodingDifference)

    same
        (FloatingPoint32, Some(EncodingNotOffered Integer16))
        ((Offer.grant asked emulator FloatingPoint32).GrantedEncoding, (Offer.grant asked emulator FloatingPoint32).EncodingDifference)
