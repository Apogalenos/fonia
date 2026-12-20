module Fonia.Device.Linux.Tests.OfferTests

open Xunit
open Fonia.Output
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// A sink offers its own rate and nothing else, float32 only.
/// </summary>
[<Fact>]
let ``a sink offers its own rate and nothing else, float32 only`` () =
    let offered = Offer.destination sink

    same (OnlyRate 48000) offered.RatesOffered
    same 48000 offered.NaturalRate
    same [ FloatingPoint32 ] offered.EncodingsOffered
    same FloatingPoint32 offered.NaturalEncoding

/// <summary>
/// A stereo sink offers two channels and grants two.
/// </summary>
[<Fact>]
let ``a stereo sink offers two channels and grants two`` () =
    let offered = Offer.destination sink

    same 2 offered.ChannelsOffered
    same 2 offered.NaturalChannels

/// <summary>
/// A mono sink offers one channel and grants one.
/// </summary>
[<Fact>]
let ``a mono sink offers one channel and grants one`` () =
    let offered = Offer.destination { sink with SinkChannels = 1 }

    same 1 offered.ChannelsOffered
    same 1 offered.NaturalChannels

/// <summary>
/// A sink of six channels offers six and grants two when nothing is asked.
/// </summary>
[<Fact>]
let ``a sink of six channels offers six and grants two when nothing is asked`` () =
    let offered = Offer.destination { sink with SinkChannels = 6 }

    same 6 offered.ChannelsOffered
    same 2 offered.NaturalChannels

/// <summary>
/// A sink of ninety-six thousand hertz offers that rate and that rate only.
/// </summary>
[<Fact>]
let ``a sink of ninety-six thousand hertz offers that rate and that rate only`` () =
    let offered = Offer.destination { sink with SinkRate = 96000 }
    let granted = Request.grant { automatic with AskedRate = RateOf 48000 } offered

    same (OnlyRate 96000) offered.RatesOffered
    same 96000 granted.GrantedRate
    same (Some(RateNotOffered 48000)) granted.RateDifference
