module Fonia.Device.CoreAudio.Tests.OfferTests

open Xunit
open Fonia.Output
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// What the built-in output offers, worked by hand from the probe's numbers.
/// </summary>
[<Fact>]
let ``the built-in output offers its own rate, two channels and float32`` () =
    same
        { RatesOffered = OnlyRate 44100
          NaturalRate = 44100
          ChannelsOffered = 2
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }
        (Offer.destination builtIn)

/// <summary>
/// A device of one channel naturally gives one, and of eight naturally gives two but offers eight.
/// </summary>
[<Fact>]
let ``the natural channels are two at most and the offered ones are the device's`` () =
    same 1 (Offer.destination { builtIn with OutputChannels = 1 }).NaturalChannels
    same 2 (Offer.destination { builtIn with OutputChannels = 8 }).NaturalChannels
    same 8 (Offer.destination { builtIn with OutputChannels = 8 }).ChannelsOffered

/// <summary>
/// Any rate a device reports is offered as it is, with no list: 192 000 Hz and a fractional one.
/// </summary>
[<Fact>]
let ``any nominal rate is the offered rate, rounded to a whole number of hertz`` () =
    same (OnlyRate 192000) (Offer.destination { builtIn with NominalRate = 192000.0 }).RatesOffered
    same (OnlyRate 44100) (Offer.destination { builtIn with NominalRate = 44100.4 }).RatesOffered
    same (OnlyRate 22050) (Offer.destination { builtIn with NominalRate = 22050.0 }).RatesOffered

/// <summary>
/// What a later reading means.
/// </summary>
[<Fact>]
let ``a later reading is no event when nothing changed and the right event when something did`` () =
    let failure = { FailedCall = ReadDefaultOutput; Outcome = Returned BadObject }
    same None (Offer.change builtIn (Ok builtIn))
    same (Some(DefaultOutputChanged 200u)) (Offer.change builtIn (Ok { builtIn with DeviceId = 200u }))
    same (Some DeviceNotAlive) (Offer.change builtIn (Ok { builtIn with Alive = false }))
    same (Some(RateChanged 48000.0)) (Offer.change builtIn (Ok { builtIn with NominalRate = 48000.0 }))
    same (Some(DeviceUnreadable failure)) (Offer.change builtIn (Error failure))
    same None (Offer.change builtIn (Ok { builtIn with BufferFrames = 256 }))
