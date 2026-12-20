module Fonia.Device.Windows.Tests.OfferTests

open Xunit
open Fonia.Output
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// The offer of each mix format worked by hand: its own rate only, up to its own channels, float32 only.
/// </summary>
[<Fact>]
let ``the offer is the mix format's rate and channels and float32`` () =
    let cases =
        [ stereoMix, 48000, 2
          { stereoMix with Rate = 44100; Channels = 6; ChannelMask = 0x3Fu }, 44100, 6
          { stereoMix with Rate = 96000; Channels = 1; ChannelMask = 4u }, 96000, 1
          { stereoMix with Rate = 192000; Channels = 8; ChannelMask = 0u }, 192000, 8 ]

    for mix, rate, channels in cases do
        let expected =
            { RatesOffered = OnlyRate rate
              NaturalRate = rate
              ChannelsOffered = channels
              NaturalChannels = channels
              EncodingsOffered = [ FloatingPoint32 ]
              NaturalEncoding = FloatingPoint32 }

        same expected (Offer.destination { builtIn with Mix = mix })

/// <summary>
/// The mix formats the backend can play on pass the check.
/// </summary>
[<Fact>]
let ``float32 formats with a mask of zero or of the channels' count pass`` () =
    for mix in [ stereoMix; { stereoMix with ChannelMask = 0u }; { stereoMix with Channels = 6; ChannelMask = 0x3Fu }; { stereoMix with Channels = 1; ChannelMask = 0x4u } ] do
        same (Ok()) (Offer.check { builtIn with Mix = mix })

/// <summary>
/// Every other mix format is a typed refusal that says which: no channels, no rate, samples that are not float32 in a float32 container, a mask that disagrees with the count, a period that is not positive.
/// </summary>
[<Fact>]
let ``formats the backend does not play on are refused with the reason`` () =
    let cases =
        [ { stereoMix with Channels = 0 }, NoChannels
          { stereoMix with Rate = 0 }, NoRate
          { stereoMix with Channels = 0; Rate = 0 }, NoChannels
          { stereoMix with Samples = IntegerPcm; ContainerBits = 16; ValidBits = 16 }, SamplesNotFloat32(IntegerPcm, 16, 16)
          { stereoMix with Samples = IntegerPcm; ContainerBits = 32; ValidBits = 24 }, SamplesNotFloat32(IntegerPcm, 32, 24)
          { stereoMix with Samples = IeeeFloat; ContainerBits = 64; ValidBits = 64 }, SamplesNotFloat32(IeeeFloat, 64, 64)
          { stereoMix with ValidBits = 24 }, SamplesNotFloat32(IeeeFloat, 32, 24)
          { stereoMix with Samples = OtherSamples 0x11 }, SamplesNotFloat32(OtherSamples 0x11, 32, 32)
          { stereoMix with ChannelMask = 0x7u }, MaskDisagrees(7u, 2)
          { stereoMix with Channels = 6; ChannelMask = 3u }, MaskDisagrees(3u, 6) ]

    for mix, reason in cases do
        same (Error reason) (Offer.check { builtIn with Mix = mix })

    same (Error(NoPeriod 0L)) (Offer.check { builtIn with DefaultPeriod = 0L })
    same (Error(NoPeriod -5L)) (Offer.check { builtIn with DefaultPeriod = -5L })

/// <summary>
/// The frames of a period, rounded up, worked by hand.
/// </summary>
[<Fact>]
let ``the frames of a period are rounded up`` () =
    for rate, period, frames in [ 48000, 100000L, 480; 44100, 100000L, 441; 44100, 100001L, 442; 48000, 1L, 1; 48000, 0L, 0; 96000, 30000L, 288; 192000, 100000L, 1920; 44100, 33333L, 147 ] do
        same frames (Offer.periodFrames rate period)

/// <summary>
/// A later reading means nothing when it is the same, and the event that names the difference when it is not.
/// </summary>
[<Fact>]
let ``a later reading is an event when the endpoint or its format changed`` () =
    let failure = { FailedCall = ReadEndpoint; Outcome = Returned DeviceInvalidated }
    same None (Offer.change builtIn (Ok builtIn))
    same None (Offer.change builtIn (Ok { builtIn with DefaultPeriod = 1L; MinimumPeriod = 2L }))
    same (Some(DefaultEndpointChanged "other")) (Offer.change builtIn (Ok { builtIn with EndpointId = "other" }))
    same (Some(MixFormatChanged { stereoMix with Rate = 44100 })) (Offer.change builtIn (Ok { builtIn with Mix = { stereoMix with Rate = 44100 } }))
    same (Some(MixFormatChanged { stereoMix with Channels = 6; ChannelMask = 0x3Fu })) (Offer.change builtIn (Ok { builtIn with Mix = { stereoMix with Channels = 6; ChannelMask = 0x3Fu } }))
    same (Some(EndpointUnreadable failure)) (Offer.change builtIn (Error failure))
    same (Some(DefaultEndpointChanged "other")) (Offer.change builtIn (Ok { builtIn with EndpointId = "other"; Mix = { stereoMix with Rate = 44100 } }))

/// <summary>
/// The wait for the event is twice the default period rounded up to a millisecond, and never less than the least the timing says.
/// </summary>
[<Fact>]
let ``the wait is twice the period and never less than the least`` () =
    same 20 (WindowsDevice.waitMilliseconds Timing.standard 100000L)
    same 10 (WindowsDevice.waitMilliseconds Timing.standard 30000L)
    same 10 (WindowsDevice.waitMilliseconds Timing.standard 0L)
    same 22 (WindowsDevice.waitMilliseconds Timing.standard 100001L)
    same 1 (WindowsDevice.waitMilliseconds fast 0L)
    same 6 (WindowsDevice.waitMilliseconds fast 30000L)
