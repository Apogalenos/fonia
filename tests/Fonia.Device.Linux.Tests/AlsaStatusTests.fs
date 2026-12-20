module Fonia.Device.Linux.Tests.AlsaStatusTests

open Xunit
open Fonia.Output
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// The errno values ALSA returns are the cases they name.
/// </summary>
[<Fact>]
let ``the errno values ALSA returns are the cases they name`` () =
    let table =
        [ -1, NotPermitted; -2, NoSuchFile; -4, Interrupted; -5, IoError; -6, NoSuchAddress; -9, BadDescriptor
          -11, TryAgain; -12, OutOfMemory; -13, AccessDenied; -16, DeviceBusy; -19, NoSuchDevice; -22, InvalidArgument
          -32, BrokenPipe; -38, PcmNotImplemented; -77, PcmBadState; -86, PcmSuspended; -95, PcmNotSupported ]

    same (table |> List.map (snd >> Some)) (table |> List.map (fst >> AlsaStatus.ofCode))

/// <summary>
/// A count or zero is not an error and an errno the table does not name is kept as a value.
/// </summary>
[<Fact>]
let ``a count or zero is not an error and an errno the table does not name is kept as a value`` () =
    same None (AlsaStatus.ofCode 0)
    same None (AlsaStatus.ofCode 480)
    same (Some(UnrecognisedError -999)) (AlsaStatus.ofCode -999)
    same (Some(UnrecognisedError -2147483648)) (AlsaStatus.ofCode -2147483648)

/// <summary>
/// An interrupted or not ready write is written again, an underrun or a suspension is recovered, the rest is given up.
/// </summary>
[<Fact>]
let ``an interrupted or not ready write is written again, an underrun or a suspension is recovered, the rest is given up`` () =
    same WriteAgain (AlsaStatus.response Interrupted)
    same WriteAgain (AlsaStatus.response TryAgain)
    same RecoverThenWrite (AlsaStatus.response BrokenPipe)
    same RecoverThenWrite (AlsaStatus.response PcmSuspended)

    let others =
        [ NotPermitted; NoSuchFile; IoError; NoSuchAddress; BadDescriptor; OutOfMemory; AccessDenied; DeviceBusy; NoSuchDevice
          InvalidArgument; PcmNotImplemented; PcmBadState; PcmNotSupported; UnrecognisedError 1 ]

    same true (others |> List.forall (fun status -> AlsaStatus.response status = GiveUp))

/// <summary>
/// A device offers rates up to its highest, float32 only, and its natural rate is 48000 held in its range.
/// </summary>
[<Fact>]
let ``a device offers rates up to its highest, float32 only, and its natural rate is 48000 held in its range`` () =
    let offered = Offer.alsa 48000 { LowestRate = 8000; HighestRate = 192000; MostChannels = 2 }

    same (RatesUpTo 192000) offered.RatesOffered
    same 48000 offered.NaturalRate
    same [ FloatingPoint32 ] offered.EncodingsOffered
    same 96000 (Offer.alsa 48000 { LowestRate = 96000; HighestRate = 192000; MostChannels = 2 }).NaturalRate
    same 44100 (Offer.alsa 48000 { LowestRate = 8000; HighestRate = 44100; MostChannels = 2 }).NaturalRate

/// <summary>
/// The channels offered are held between one and thirty-two and two are natural from two up.
/// </summary>
[<Fact>]
let ``the channels offered are held between one and thirty-two and two are natural from two up`` () =
    let channelsOf most = (Offer.alsa 48000 { LowestRate = 8000; HighestRate = 48000; MostChannels = most }).ChannelsOffered
    let naturalOf most = (Offer.alsa 48000 { LowestRate = 8000; HighestRate = 48000; MostChannels = most }).NaturalChannels

    same [ 1; 1; 2; 6; 32; 32 ] ([ 0; 1; 2; 6; 32; 1073741823 ] |> List.map channelsOf)
    same [ 1; 1; 2; 2; 2; 2 ] ([ 0; 1; 2; 6; 32; 1073741823 ] |> List.map naturalOf)

/// <summary>
/// The period and buffer asked of ALSA are the target in frames and a quarter of it.
/// </summary>
[<Fact>]
let ``the period and buffer asked of ALSA are the target in frames and a quarter of it`` () =
    same (None, None) (Buffering.frames 48000 ServerDefault)
    same (Some 480, Some 1920) (Buffering.frames 48000 (TargetMilliseconds 40))
    same (Some 1, Some 1) (Buffering.frames 1000 (TargetMilliseconds 1))
    same (Some 11, Some 45) (Buffering.frames 44100 (TargetMilliseconds 1))
    same (None, None) (Buffering.frames 48000 (TargetMilliseconds 0))
