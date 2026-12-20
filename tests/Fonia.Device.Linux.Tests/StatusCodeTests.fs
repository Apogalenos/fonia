module Fonia.Device.Linux.Tests.StatusCodeTests

open Xunit
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// Every PulseAudio status from one to twenty-six is numbered as the header names it, in both directions.
/// </summary>
[<Fact>]
let ``every PulseAudio status from one to twenty-six is numbered as the header names it`` () =
    let table =
        [ 1, Access; 2, Command; 3, Invalid; 4, Exists; 5, NoEntity; 6, ConnectionRefused; 7, Protocol
          8, Timeout; 9, AuthKey; 10, Internal; 11, ConnectionTerminated; 12, Killed; 13, InvalidServer
          14, ModuleInitFailed; 15, BadState; 16, NoData; 17, Version; 18, TooLarge; 19, NotSupported
          20, Unknown; 21, NoExtension; 22, Obsolete; 23, NotImplemented; 24, Forked; 25, Io; 26, Busy ]

    same (table |> List.map fst) (table |> List.map (snd >> PulseStatus.code))
    same (table |> List.map (snd >> Some)) (table |> List.map (fst >> PulseStatus.ofCode))

/// <summary>
/// A PulseAudio code the header does not name is kept as a value and zero stays success.
/// </summary>
[<Fact>]
let ``a PulseAudio code the header does not name is kept as a value and zero stays success`` () =
    same 27 (PulseStatus.code (Unrecognised 27))
    same -1 (PulseStatus.code (Unrecognised -1))
    same 2147483647 (PulseStatus.code (Unrecognised 2147483647))
    same (Some(Unrecognised 27)) (PulseStatus.ofCode 27)
    same (Some(Unrecognised -1)) (PulseStatus.ofCode -1)
    same (Some(Unrecognised 2147483647)) (PulseStatus.ofCode 2147483647)
    same None (PulseStatus.ofCode 0)

/// <summary>
/// Every ALSA errno in the table is the case it names, in both directions.
/// </summary>
[<Fact>]
let ``every ALSA errno in the table is the case it names`` () =
    let table =
        [ -1, NotPermitted; -2, NoSuchFile; -4, Interrupted; -5, IoError; -6, NoSuchAddress; -9, BadDescriptor
          -11, TryAgain; -12, OutOfMemory; -13, AccessDenied; -16, DeviceBusy; -19, NoSuchDevice; -22, InvalidArgument
          -32, BrokenPipe; -38, PcmNotImplemented; -77, PcmBadState; -86, PcmSuspended; -95, PcmNotSupported ]

    same (table |> List.map fst) (table |> List.map (snd >> AlsaStatus.code))
    same (table |> List.map (snd >> Some)) (table |> List.map (fst >> AlsaStatus.ofCode))

/// <summary>
/// An ALSA errno the table does not name is kept as a value.
/// </summary>
[<Fact>]
let ``an ALSA errno the table does not name is kept as a value`` () =
    same -3 (AlsaStatus.code (UnrecognisedError -3))
    same -200 (AlsaStatus.code (UnrecognisedError -200))
    same -2147483648 (AlsaStatus.code (UnrecognisedError -2147483648))
    same (Some(UnrecognisedError -3)) (AlsaStatus.ofCode -3)
    same (Some(UnrecognisedError -200)) (AlsaStatus.ofCode -200)
    same (Some(UnrecognisedError -2147483648)) (AlsaStatus.ofCode -2147483648)

/// <summary>
/// An ALSA status means the device is absent only for a missing file or device.
/// </summary>
[<Fact>]
let ``an ALSA status means the device is absent only for a missing file or device`` () =
    same true ([ NoSuchFile; NoSuchDevice ] |> List.forall AlsaStatus.meansDeviceAbsent)

    let present =
        [ NotPermitted; Interrupted; IoError; NoSuchAddress; BadDescriptor; TryAgain; OutOfMemory; AccessDenied
          DeviceBusy; InvalidArgument; BrokenPipe; PcmNotImplemented; PcmBadState; PcmSuspended; PcmNotSupported
          UnrecognisedError -3 ]

    same true (present |> List.forall (AlsaStatus.meansDeviceAbsent >> not))
