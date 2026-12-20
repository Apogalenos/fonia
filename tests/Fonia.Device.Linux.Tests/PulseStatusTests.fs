module Fonia.Device.Linux.Tests.PulseStatusTests

open Xunit
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// Every code of pa_error_code_t from one to twenty-six is the case the header names.
/// </summary>
[<Fact>]
let ``every code of pa_error_code_t from one to twenty-six is the case the header names`` () =
    let expected =
        [ Access; Command; Invalid; Exists; NoEntity; ConnectionRefused; Protocol; Timeout; AuthKey; Internal
          ConnectionTerminated; Killed; InvalidServer; ModuleInitFailed; BadState; NoData; Version; TooLarge
          NotSupported; Unknown; NoExtension; Obsolete; NotImplemented; Forked; Io; Busy ]

    same (expected |> List.map Some) ([ 1..26 ] |> List.map PulseStatus.ofCode)

/// <summary>
/// Zero is success and a code the header does not name is kept as a value.
/// </summary>
[<Fact>]
let ``zero is success and a code the header does not name is kept as a value`` () =
    same None (PulseStatus.ofCode 0)
    same (Some(Unrecognised 27)) (PulseStatus.ofCode 27)
    same (Some(Unrecognised -1)) (PulseStatus.ofCode -1)
    same (Some(Unrecognised 2147483647)) (PulseStatus.ofCode 2147483647)

/// <summary>
/// The statuses that mean the server is absent are exactly the five of the connection and the protocol.
/// </summary>
[<Fact>]
let ``the statuses that mean the server is absent are exactly the five of the connection and the protocol`` () =
    let absent =
        [ ConnectionRefused; ConnectionTerminated; Killed; InvalidServer; Protocol; Io ]

    let others =
        [ Access; Command; Invalid; Exists; NoEntity; Timeout; AuthKey; Internal; ModuleInitFailed; BadState; NoData
          Version; TooLarge; NotSupported; Unknown; NoExtension; Obsolete; NotImplemented; Forked; Busy; Unrecognised 99 ]

    same true (absent |> List.forall PulseStatus.meansServerAbsent)
    same true (others |> List.forall (PulseStatus.meansServerAbsent >> not))

/// <summary>
/// The statuses that mean a format is refused are invalid, not supported and not implemented.
/// </summary>
[<Fact>]
let ``the statuses that mean a format is refused are invalid, not supported and not implemented`` () =
    same true ([ Invalid; NotSupported; NotImplemented ] |> List.forall PulseStatus.meansFormatRefused)
    same true ([ Access; NoEntity; ConnectionRefused; Timeout; BadState; Unrecognised 5 ] |> List.forall (PulseStatus.meansFormatRefused >> not))

/// <summary>
/// An event ends the device exactly when the connection or the stream failed, ended or was killed.
/// </summary>
[<Fact>]
let ``an event ends the device exactly when the connection or the stream failed, ended or was killed`` () =
    let failure = { FailedCall = Connect; Outcome = NoAnswer }

    let ending =
        [ ContextFailed ConnectionRefused; ContextTerminated; StreamFailed Io; StreamTerminated; StreamKilled ]

    let staying =
        [ StreamMoved "other"; StreamSuspended; StreamResumed; StreamUnderflow; StartRefused failure; StopRefused failure ]

    same true (ending |> List.forall DeviceEvent.endsDevice)
    same true (staying |> List.forall (DeviceEvent.endsDevice >> not))
