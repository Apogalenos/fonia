module Fonia.Device.CoreAudio.Tests.StatusTests

open Xunit
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

let fromHeaders =
    [
        -10879, InvalidProperty
        -10878, InvalidParameter
        -10877, InvalidElement
        -10876, NoConnection
        -10875, FailedInitialisation
        -10874, TooManyFramesToProcess
        -10868, FormatNotSupported
        -10867, Uninitialized
        -10866, InvalidScope
        -10865, PropertyNotWritable
        -10863, CannotDoInCurrentContext
        -10851, InvalidPropertyValue
        -10850, PropertyNotInUse
        -10849, AlreadyInitialised
        -10847, Unauthorized
        -66745, RenderTimeout
        0x73746F70, HardwareNotRunning
        0x77686174, HardwareUnspecified
        0x77686F3F, UnknownProperty
        0x2173697A, BadPropertySize
        0x6E6F7065, IllegalOperation
        0x216F626A, BadObject
        0x21646576, BadDevice
        0x21737472, BadStream
        0x756E6F70, UnsupportedOperation
        0x6E726479, HardwareNotReady
        0x21646174, UnsupportedDeviceFormat
        0x21686F67, DeviceNotShared
        -50, ParameterError
        -108, MemoryFull
        -4, Unimplemented
        -66687, InvalidBuffer
        -66686, BufferEmpty
        -66685, DisposalPending
        -66684, InvalidQueueProperty
        -66683, InvalidQueuePropertySize
        -66682, InvalidQueueParameter
        -66681, CannotStart
        -66680, InvalidQueueDevice
        -66679, BufferInQueue
        -66678, InvalidRunState
        -66677, InvalidQueueType
        -66676, QueuePermissions
        -66675, InvalidQueuePropertyValue
        -66674, PrimeTimedOut
        -66673, CodecNotFound
        -66672, InvalidCodecAccess
        -66671, QueueInvalidated
        -66666, BufferEnqueuedTwice
        -66665, CannotStartYet
        -66632, EnqueueDuringReset
        0x666D743F, UnsupportedDataFormat
    ]

/// <summary>
/// Every status of the headers maps to its case.
/// </summary>
[<Fact>]
let ``each status of the system's headers is its own case`` () =
    for code, expected in fromHeaders do
        same (Some expected) (Status.ofCode code)

/// <summary>
/// The number of each status is the one the headers write, and `ofCode` undoes it.
/// </summary>
[<Fact>]
let ``each status gives back the number of the headers and an unnamed status its own`` () =
    for code, status in fromHeaders do
        same code (Status.code status)
        same (Some status) (Status.ofCode (Status.code status))

    same 12345 (Status.code (Unrecognised 12345))
    same System.Int32.MinValue (Status.code (Unrecognised System.Int32.MinValue))

/// <summary>
/// Success is no failure, and a status the headers do not name keeps its number.
/// </summary>
[<Fact>]
let ``zero is no failure and an unnamed status keeps its number`` () =
    same None (Status.ofCode 0)
    same (Some(Unrecognised 12345)) (Status.ofCode 12345)
    same (Some(Unrecognised -1)) (Status.ofCode -1)
    same (Some(Unrecognised System.Int32.MinValue)) (Status.ofCode System.Int32.MinValue)

/// <summary>
/// Two statuses are never the same case.
/// </summary>
[<Fact>]
let ``no two statuses of the table are the same case`` () =
    same (List.length fromHeaders) (fromHeaders |> List.map snd |> List.distinct |> List.length)
    same (List.length fromHeaders) (fromHeaders |> List.map fst |> List.distinct |> List.length)

/// <summary>
/// Which statuses mean a lost device and which a refused format, worked by hand.
/// </summary>
[<Fact>]
let ``the statuses that mean a lost device and a refused format are the ones named`` () =
    let lost = [ BadObject; BadDevice; BadStream; HardwareNotRunning; HardwareNotReady; InvalidQueueDevice; QueueInvalidated ]
    let format = [ FormatNotSupported; UnsupportedDeviceFormat; UnsupportedDataFormat ]

    for _, status in fromHeaders do
        same (List.contains status lost) (Status.meansDeviceLost status)
        same (List.contains status format) (Status.meansFormatRefused status)
