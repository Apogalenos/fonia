namespace Fonia.Device.Windows

/// <summary>
/// What a call of WASAPI, of the multimedia device API or of COM answered when it did not simply succeed, as a case of its own.
/// </summary>
/// <remarks>
/// The names and values are those of the Windows SDK's audioclient.h, mmdeviceapi.h, winerror.h and objbase.h as recalled; none has been confirmed on a Windows machine. The code of a call is a signed 32-bit number of an open set, so the last case holds a number this list does not name, as a value, never as a wildcard.
/// </remarks>
type Hresult =
    | SFalse
    | BufferEmptySuccess
    | ThreadAlreadyRegisteredSuccess
    | PositionStalledSuccess
    | NotInitialised
    | AlreadyInitialised
    | WrongEndpointType
    | DeviceInvalidated
    | NotStopped
    | BufferTooLarge
    | OutOfOrder
    | UnsupportedFormat
    | InvalidSize
    | DeviceInUse
    | BufferOperationPending
    | ThreadNotRegistered
    | ExclusiveModeNotAllowed
    | EndpointCreateFailed
    | ServiceNotRunning
    | EventHandleNotExpected
    | ExclusiveModeOnly
    | BufferDurationPeriodNotEqual
    | EventHandleNotSet
    | IncorrectBufferSize
    | BufferSizeError
    | CpuUsageExceeded
    | BufferError
    | BufferSizeNotAligned
    | InvalidDevicePeriod
    | InvalidStreamFlag
    | EndpointOffloadNotCapable
    | OutOfOffloadResources
    | OffloadModeOnly
    | NonOffloadModeOnly
    | ResourcesInvalidated
    | RawModeUnsupported
    | EnginePeriodicityLocked
    | EngineFormatLocked
    | HeadTrackingEnabled
    | HeadTrackingUnsupported
    | NotImplemented
    | NoInterface
    | NullPointer
    | Failed
    | Unexpected
    | AccessDenied
    | OutOfMemory
    | InvalidArgument
    | ElementNotFound
    | ClassNotRegistered
    | NotInitialisedCom
    | ChangedMode
    | RpcDisconnected
    | NoAggregation
    | Unrecognised of code: int

module Hresult =

    /// <summary>
    /// The code the system gives for a case.
    /// </summary>
    /// <param name="named">The case.</param>
    /// <returns>The signed 32-bit code.</returns>
    let code named =
        match named with
        | SFalse -> 1
        | BufferEmptySuccess -> 0x08890001
        | ThreadAlreadyRegisteredSuccess -> 0x08890002
        | PositionStalledSuccess -> 0x08890003
        | NotInitialised -> 0x88890001
        | AlreadyInitialised -> 0x88890002
        | WrongEndpointType -> 0x88890003
        | DeviceInvalidated -> 0x88890004
        | NotStopped -> 0x88890005
        | BufferTooLarge -> 0x88890006
        | OutOfOrder -> 0x88890007
        | UnsupportedFormat -> 0x88890008
        | InvalidSize -> 0x88890009
        | DeviceInUse -> 0x8889000A
        | BufferOperationPending -> 0x8889000B
        | ThreadNotRegistered -> 0x8889000C
        | ExclusiveModeNotAllowed -> 0x8889000E
        | EndpointCreateFailed -> 0x8889000F
        | ServiceNotRunning -> 0x88890010
        | EventHandleNotExpected -> 0x88890011
        | ExclusiveModeOnly -> 0x88890012
        | BufferDurationPeriodNotEqual -> 0x88890013
        | EventHandleNotSet -> 0x88890014
        | IncorrectBufferSize -> 0x88890015
        | BufferSizeError -> 0x88890016
        | CpuUsageExceeded -> 0x88890017
        | BufferError -> 0x88890018
        | BufferSizeNotAligned -> 0x88890019
        | InvalidDevicePeriod -> 0x88890020
        | InvalidStreamFlag -> 0x88890021
        | EndpointOffloadNotCapable -> 0x88890022
        | OutOfOffloadResources -> 0x88890023
        | OffloadModeOnly -> 0x88890024
        | NonOffloadModeOnly -> 0x88890025
        | ResourcesInvalidated -> 0x88890026
        | RawModeUnsupported -> 0x88890027
        | EnginePeriodicityLocked -> 0x88890028
        | EngineFormatLocked -> 0x88890029
        | HeadTrackingEnabled -> 0x88890030
        | HeadTrackingUnsupported -> 0x88890040
        | NotImplemented -> 0x80004001
        | NoInterface -> 0x80004002
        | NullPointer -> 0x80004003
        | Failed -> 0x80004005
        | Unexpected -> 0x8000FFFF
        | AccessDenied -> 0x80070005
        | OutOfMemory -> 0x8007000E
        | InvalidArgument -> 0x80070057
        | ElementNotFound -> 0x80070490
        | ClassNotRegistered -> 0x80040154
        | NotInitialisedCom -> 0x800401F0
        | ChangedMode -> 0x80010106
        | RpcDisconnected -> 0x80010108
        | NoAggregation -> 0x80040110
        | Unrecognised number -> number

    let private every =
        [ SFalse
          BufferEmptySuccess
          ThreadAlreadyRegisteredSuccess
          PositionStalledSuccess
          NotInitialised
          AlreadyInitialised
          WrongEndpointType
          DeviceInvalidated
          NotStopped
          BufferTooLarge
          OutOfOrder
          UnsupportedFormat
          InvalidSize
          DeviceInUse
          BufferOperationPending
          ThreadNotRegistered
          ExclusiveModeNotAllowed
          EndpointCreateFailed
          ServiceNotRunning
          EventHandleNotExpected
          ExclusiveModeOnly
          BufferDurationPeriodNotEqual
          EventHandleNotSet
          IncorrectBufferSize
          BufferSizeError
          CpuUsageExceeded
          BufferError
          BufferSizeNotAligned
          InvalidDevicePeriod
          InvalidStreamFlag
          EndpointOffloadNotCapable
          OutOfOffloadResources
          OffloadModeOnly
          NonOffloadModeOnly
          ResourcesInvalidated
          RawModeUnsupported
          EnginePeriodicityLocked
          EngineFormatLocked
          HeadTrackingEnabled
          HeadTrackingUnsupported
          NotImplemented
          NoInterface
          NullPointer
          Failed
          Unexpected
          AccessDenied
          OutOfMemory
          InvalidArgument
          ElementNotFound
          ClassNotRegistered
          NotInitialisedCom
          ChangedMode
          RpcDisconnected
          NoAggregation ]

    let private byCode = every |> List.map (fun each -> code each, each) |> Map.ofList

    let all = every

    /// <summary>
    /// The case of a code a call returned.
    /// </summary>
    /// <param name="number">The code, zero for plain success.</param>
    /// <returns>Nothing for zero, or the case: the named one, or `Unrecognised` holding the number.</returns>
    let ofCode number =
        match number with
        | 0 -> None
        | _ -> Some(Map.tryFind number byCode |> Option.defaultValue (Unrecognised number))

    /// <summary>
    /// Whether a code is a failure: the severity bit is set.
    /// </summary>
    /// <param name="number">The code.</param>
    /// <returns>True for a negative code; zero and the positive codes, S_FALSE and the AUDCLNT_S codes among them, are successes.</returns>
    let isFailure number = number < 0

    /// <summary>
    /// Whether the case says the endpoint, or the service that serves it, is no longer there to play on.
    /// </summary>
    /// <param name="named">The case.</param>
    /// <returns>True for an invalidated device, a stopped audio service, invalidated resources, an element not found and a disconnected proxy.</returns>
    let meansDeviceLost named =
        List.contains named [ DeviceInvalidated; ServiceNotRunning; ResourcesInvalidated; ElementNotFound; RpcDisconnected ]

    /// <summary>
    /// Whether the case says the format asked for is not one the endpoint takes.
    /// </summary>
    /// <param name="named">The case.</param>
    /// <returns>True for an unsupported format.</returns>
    let meansFormatRefused named = named = UnsupportedFormat
