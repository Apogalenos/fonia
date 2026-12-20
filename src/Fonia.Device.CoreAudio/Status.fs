namespace Fonia.Device.CoreAudio

/// <summary>
/// What a call of AudioToolbox or CoreAudio answered when it did not succeed, as a case of its own.
/// </summary>
/// <remarks>
/// The names and the values are those of the system's headers (AUComponent.h, AudioHardwareBase.h and AudioHardware.h, CoreAudioBaseTypes.h of the macOS SDK); the status of a call is a signed 32-bit number of an open set, so the last case holds a number the headers of this SDK do not name, as a value, never as a wildcard.
/// </remarks>
type Status =
    | InvalidProperty
    | InvalidParameter
    | InvalidElement
    | NoConnection
    | FailedInitialisation
    | TooManyFramesToProcess
    | FormatNotSupported
    | Uninitialized
    | InvalidScope
    | PropertyNotWritable
    | CannotDoInCurrentContext
    | InvalidPropertyValue
    | PropertyNotInUse
    | AlreadyInitialised
    | Unauthorized
    | RenderTimeout
    | HardwareNotRunning
    | HardwareUnspecified
    | UnknownProperty
    | BadPropertySize
    | IllegalOperation
    | BadObject
    | BadDevice
    | BadStream
    | UnsupportedOperation
    | HardwareNotReady
    | UnsupportedDeviceFormat
    | DeviceNotShared
    | ParameterError
    | MemoryFull
    | Unimplemented
    | Unrecognised of code: int

module Status =

    /// <summary>
    /// The case of a status the system returned.
    /// </summary>
    /// <param name="code">The status, zero for success.</param>
    /// <returns>Nothing for success, or the case of the failure.</returns>
    let ofCode code =
        match code with
        | 0 -> None
        | -10879 -> Some InvalidProperty
        | -10878 -> Some InvalidParameter
        | -10877 -> Some InvalidElement
        | -10876 -> Some NoConnection
        | -10875 -> Some FailedInitialisation
        | -10874 -> Some TooManyFramesToProcess
        | -10868 -> Some FormatNotSupported
        | -10867 -> Some Uninitialized
        | -10866 -> Some InvalidScope
        | -10865 -> Some PropertyNotWritable
        | -10863 -> Some CannotDoInCurrentContext
        | -10851 -> Some InvalidPropertyValue
        | -10850 -> Some PropertyNotInUse
        | -10849 -> Some AlreadyInitialised
        | -10847 -> Some Unauthorized
        | -66745 -> Some RenderTimeout
        | 1937010544 -> Some HardwareNotRunning
        | 2003329396 -> Some HardwareUnspecified
        | 2003332927 -> Some UnknownProperty
        | 561211770 -> Some BadPropertySize
        | 1852797029 -> Some IllegalOperation
        | 560947818 -> Some BadObject
        | 560227702 -> Some BadDevice
        | 561214578 -> Some BadStream
        | 1970171760 -> Some UnsupportedOperation
        | 1852990585 -> Some HardwareNotReady
        | 560226676 -> Some UnsupportedDeviceFormat
        | 560492391 -> Some DeviceNotShared
        | -50 -> Some ParameterError
        | -108 -> Some MemoryFull
        | -4 -> Some Unimplemented
        | other -> Some(Unrecognised other)

    /// <summary>
    /// The number the system returned for a status.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The signed 32-bit number of the SDK's headers; the number held by a status the headers do not name.</returns>
    /// <remarks>
    /// The inverse of `ofCode` on every failure: `ofCode (code status)` is `Some status`.
    /// </remarks>
    let code status =
        match status with
        | InvalidProperty -> -10879
        | InvalidParameter -> -10878
        | InvalidElement -> -10877
        | NoConnection -> -10876
        | FailedInitialisation -> -10875
        | TooManyFramesToProcess -> -10874
        | FormatNotSupported -> -10868
        | Uninitialized -> -10867
        | InvalidScope -> -10866
        | PropertyNotWritable -> -10865
        | CannotDoInCurrentContext -> -10863
        | InvalidPropertyValue -> -10851
        | PropertyNotInUse -> -10850
        | AlreadyInitialised -> -10849
        | Unauthorized -> -10847
        | RenderTimeout -> -66745
        | HardwareNotRunning -> 1937010544
        | HardwareUnspecified -> 2003329396
        | UnknownProperty -> 2003332927
        | BadPropertySize -> 561211770
        | IllegalOperation -> 1852797029
        | BadObject -> 560947818
        | BadDevice -> 560227702
        | BadStream -> 561214578
        | UnsupportedOperation -> 1970171760
        | HardwareNotReady -> 1852990585
        | UnsupportedDeviceFormat -> 560226676
        | DeviceNotShared -> 560492391
        | ParameterError -> -50
        | MemoryFull -> -108
        | Unimplemented -> -4
        | Unrecognised other -> other

    /// <summary>
    /// Whether a status says that the device the call was made on is no longer there or no longer usable.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a bad object, device or stream, and for a hardware that is not running or not ready.</returns>
    let meansDeviceLost status =
        match status with
        | BadObject
        | BadDevice
        | BadStream
        | HardwareNotRunning
        | HardwareNotReady -> true
        | InvalidProperty
        | InvalidParameter
        | InvalidElement
        | NoConnection
        | FailedInitialisation
        | TooManyFramesToProcess
        | FormatNotSupported
        | Uninitialized
        | InvalidScope
        | PropertyNotWritable
        | CannotDoInCurrentContext
        | InvalidPropertyValue
        | PropertyNotInUse
        | AlreadyInitialised
        | Unauthorized
        | RenderTimeout
        | HardwareUnspecified
        | UnknownProperty
        | BadPropertySize
        | IllegalOperation
        | UnsupportedOperation
        | UnsupportedDeviceFormat
        | DeviceNotShared
        | ParameterError
        | MemoryFull
        | Unimplemented
        | Unrecognised _ -> false

    /// <summary>
    /// Whether a status says that the format asked for is not one the system takes.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for the two statuses that name a format.</returns>
    let meansFormatRefused status =
        match status with
        | FormatNotSupported
        | UnsupportedDeviceFormat -> true
        | InvalidProperty
        | InvalidParameter
        | InvalidElement
        | NoConnection
        | FailedInitialisation
        | TooManyFramesToProcess
        | Uninitialized
        | InvalidScope
        | PropertyNotWritable
        | CannotDoInCurrentContext
        | InvalidPropertyValue
        | PropertyNotInUse
        | AlreadyInitialised
        | Unauthorized
        | RenderTimeout
        | HardwareNotRunning
        | HardwareUnspecified
        | UnknownProperty
        | BadPropertySize
        | IllegalOperation
        | BadObject
        | BadDevice
        | BadStream
        | UnsupportedOperation
        | HardwareNotReady
        | DeviceNotShared
        | ParameterError
        | MemoryFull
        | Unimplemented
        | Unrecognised _ -> false
