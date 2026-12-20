namespace Fonia.Device.Linux

/// <summary>
/// What a call of ALSA's library answered when it did not succeed, as a case of its own.
/// </summary>
/// <remarks>
/// ALSA's functions return a negative `errno` of Linux (the same numbers on x86-64 and arm64) or a count; the set is open, so the last case holds a number the table does not name, as a value, never as a wildcard.
/// </remarks>
type AlsaStatus =
    | NotPermitted
    | NoSuchFile
    | Interrupted
    | IoError
    | NoSuchAddress
    | BadDescriptor
    | TryAgain
    | OutOfMemory
    | AccessDenied
    | DeviceBusy
    | NoSuchDevice
    | InvalidArgument
    | BrokenPipe
    | PcmNotImplemented
    | PcmBadState
    | PcmSuspended
    | PcmNotSupported
    | UnrecognisedError of code: int

/// <summary>
/// What a push loop does with a failed write.
/// </summary>
type WriteResponse =
    | WriteAgain
    | RecoverThenWrite
    | GiveUp

module AlsaStatus =

    /// <summary>
    /// The case of a value an ALSA call returned.
    /// </summary>
    /// <param name="code">The value: negative for an error, otherwise a count or zero.</param>
    /// <returns>Nothing for a value that is not an error, or the case.</returns>
    let ofCode code =
        match code with
        | code when code >= 0 -> None
        | -1 -> Some NotPermitted
        | -2 -> Some NoSuchFile
        | -4 -> Some Interrupted
        | -5 -> Some IoError
        | -6 -> Some NoSuchAddress
        | -9 -> Some BadDescriptor
        | -11 -> Some TryAgain
        | -12 -> Some OutOfMemory
        | -13 -> Some AccessDenied
        | -16 -> Some DeviceBusy
        | -19 -> Some NoSuchDevice
        | -22 -> Some InvalidArgument
        | -32 -> Some BrokenPipe
        | -38 -> Some PcmNotImplemented
        | -77 -> Some PcmBadState
        | -86 -> Some PcmSuspended
        | -95 -> Some PcmNotSupported
        | other -> Some(UnrecognisedError other)

    /// <summary>
    /// The value ALSA answers for a status.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The negative errno, or the number the table does not name.</returns>
    let code status =
        match status with
        | NotPermitted -> -1
        | NoSuchFile -> -2
        | Interrupted -> -4
        | IoError -> -5
        | NoSuchAddress -> -6
        | BadDescriptor -> -9
        | TryAgain -> -11
        | OutOfMemory -> -12
        | AccessDenied -> -13
        | DeviceBusy -> -16
        | NoSuchDevice -> -19
        | InvalidArgument -> -22
        | BrokenPipe -> -32
        | PcmNotImplemented -> -38
        | PcmBadState -> -77
        | PcmSuspended -> -86
        | PcmNotSupported -> -95
        | UnrecognisedError number -> number

    /// <summary>
    /// Whether a status says that the device or its file is not there.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a missing file or a missing device.</returns>
    let meansDeviceAbsent status =
        match status with
        | NoSuchFile
        | NoSuchDevice -> true
        | NotPermitted
        | Interrupted
        | IoError
        | NoSuchAddress
        | BadDescriptor
        | TryAgain
        | OutOfMemory
        | AccessDenied
        | DeviceBusy
        | InvalidArgument
        | BrokenPipe
        | PcmNotImplemented
        | PcmBadState
        | PcmSuspended
        | PcmNotSupported
        | UnrecognisedError _ -> false

    /// <summary>
    /// Whether a status says that the system suspended the device.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a suspended stream, which the library resumes by its recovery.</returns>
    let meansSuspended status = status = PcmSuspended

    /// <summary>
    /// What a loop that writes does with a failed write.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>Write again for an interrupted or not yet ready call; recover and write again for an underrun or a suspended stream (ALSA's documented remedy, `snd_pcm_recover`); give up for the rest, which includes a device that is gone.</returns>
    let response status =
        match status with
        | Interrupted
        | TryAgain -> WriteAgain
        | BrokenPipe
        | PcmSuspended -> RecoverThenWrite
        | NotPermitted
        | NoSuchFile
        | IoError
        | NoSuchAddress
        | BadDescriptor
        | OutOfMemory
        | AccessDenied
        | DeviceBusy
        | NoSuchDevice
        | InvalidArgument
        | PcmNotImplemented
        | PcmBadState
        | PcmNotSupported
        | UnrecognisedError _ -> GiveUp

    /// <summary>
    /// The name of a case, with its code where it carries one, without reflection.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The case's name.</returns>
    let name status =
        match status with
        | NotPermitted -> "NotPermitted"
        | NoSuchFile -> "NoSuchFile"
        | Interrupted -> "Interrupted"
        | IoError -> "IoError"
        | NoSuchAddress -> "NoSuchAddress"
        | BadDescriptor -> "BadDescriptor"
        | TryAgain -> "TryAgain"
        | OutOfMemory -> "OutOfMemory"
        | AccessDenied -> "AccessDenied"
        | DeviceBusy -> "DeviceBusy"
        | NoSuchDevice -> "NoSuchDevice"
        | InvalidArgument -> "InvalidArgument"
        | BrokenPipe -> "BrokenPipe"
        | PcmNotImplemented -> "PcmNotImplemented"
        | PcmBadState -> "PcmBadState"
        | PcmSuspended -> "PcmSuspended"
        | PcmNotSupported -> "PcmNotSupported"
        | UnrecognisedError code -> $"UnrecognisedError {code}"
