namespace Fonia.Device.Linux

/// <summary>
/// What a call of the PulseAudio client library answered when it did not succeed, as a case of its own.
/// </summary>
/// <remarks>
/// The names and values are those of `pa_error_code_t` in `pulse/def.h` of PulseAudio 16 (protocol 35): an error is a positive number, zero is success, and the library's own functions return minus one and leave the number in `pa_context_errno`. The set is open (a later server may add a code), so the last case holds a number the header of this version does not name, as a value, never as a wildcard.
/// </remarks>
type PulseStatus =
    | Access
    | Command
    | Invalid
    | Exists
    | NoEntity
    | ConnectionRefused
    | Protocol
    | Timeout
    | AuthKey
    | Internal
    | ConnectionTerminated
    | Killed
    | InvalidServer
    | ModuleInitFailed
    | BadState
    | NoData
    | Version
    | TooLarge
    | NotSupported
    | Unknown
    | NoExtension
    | Obsolete
    | NotImplemented
    | Forked
    | Io
    | Busy
    | Unrecognised of code: int

module PulseStatus =

    /// <summary>
    /// The case of a status the library reported.
    /// </summary>
    /// <param name="code">The error number from `pa_context_errno`, zero for success.</param>
    /// <returns>Nothing for success, or the case of the failure.</returns>
    let ofCode code =
        match code with
        | 0 -> None
        | 1 -> Some Access
        | 2 -> Some Command
        | 3 -> Some Invalid
        | 4 -> Some Exists
        | 5 -> Some NoEntity
        | 6 -> Some ConnectionRefused
        | 7 -> Some Protocol
        | 8 -> Some Timeout
        | 9 -> Some AuthKey
        | 10 -> Some Internal
        | 11 -> Some ConnectionTerminated
        | 12 -> Some Killed
        | 13 -> Some InvalidServer
        | 14 -> Some ModuleInitFailed
        | 15 -> Some BadState
        | 16 -> Some NoData
        | 17 -> Some Version
        | 18 -> Some TooLarge
        | 19 -> Some NotSupported
        | 20 -> Some Unknown
        | 21 -> Some NoExtension
        | 22 -> Some Obsolete
        | 23 -> Some NotImplemented
        | 24 -> Some Forked
        | 25 -> Some Io
        | 26 -> Some Busy
        | other -> Some(Unrecognised other)

    /// <summary>
    /// The error number the library reports for a status.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The error number from `pa_context_errno`, or the number the header does not name.</returns>
    let code status =
        match status with
        | Access -> 1
        | Command -> 2
        | Invalid -> 3
        | Exists -> 4
        | NoEntity -> 5
        | ConnectionRefused -> 6
        | Protocol -> 7
        | Timeout -> 8
        | AuthKey -> 9
        | Internal -> 10
        | ConnectionTerminated -> 11
        | Killed -> 12
        | InvalidServer -> 13
        | ModuleInitFailed -> 14
        | BadState -> 15
        | NoData -> 16
        | Version -> 17
        | TooLarge -> 18
        | NotSupported -> 19
        | Unknown -> 20
        | NoExtension -> 21
        | Obsolete -> 22
        | NotImplemented -> 23
        | Forked -> 24
        | Io -> 25
        | Busy -> 26
        | Unrecognised number -> number

    /// <summary>
    /// Whether a status says that the server is not there, or is no longer there.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a refused, terminated, killed or unreadable connection.</returns>
    let meansServerAbsent status =
        match status with
        | ConnectionRefused
        | ConnectionTerminated
        | Killed
        | InvalidServer
        | Protocol
        | Io -> true
        | Access
        | Command
        | Invalid
        | Exists
        | NoEntity
        | Timeout
        | AuthKey
        | Internal
        | ModuleInitFailed
        | BadState
        | NoData
        | Version
        | TooLarge
        | NotSupported
        | Unknown
        | NoExtension
        | Obsolete
        | NotImplemented
        | Forked
        | Busy
        | Unrecognised _ -> false

    /// <summary>
    /// Whether a status says that the stream's format, as asked, is not one the server takes.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for an invalid argument or a feature the server does not support.</returns>
    let meansFormatRefused status =
        match status with
        | Invalid
        | NotSupported
        | NotImplemented -> true
        | Access
        | Command
        | Exists
        | NoEntity
        | ConnectionRefused
        | Protocol
        | Timeout
        | AuthKey
        | Internal
        | ConnectionTerminated
        | Killed
        | InvalidServer
        | ModuleInitFailed
        | BadState
        | NoData
        | Version
        | TooLarge
        | Unknown
        | NoExtension
        | Obsolete
        | Forked
        | Io
        | Busy
        | Unrecognised _ -> false

    /// <summary>
    /// The name of a case, with its code where it carries one, without reflection.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The case's name.</returns>
    let name status =
        match status with
        | Access -> "Access"
        | Command -> "Command"
        | Invalid -> "Invalid"
        | Exists -> "Exists"
        | NoEntity -> "NoEntity"
        | ConnectionRefused -> "ConnectionRefused"
        | Protocol -> "Protocol"
        | Timeout -> "Timeout"
        | AuthKey -> "AuthKey"
        | Internal -> "Internal"
        | ConnectionTerminated -> "ConnectionTerminated"
        | Killed -> "Killed"
        | InvalidServer -> "InvalidServer"
        | ModuleInitFailed -> "ModuleInitFailed"
        | BadState -> "BadState"
        | NoData -> "NoData"
        | Version -> "Version"
        | TooLarge -> "TooLarge"
        | NotSupported -> "NotSupported"
        | Unknown -> "Unknown"
        | NoExtension -> "NoExtension"
        | Obsolete -> "Obsolete"
        | NotImplemented -> "NotImplemented"
        | Forked -> "Forked"
        | Io -> "Io"
        | Busy -> "Busy"
        | Unrecognised code -> $"Unrecognised {code}"
