namespace Fonia.Device.Android

/// <summary>
/// What a call of AAudio's library answered, by name; the codes are those of the NDK's header.
/// </summary>
type Status =
    | Disconnected
    | IllegalArgument
    | InvalidState
    | InvalidHandle
    | Unavailable
    | NoFreeHandles
    | NoMemory
    | TimedOut
    | InvalidFormat
    | OutOfRange
    | NoService
    | InvalidRate
    | Internal
    | Unimplemented
    | Unlisted of code: int

module Status =

    /// <summary>
    /// The status of a result code that is an error.
    /// </summary>
    /// <param name="code">The code the library returned; an error is negative.</param>
    /// <returns>The status, with the code kept when the table has no name for it.</returns>
    let ofCode code =
        match code with
        | -899 -> Disconnected
        | -898 -> IllegalArgument
        | -896 -> Internal
        | -895 -> InvalidState
        | -892 -> InvalidHandle
        | -890 -> Unimplemented
        | -889 -> Unavailable
        | -888 -> NoFreeHandles
        | -887 -> NoMemory
        | -885 -> TimedOut
        | -883 -> InvalidFormat
        | -882 -> OutOfRange
        | -881 -> NoService
        | -880 -> InvalidRate
        | other -> Unlisted other

    /// <summary>
    /// Whether a failure of opening says that the format asked for is the cause.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a format, a rate, an argument or a range the system refuses.</returns>
    let meansFormatRefused status =
        match status with
        | InvalidFormat
        | InvalidRate
        | IllegalArgument
        | OutOfRange -> true
        | Disconnected
        | InvalidState
        | InvalidHandle
        | Unavailable
        | NoFreeHandles
        | NoMemory
        | TimedOut
        | NoService
        | Internal
        | Unimplemented
        | Unlisted _ -> false

    /// <summary>
    /// The result code of a status: the inverse of `ofCode`.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>The code the library's header gives it, or the code kept in an unlisted status.</returns>
    let code status =
        match status with
        | Disconnected -> -899
        | IllegalArgument -> -898
        | Internal -> -896
        | InvalidState -> -895
        | InvalidHandle -> -892
        | Unimplemented -> -890
        | Unavailable -> -889
        | NoFreeHandles -> -888
        | NoMemory -> -887
        | TimedOut -> -885
        | InvalidFormat -> -883
        | OutOfRange -> -882
        | NoService -> -881
        | InvalidRate -> -880
        | Unlisted other -> other

    /// <summary>
    /// Whether a status says that the stream, or the service behind it, is lost for good.
    /// </summary>
    /// <param name="status">The status.</param>
    /// <returns>True for a disconnected stream and for a service that is gone: the stream must be opened again.</returns>
    let meansStreamLost status =
        match status with
        | Disconnected
        | NoService -> true
        | IllegalArgument
        | InvalidState
        | InvalidHandle
        | Unavailable
        | NoFreeHandles
        | NoMemory
        | TimedOut
        | InvalidFormat
        | OutOfRange
        | InvalidRate
        | Internal
        | Unimplemented
        | Unlisted _ -> false
