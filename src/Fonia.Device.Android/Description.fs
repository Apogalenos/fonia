namespace Fonia.Device.Android

open Fonia.Device

/// <summary>
/// What reads whether AAudio's library is there without opening a stream.
/// </summary>
/// <remarks>
/// The real reads are made by `Interop.description`; a test makes another that answers what it is told.
/// </remarks>
[<NoEquality; NoComparison>]
type AndroidDescriptionCalls =
    {
        /// Whether AAudio's library and its exports are present, or why they are not.
        Presence: unit -> Result<unit, Failure>
    }

module AndroidDescription =

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>A function that reads them, or says why not. It opens no stream, starts nothing and makes no sound.</returns>
    /// <remarks>
    /// AAudio states nothing of the device without opening a stream, so every property is not stated; a library that is absent is told as absent and any other failure as refused.
    /// </remarks>
    let describeWith calls =
        fun () ->
            match calls.Presence() with
            | Ok() -> Ok(OutputDescription.unstated ())
            | Error failure ->
                match AaudioDevice.systemFault failure with
                | SystemAbsent name -> Error(DescriptionRefused(SystemAbsent name))
                | fault -> Error(DescriptionRefused fault)
