namespace Fonia.WindowsKit

/// <summary>
/// What a run of the first-run program came to.
/// </summary>
type Ending =
    | Finished
    | Differed
    | Stopped of reason: string
    | Absent of library: string
    | Unwritable of file: string * reason: string
    | Misused of usage: string
    | Crashed of report: string

module Ending =

    /// <summary>
    /// The number the program exits with.
    /// </summary>
    /// <param name="ending">What the run came to.</param>
    /// <returns>0 when it went well, 1 when it stopped or the sound differed, 2 when the sound library is absent, 3 when the file could not be written, 64 when the command was not understood, 70 when the program met a failure nobody named.</returns>
    let exitCode ending =
        match ending with
        | Finished -> 0
        | Differed
        | Stopped _ -> 1
        | Absent _ -> 2
        | Unwritable _ -> 3
        | Misused _ -> 64
        | Crashed _ -> 70

    /// <summary>
    /// The one plain line that says whether it went well and which file to send back.
    /// </summary>
    /// <param name="file">The file the report was written to.</param>
    /// <param name="ending">What the run came to.</param>
    /// <returns>The line, in everyday words.</returns>
    let plainLine file ending =
        match ending with
        | Finished -> $"It went well. Please send back the file {file}."
        | Differed -> $"The sound was played but did not check out. Please send back the file {file}."
        | Stopped _ -> $"It stopped part of the way. Please send back the file {file}: it says where."
        | Absent _ -> $"This computer has no Windows sound system the program could use. Please send back the file {file} anyway."
        | Unwritable(wanted, _) -> $"The file {wanted} could not be written here. Please move this folder to your Desktop and try again."
        | Misused usage -> usage
        | Crashed _ -> $"The program met a problem it did not expect. Please send back the file {file} and a photo of this window."
