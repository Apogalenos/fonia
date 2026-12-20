namespace Fonia.Files

open System
open Fonia.Engine
open Fonia.Output
open Fonia.Wav

/// <summary>
/// Why a written score is not written as a file.
/// </summary>
type ScoreFileFault =
    | ScoreNotRendered of fault: RenderFault
    | FileNotWritten of fault: WavFileError
    | RenderedChannelsDiffer of rendered: int * granted: int

module ScoreFile =

    /// <summary>
    /// Renders a written score offline and writes it as the bytes of a WAV file of one channel in the granted format.
    /// </summary>
    /// <param name="grant">The format granted.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over.</param>
    /// <param name="callLength">The samples of each call of advance, at least one.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The timed events, in any order.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The bytes of the file and the journal, or the fault.</returns>
    let private renderOneChannel grant voices stealFade callLength written events length =
        Score.render grant.GrantedRate voices stealFade callLength written events length
        |> Result.mapError ScoreNotRendered
        |> Result.bind (fun (samples, journal) ->
            WavFile.ofSamples grant (ReadOnlyMemory samples)
            |> Result.map (fun bytes -> bytes, journal)
            |> Result.mapError FileNotWritten)

    /// <summary>
    /// Renders a written score offline and writes it as the bytes of a WAV file in the granted format.
    /// </summary>
    /// <param name="grant">The format granted: its rate is the rate the engine renders at, its encoding and dither are the file's, and its channels must be one, because a render is one channel; a caller who wants it in two channels makes the copy and writes the file with the file function.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the grant's rate by R5 into at least one sample.</param>
    /// <param name="callLength">The samples of each call of advance, at least one.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The timed events, in any order.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The bytes of the file and the journal, or the fault.</returns>
    let render grant voices stealFade callLength written events length =
        match grant.GrantedChannels with
        | 1 -> renderOneChannel grant voices stealFade callLength written events length
        | granted -> Error(RenderedChannelsDiffer(1, granted))
