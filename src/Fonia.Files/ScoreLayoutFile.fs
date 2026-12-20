namespace Fonia.Files

open System
open Fonia.Engine
open Fonia.Output
open Fonia.Place
open Fonia.Wav

/// <summary>
/// Why a written score is not written as a file of the channels of a layout.
/// </summary>
type ScoreLayoutFileFault =
    | LayoutScoreNotRendered of fault: Fonia.Engine.RenderFault
    | LayoutFileNotWritten of fault: SpeakerFileFault
    | HeadphonesFileNotWritten of fault: WavFileError

module ScoreLayoutFile =

    /// <summary>
    /// Renders a written score offline to the channels of a layout and writes the frames as the bytes of a WAV file in the granted format.
    /// </summary>
    /// <param name="grant">The format granted: its rate is the rate the engine renders at, its channels must be the layout's, its encoding and dither are the file's.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the grant's rate by R5 into at least one sample.</param>
    /// <param name="callLength">The samples of each call of the engine, at least one.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The written events, in any order, times as written, places as plain numbers in metres.</param>
    /// <param name="length">The frames to render, zero or more.</param>
    /// <param name="layout">The layout: loudspeakers of one plane, or headphones.</param>
    /// <param name="listener">The listener, fixed for the whole score: for loudspeakers its position, for headphones its pose.</param>
    /// <returns>The bytes of the file and the journal, or the fault.</returns>
    /// <remarks>
    /// Loudspeakers are written in the extensible form with the places of their channels, so a layout whose order is not the order of the mask's bits (the Core Audio 7.1) is refused by the writer with the order required and nothing is reordered; headphones are two channels of a plain file with no stated places. The frames are the ones Score.renderOnLayout gives.
    /// </remarks>
    let render grant voices stealFade callLength written events length layout listener =
        Score.renderOnLayout grant.GrantedRate voices stealFade callLength written events length layout listener
        |> Result.mapError LayoutScoreNotRendered
        |> Result.bind (fun (frames, journal) ->
            match layout with
            | Headphones ->
                WavFile.ofSamples grant (ReadOnlyMemory frames)
                |> Result.mapError HeadphonesFileNotWritten
                |> Result.map (fun bytes -> bytes, journal)
            | Loudspeakers _ ->
                SpeakerFile.ofSamples grant layout (ReadOnlyMemory frames)
                |> Result.mapError LayoutFileNotWritten
                |> Result.map (fun bytes -> bytes, journal))
