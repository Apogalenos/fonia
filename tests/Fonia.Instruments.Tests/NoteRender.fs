module Fonia.Instruments.Tests.NoteRender

open Fonia

let rate = 48000

/// <summary>
/// Renders a sound offline, struck at the first sample and released after a hold.
/// </summary>
/// <param name="holdSeconds">The seconds after which the note is released, or none to leave it alone.</param>
/// <param name="totalSeconds">The seconds to render.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples of the one channel, single precision.</returns>
let samples holdSeconds totalSeconds sound =
    let patch = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"the sound was refused: %A{faults}")
    let release = Sound.release sound |> Option.map (fun length -> length / 1.0<s>) |> Option.defaultValue 0.005
    let written = [ Fonia.Engine.Score.definition 1 1 release patch ]

    let events =
        [ Some(Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 []))
          holdSeconds |> Option.map (fun seconds -> Fonia.Engine.Score.atSecond seconds (Fonia.Engine.Score.release 1)) ]
        |> List.choose id

    let length = int (ceil (totalSeconds * float rate))

    match Fonia.Engine.Score.render rate 1 release 512 written events length with
    | Ok(rendered, _) -> rendered
    | Error fault -> failwith $"the render was refused: %A{fault}"

/// <summary>
/// Renders a sound that dies by itself, never released.
/// </summary>
/// <param name="totalSeconds">The seconds to render.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples widened to double precision.</returns>
let dying totalSeconds sound =
    samples None totalSeconds sound |> Array.map float

/// <summary>
/// Renders a held sound, released after the hold and left to fade.
/// </summary>
/// <param name="holdSeconds">The seconds the note is held.</param>
/// <param name="totalSeconds">The seconds to render in all.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples widened to double precision.</returns>
let held holdSeconds totalSeconds sound =
    samples (Some holdSeconds) totalSeconds sound |> Array.map float
