module Fonia.Tests.RenderSound

open Fonia

/// <summary>
/// Renders a sound of the surface offline, started at the first sample and never released.
/// </summary>
/// <param name="rate">The sample rate in hertz.</param>
/// <param name="seconds">The seconds to render.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples of the one channel.</returns>
let samples rate seconds sound =
    let patch = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"the sound was refused: %A{faults}")
    let release = Sound.release sound |> Option.map (fun length -> length / 1.0<s>) |> Option.defaultValue 0.005
    let written = [ Fonia.Engine.Score.definition 1 1 release patch ]
    let events = [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 []) ]
    let length = int (ceil (seconds * float rate))

    match Fonia.Engine.Score.render rate 1 release 512 written events length with
    | Ok(rendered, _) -> rendered
    | Error fault -> failwith $"the render was refused: %A{fault}"
