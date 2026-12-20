module Fonia.Engine.Tests.ReferenceDefinitions

open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Effects

/// <summary>
/// The patch of the specification's definition `tone`, or `tone2` with the other envelope and default pitch.
/// </summary>
/// <param name="pitch">The default pitch in hertz.</param>
/// <param name="rise">The samples of the rise of the envelope.</param>
/// <param name="ending">The sample the envelope ends at.</param>
/// <returns>The patch: a sine driven by the pitch port, the straight envelope, the level port.</returns>
let private toneOf pitch rise ending =
    Synth.sineAt (Synth.parameter "pitch" Frequency pitch)
    |> Synth.envelope [ Synth.straight 0.0 (float rise / 48000.0) 0.0 1.0; Synth.straight (float rise / 48000.0) (float ending / 48000.0) 1.0 0.0 ]
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// The patch of the specification's definition `echoed`.
/// </summary>
/// <returns>The patch: a held sine through a falling envelope and a feedback delay, then the level port.</returns>
let private echoedPatch () =
    Synth.sine (Synth.hertz 880.0)
    |> Synth.envelope [ Synth.straight 0.0 (float 2400 / 48000.0) 1.0 0.0 ]
    |> Echo.echo (float 2000 / 48000.0) 0.5
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// The three definitions of the specification, written with the surface: `tone` (1, version 1), `tone2` (1, version 2) and `echoed` (3, version 1).
/// </summary>
/// <returns>The written definitions.</returns>
let written () =
    [ Score.definition 1 1 0.05 (toneOf 440.0 240 24000)
      Score.definition 1 2 0.025 (toneOf 660.0 120 6000)
      Score.definition 3 1 0.025 (echoedPatch ()) ]
