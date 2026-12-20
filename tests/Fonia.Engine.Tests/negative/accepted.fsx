#r "Fonia.Primitives.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Engine.dll"
open Fonia.Patch
open Fonia.Flow
open Fonia.Engine
/// <summary>
/// The ports a sound hands out.
/// </summary>
type Lead =
    {
        /// The pitch, in hertz.
        Pitch: Port<Fonia.Primitives.hertz>
        /// The level, with no unit.
        Level: Port<1>
    }
let written = Score.declare 1 1 0.05 (Patch.parameterPort "level" Level 1.0f) (fun key -> { Pitch = Port.hertz key "pitch"; Level = Port.dimensionless key "level" })
let lead = snd written
/// <summary>
/// A flow in hertz for the pitch.
/// </summary>
/// <returns>The event.</returns>
let hertzFlowToHertzPort () = Score.sendFlow lead.Pitch 1 Base (Flow.constant (hertz 1.0))
/// <summary>
/// A flow with no unit for the level.
/// </summary>
/// <returns>The event.</returns>
let plainFlowToLevelPort () = Score.sendFlow lead.Level 1 Base (Flow.constant 1.0)
/// <summary>
/// A move from now for a modulation of the pitch.
/// </summary>
/// <returns>The event.</returns>
let moveFromNow () = Score.sendFlow lead.Pitch 1 (Modulation(LayerName "vibrato")) (Flow.fromNow (hertz 440.0) (seconds 0.1) Ease.smooth)
printfn "accepted"
