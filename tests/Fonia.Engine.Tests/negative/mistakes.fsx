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
let secondsFlowToHertzPort = Score.sendFlow lead.Pitch 1 Base (Flow.constant (seconds 1.0))
let hertzFlowToLevelPort = Score.sendFlow lead.Level 1 Base (Flow.constant (hertz 1.0))
let plainFlowToHertzPort = Score.sendFlow lead.Pitch 1 Base (Flow.constant 1.0)
let misspeltPort = Score.sendFlow lead.Pich 1 Base (Flow.constant (hertz 1.0))
