module Fonia.Effects.Tests.ModulationReference

open Fonia.Primitives
open Fonia.Effects
open Fonia.Synth

/// <summary>
/// The sine frequency of a stored vector's oscillator: so many cycles in 4096 samples at 48000 hertz, exact in double.
/// </summary>
/// <param name="cycles">The number of cycles.</param>
/// <returns>The frequency.</returns>
let cyclesHertz cycles = Synth.hertz (cycles * 48000.0 / 4096.0)

/// <summary>
/// The movement of a stored vector's delay.
/// </summary>
/// <param name="centre">The centre in seconds.</param>
/// <param name="depth">The half width in seconds.</param>
/// <param name="cycles">The cycles in 4096 samples.</param>
/// <returns>The sweep.</returns>
let sweepOf centre depth cycles =
    { SweepCentre = centre
      SweepDepth = depth
      SweepFrequency = cyclesHertz cycles }

let modulationEffects =
    [ "tremolo", Tremolo.tremolo 0.8 (cyclesHertz 5.0), [ "sine"; "noise" ]
      "vibrato", ModulatedDelay.vibrato (sweepOf (float 240 / 48000.0) (float 120 / 48000.0) 5.0), [ "impulse"; "noise" ]
      "chorus", ModulatedDelay.chorus (sweepOf (float 1008 / 48000.0) (float 144 / 48000.0) 4.0) 0.5 0.5, [ "impulse"; "noise" ]
      "flanger", ModulatedDelay.flanger (sweepOf (float 96 / 48000.0) (float 64 / 48000.0) 3.0) 0.5, [ "impulse"; "noise" ] ]
