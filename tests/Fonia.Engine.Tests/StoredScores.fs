module Fonia.Engine.Tests.StoredScores

open System
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.ReferencePatches

let private sweep =
    { SweepCentre = float 864 / 48000.0
      SweepDepth = float 144 / 48000.0
      SweepFrequency = Synth.hertz 1.46484375 }

let private stored = Reverberation.storedSettings

let private plucked =
    Synth.sine (Synth.hertz 480.0)
    |> Synth.modulateOperator (Synth.hertz 240.0) (float (BitConverter.Int32BitsToSingle 0x3EA2F983))
    |> Synth.envelope
        [ Synth.exponential 0.0 (float 12000 / 48000.0) 1.0 -9.0
          Synth.straight (float 12000 / 48000.0) (float 13000 / 48000.0) 0.001953125 0.0 ]

let private pluck =
    Synth.saw (Synth.hertz 220.0)
    |> Synth.envelope
        [ Synth.exponential 0.0 (float 24000 / 48000.0) 1.0 -7.0
          Synth.straight (float 24000 / 48000.0) (float 26000 / 48000.0) 0.0078125 0.0 ]
    |> Filter.lowPass (Synth.hertz 1200.0) 0.7071067811865476
    |> Echo.echo 0.3 0.4
    |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0)

let private burst = Synth.noise 1UL |> Synth.rampedGain (Synth.line 0.0 (float 9000 / 48000.0) 1.0 0.0)

let private burstSettings =
    { LevelSettings.ThresholdDecibels = -20.0
      KneeDecibels = 6.0
      AttackSeconds = 0.002
      ReleaseSeconds = 0.02
      Detector = Decoupled }

let private cutOff = Patch.ramp (Synth.line 0.0 (float 48000 / 48000.0) 200.0 6000.0)

/// <summary>
/// A reference render of phase 4 as the patch, the rate and the length of its section of `reference-renders.md`.
/// </summary>
/// <param name="name">The name of the stored files.</param>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The reference.</returns>
let private referenceOf name length patch =
    { Name = name
      Patch = patch
      RateHertz = 48000
      Length = length }

let all =
    sevenRenders
    @ threeImpulses
    @ [ recordingEcho
        referenceOf "plucked-reverb" 72000L (plucked |> Reverberation.schroeder stored)
        referenceOf "chorus-bell" 48000L (bell.Patch |> ModulatedDelay.chorus sweep 0.5 0.5)
        referenceOf "chain-pluck" 96000L pluck
        referenceOf
            "chain-recording"
            72000L
            (Patch.sampleSource (storedRecording ())
             |> ModulatedDelay.chorus sweep 0.5 0.5
             |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0))
        referenceOf "compressed-burst" 12000L (burst |> Dynamics.compress 4.0 burstSettings)
        referenceOf "swept-saw" 48000L (Synth.saw 110.0<hertz> |> StateVariable.sweptLowPass cutOff 4.0) ]
