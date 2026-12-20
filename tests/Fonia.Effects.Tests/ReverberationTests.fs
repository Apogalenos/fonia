module Fonia.Effects.Tests.ReverberationTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.HandTables
open Fonia.Effects.Tests.EffectReference

let private stored = Reverberation.storedSettings

let private reverberation = Reverberation.schroeder stored

/// <summary>
/// The comb gains of a list of delays for a decay length.
/// </summary>
/// <param name="decay">The decay length in seconds.</param>
/// <param name="delays">The delays in seconds.</param>
/// <returns>The gains in the order of the delays.</returns>
let private gainsOf decay delays =
    delays |> List.map (fun delay -> Reverberation.combGain decay delay)

/// <summary>
/// A delay in seconds as the whole number of samples at 48000 hertz.
/// </summary>
/// <param name="seconds">The delay.</param>
/// <returns>The number of samples.</returns>
let private whole seconds = int (round (seconds * 48000.0))

/// <summary>
/// Checks that the settings of a decay are the stored delays with that decay, and that the stored settings are the settings of their own decay.
/// </summary>
[<Fact>]
let ``the settings of a decay are the stored delays with that decay`` () =
    Assert.True((stored = Reverberation.settingsOfDecay stored.DecayLength), "the stored settings")

    for decay in [ float 1 / 48000.0; float 48000 / 48000.0; float 96000 / 48000.0; float 192000 / 48000.0 ] do
        let made = Reverberation.settingsOfDecay decay
        Assert.True((made = { stored with DecayLength = decay }), $"decay {decay}")

        sameTable
            (Operators.sequence (Synth.noise 3UL) (Reverberation.schroeder { stored with DecayLength = decay } Patch.wire))
            (Synth.noise 3UL |> Reverberation.schroeder made)

/// <summary>
/// Checks that the four comb gains from the decay time are the stored hash and lie within the 1.1 units in the last place of 11.6 of the stored doubles.
/// </summary>
[<Fact>]
let ``the four comb gains from the decay time are the stored hash and within the stored bound`` () =
    let gains = gainsOf stored.DecayLength stored.CombDelays

    Assert.Equal(storedText "effect-reverb-comb-gains.sha256", hashOf (Array.ofList gains))

    let reference = storedDoubles "reverb-comb-gains"

    gains
    |> List.iteri (fun index gain ->
        Assert.Equal(float (whole stored.CombDelays[index]), reference[index])
        Assert.True((abs (float gain - reference[4 + index]) <= 1.1 * Math.Pow(2.0, -24.0)), $"comb {index}: {gain}"))

/// <summary>
/// Checks that the reverberation of the stored set is, as a canonical table and by patch hash, the four combs side by side, merged, then the two all-passes in sequence, each written by hand from its node list.
/// </summary>
[<Fact>]
let ``the reverberation equals the combs and all-passes written by hand joined by the operators`` () =
    let gains = gainsOf stored.DecayLength stored.CombDelays |> List.map float

    let expected =
        reverberationByHand
            (List.zip (stored.CombDelays |> List.map whole) gains)
            [ 240, 0.7; 82, 0.7 ]

    sameTable expected (Patch.wire |> Reverberation.schroeder stored)

/// <summary>
/// Checks the same with other delays, a decay time and a single comb, to show that the settings and not the stored numbers are what is read.
/// </summary>
[<Fact>]
let ``the reverberation reads its settings`` () =
    let settings =
        { CombDelays = [ float 101 / 48000.0; float 211 / 48000.0 ]
          AllPassStages =
            [ { StageDelay = float 17 / 48000.0
                StageGain = 0.5 } ]
          DecayLength = float 4000 / 48000.0 }

    let gains = gainsOf settings.DecayLength settings.CombDelays |> List.map float
    sameTable (reverberationByHand [ 101, gains[0]; 211, gains[1] ] [ 17, 0.5 ]) (Patch.wire |> Reverberation.schroeder settings)

/// <summary>
/// Checks that the reverberation piped after a source is the sequence of the source and the reverberation.
/// </summary>
[<Fact>]
let ``piping a source into the reverberation is the sequence of the source and the reverberation`` () =
    let source = Synth.noise 4UL
    sameTable (Operators.sequence source (Patch.wire |> Reverberation.schroeder stored)) (source |> Reverberation.schroeder stored)

/// <summary>
/// Checks that the reverberation renders its stored float32 hash over the stored impulse and noise at every block length, among them 81, 82 and 83 around the shortest delay.
/// </summary>
[<Fact>]
let ``the reverberation renders its stored hash at every block length`` () =
    checkStoredHash "reverb-schroeder" reverberation [ "impulse"; "noise" ]

/// <summary>
/// Checks that the reverberation lies within the stored bound of the stored float64 vector on both rows.
/// </summary>
[<Fact>]
let ``the reverberation lies within the stored bound of the stored float64 vector`` () =
    checkWithinBound "reverb-schroeder" reverberation [ "impulse"; "noise" ]

/// <summary>
/// Checks the decay time on the impulse response of each comb: at the echo nearest the decay length the level is minus sixty decibels times the echo's time over the decay length, within 0.01 dB (the gain's 1.1 units in the last place accumulate to under 1e-5 over seventy echoes).
/// </summary>
[<Fact>]
let ``each comb of the reverberation falls sixty decibels in the decay length`` () =
    let impulse = Patch.sampleSource (Clip.ofSamples 48000 [| 1.0f |])
    let decay = whole stored.DecayLength

    for delay in stored.CombDelays do
        let samples = whole delay
        let echoes = int (Math.Round(float decay / float samples))
        let response = renderedIn (int64 (echoes * samples + 1)) 4096 (impulse |> Echo.echo delay (float (Reverberation.combGain stored.DecayLength delay)))
        let level = 20.0 * Math.Log10(float response[echoes * samples])
        let expected = -60.0 * float (echoes * samples) / float decay
        Assert.InRange(level - expected, -0.01, 0.01)

/// <summary>
/// Checks the plucked tone through the reverberation as a whole render: the pluck of 18.2 with the reverberation gives the stored samples and hash at block lengths around the shortest delay.
/// </summary>
[<Fact>]
let ``a plucked tone through the reverberation renders the stored plucked-reverb`` () =
    let pluck =
        Synth.sine (Synth.hertz 480.0)
        |> Synth.modulateOperator (Synth.hertz 240.0) (float (BitConverter.Int32BitsToSingle 0x3EA2F983))
        |> Synth.envelope
            [ Synth.exponential 0.0 (float 12000 / 48000.0) 1.0 -9.0
              Synth.straight (float 12000 / 48000.0) (float 13000 / 48000.0) 0.001953125 0.0 ]

    let patch = pluck |> Reverberation.schroeder stored

    for block in [ 1; 81; 82; 83; 1000; 7919; 72000 ] do
        let made = renderedIn 72000L block patch
        Assert.True((bitsOf (storedRender "plucked-reverb") = bitsOf made), $"block {block}")
        Assert.Equal(storedHash "plucked-reverb", hashOf made)
