module Fonia.Engine.Tests.BusSupport

open System
open Xunit
open Fonia.Effects
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader

/// <summary>
/// A sounding voice with no port: a sine that rises and falls, so that what is heard is the voice and then silence.
/// </summary>
/// <param name="hertz">The pitch in hertz.</param>
/// <returns>The patch.</returns>
let voiceOf hertz =
    Synth.sine (Synth.hertz hertz)
    |> Synth.envelope [ Synth.straight 0.0 0.01 0.0 1.0; Synth.straight 0.01 0.4 1.0 0.0 ]
    |> Synth.gain 0.5

/// <summary>
/// The first effect of the tests: an echo of 0.05 seconds with a feedback of one half.
/// </summary>
/// <param name="patch">The patch it follows.</param>
/// <returns>The patch.</returns>
let echoEffect patch = patch |> Echo.echo 0.05 0.5

/// <summary>
/// The second effect: the echo and the reverberation of the frozen oracle's workload, with its six delay lines.
/// </summary>
/// <param name="patch">The patch it follows.</param>
/// <returns>The patch.</returns>
let echoverbEffect patch =
    patch |> Echo.echo 0.3 0.4 |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0)

/// <summary>
/// The third effect, which a bus feeds into another: the reverberation alone.
/// </summary>
/// <param name="patch">The patch it follows.</param>
/// <returns>The patch.</returns>
let reverbEffect patch =
    patch |> Reverberation.schroeder (Reverberation.settingsOfDecay 1.0)

let voiceId = 1
let secondVoiceId = 2
let echoedVoiceId = 3
let echoverbedVoiceId = 4
let echoBusId = 10
let echoverbBusId = 11
let reverbBusId = 12
let notAnEffectId = 13

/// <summary>
/// The definitions of the bus tests: two voices, the first voice with each effect inside its patch, and the three effects as the effects of a bus.
/// </summary>
/// <returns>The written definitions.</returns>
let written () =
    [ Score.definition voiceId 1 0.02 (voiceOf 220.0)
      Score.definition secondVoiceId 1 0.02 (voiceOf 330.0)
      Score.definition echoedVoiceId 1 0.02 (voiceOf 220.0 |> echoEffect)
      Score.definition echoverbedVoiceId 1 0.02 (voiceOf 220.0 |> echoverbEffect)
      Score.definition echoBusId 1 0.02 (Synth.busInput |> echoEffect)
      Score.definition echoverbBusId 1 0.02 (Synth.busInput |> echoverbEffect)
      Score.definition reverbBusId 1 0.02 (Synth.busInput |> reverbEffect)
      Score.definition notAnEffectId 1 0.02 (Synth.busInput |> Synth.mix (Patch.parameterPort "bus-two" AudioInput 0.0f)) ]

/// <summary>
/// An engine of the bus tests' definitions with room for buses, which must be made.
/// </summary>
/// <param name="delivery">What it delivers.</param>
/// <param name="voices">How many instances may sound.</param>
/// <param name="buses">How many buses may exist.</param>
/// <returns>The engine at sample zero.</returns>
let busEngineOf delivery voices buses =
    let made = Score.definitions 48000 (written ()) |> Result.defaultWith (fun faults -> failwith $"the definitions of the bus tests did not compile: %A{faults}")

    Engine.createDelivering delivery 48000 voices 0.01 made
    |> Result.defaultWith (fun refused -> failwith $"the engine of the bus tests was refused: %A{refused}")
    |> Engine.withBusCapacity buses
    |> Result.defaultWith (fun refused -> failwith $"the buses of the bus tests were refused: %A{refused}")

/// <summary>
/// The buffers lent to the calls of a bus test, which must be made.
/// </summary>
/// <param name="length">The longest call.</param>
/// <param name="engine">The engine.</param>
/// <returns>The buffers.</returns>
let lentOf length engine =
    Lent.make length 24 engine |> Result.defaultWith (fun refused -> failwith $"the buffers of the bus tests were refused: %A{refused}")

/// <summary>
/// Plays events against an engine, all delivered first, in calls of one length and a last call for the rest.
/// </summary>
/// <param name="engine">The engine at sample zero.</param>
/// <param name="events">The scheduled events.</param>
/// <param name="callLength">The length of each call but the last.</param>
/// <param name="total">The samples to render.</param>
/// <returns>The samples, the entries, and the engine at the end.</returns>
let playedIn engine events callLength total =
    let lent = lentOf callLength engine

    let lengths =
        [ for first in 0..callLength .. total - 1 -> min callLength (total - first) ]

    let played = play lent engine (deliveredFirst events lengths)
    played.Heard, played.Recorded, played.Ended

/// <summary>
/// Schedules written events at the engine's rate, which must be valid.
/// </summary>
/// <param name="written">The written events.</param>
/// <returns>The scheduled events.</returns>
let scheduled written =
    Score.schedule (Engine.rate (busEngineOf MixedOnly 1 0)) written |> Result.defaultWith (fun refused -> failwith $"the events of the bus test were refused: %A{refused}")

/// <summary>
/// The sample at which the events of a start and a route of an instance are written: both at the same sample, so that the instance never sounds in the main mix.
/// </summary>
/// <param name="at">The sample.</param>
/// <param name="definition">The definition.</param>
/// <param name="instance">The instance.</param>
/// <param name="bus">The bus the instance is routed to.</param>
/// <returns>The two written events.</returns>
let startedInto at definition instance bus =
    [ Score.at (at * 1L<sample>) (Score.start definition instance [])
      Score.at (at * 1L<sample>) (Score.routeTo instance (Bus(BusName bus))) ]

/// <summary>
/// The events that declare a bus to the main mix at sample zero.
/// </summary>
/// <param name="bus">The bus's name.</param>
/// <param name="effect">The identity of its effect's definition.</param>
/// <returns>The written event.</returns>
let declared bus effect =
    Score.at 0L<sample> (Score.declareBus bus effect Main)

/// <summary>
/// What an offline render of a patch gives: the first output, over a number of samples, in blocks of 4096.
/// </summary>
/// <param name="length">The samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The samples.</returns>
let offline length patch = Fonia.Render.Tests.RenderSupport.renderedAtRate 48000 length patch

/// <summary>
/// The index of the first difference between two blocks of samples, bit for bit.
/// </summary>
/// <param name="expected">The block the test wrote by hand or from the oracle.</param>
/// <param name="actual">The block the engine gave.</param>
/// <returns>Nothing when the two are the same bits; otherwise the index, the expected bits and the actual bits.</returns>
let firstDifference expected actual =
    match Array.length expected = Array.length actual with
    | false -> Some(-1, uint32 (Array.length expected), uint32 (Array.length actual))
    | true ->
        Array.zip (patternsOf expected) (patternsOf actual)
        |> Array.indexed
        |> Array.tryFind (fun (_, (wanted, got)) -> wanted <> got)
        |> Option.map (fun (index, (wanted, got)) -> index, wanted, got)

/// <summary>
/// Fails the test, naming the first sample at which two blocks differ, when they are not the same bits.
/// </summary>
/// <param name="what">What was compared.</param>
/// <param name="expected">The block that is wanted.</param>
/// <param name="actual">The block the engine gave.</param>
let sameBits what expected actual =
    match firstDifference expected actual with
    | None -> ()
    | Some(index, wanted, got) -> Assert.Fail $"{what}: the first difference is at sample {index}, expected 0x{wanted:x8}, got 0x{got:x8}"


/// <summary>
/// The tone of the specification's definitions, written with the surface, with its pitch port, its rise and its end in samples.
/// </summary>
/// <param name="pitch">The default pitch in hertz.</param>
/// <param name="rise">The samples of the rise.</param>
/// <param name="ending">The sample the envelope ends at.</param>
/// <returns>The patch.</returns>
let private toneOf pitch rise ending =
    Synth.sineAt (Synth.parameter "pitch" Frequency pitch)
    |> Synth.envelope [ Synth.straight 0.0 (float rise / 48000.0) 0.0 1.0; Synth.straight (float rise / 48000.0) (float ending / 48000.0) 1.0 0.0 ]
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// The definitions the stored scores of the buses name, as the reference of section 13 writes them: 1 the tone, 2 the second tone, 4 the voice and 5 the effect of a bus, an echo of 2000 samples with a feedback of one half.
/// </summary>
/// <returns>The written definitions.</returns>
let writtenStored () =
    [ Score.definition 1 1 0.05 (toneOf 440.0 240 24000)
      Score.definition 2 1 0.025 (toneOf 660.0 120 6000)
      Score.definition 4 1 0.02 Fonia.Engine.Tests.ReadmeScore.voice
      Score.definition 5 1 0.02 (Synth.busInput |> Echo.echo (float 2000 / 48000.0) 0.5) ]

/// <summary>
/// The engine a stored bus script is played on, with the buffers for its longest call.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The engine at sample zero and the buffers.</returns>
let engineForBusScript script =
    let made = Score.definitions 48000 (writtenStored ()) |> Result.defaultWith (fun faults -> failwith $"%A{faults}")

    let engine =
        Engine.createDelivering script.ScriptDelivery 48000 script.ScriptCapacity (ScoreSupport.secondsAt48000 (int (script.ScriptFade / 1L<sample>))) made
        |> Result.defaultWith (fun refused -> failwith $"%A{refused}")
        |> Engine.withBusCapacity script.ScriptBuses
        |> Result.defaultWith (fun refused -> failwith $"%A{refused}")

    engine, lentOf (totalOf script) engine
