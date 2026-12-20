module Fonia.Phrase.Tests.Support

open System
open Xunit
open Fonia.Engine
open Fonia

module Old = Fonia.Engine.Score

/// <summary>
/// Fails the test when two values differ, saying both.
/// </summary>
/// <param name="expected">The value written by hand or read from a stored reference.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let rate = 48000<Hz>

let bell = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck

let organ =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.8)
    |> Synth.envelope Envelope.pad

let plain = Synth.saw Port.pitch

/// <summary>
/// A phrase compiled at the tests' rate, known to be valid.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The compiled score.</returns>
let compiledOf phrase =
    match Score.compile rate phrase with
    | Ok compiled -> compiled
    | Error faults -> failwithf "a valid phrase was refused: %A" faults

/// <summary>
/// The events of a phrase compiled at the tests' rate, known to be valid.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The timestamped events.</returns>
let eventsOf phrase = (compiledOf phrase).Events

/// <summary>
/// A definition written by hand with the older vocabulary, from a sound compiled at a tempo.
/// </summary>
/// <param name="number">The identity of the definition.</param>
/// <param name="release">The seconds the release fades over, written as a literal by the test.</param>
/// <param name="tempo">The beats a minute the sound is compiled at.</param>
/// <param name="sound">The sound.</param>
/// <returns>The written definition, version one.</returns>
let writtenBy number release tempo sound =
    match Sound.toPatchAt tempo sound with
    | Ok patch -> Old.definition number 1 release patch
    | Error faults -> failwithf "a valid sound was refused: %A" faults

/// <summary>
/// A start event written by hand with the older vocabulary, at a sample.
/// </summary>
/// <param name="sample">The sample.</param>
/// <param name="definition">The identity of the definition.</param>
/// <param name="instance">The identity of the instance.</param>
/// <param name="arguments">The parameter names with their values.</param>
/// <returns>The timed event.</returns>
let startedAt sample definition instance arguments =
    Old.at (sample * 1L<Fonia.Primitives.sample>) (Old.start definition instance arguments)

/// <summary>
/// A release event written by hand with the older vocabulary, at a sample.
/// </summary>
/// <param name="sample">The sample.</param>
/// <param name="instance">The identity of the instance.</param>
/// <returns>The timed event.</returns>
let releasedAt sample instance =
    Old.at (sample * 1L<Fonia.Primitives.sample>) (Old.release instance)

/// <summary>
/// The definition number and the instance number of every start among timed events, in the order of the list.
/// </summary>
/// <param name="events">The timed events.</param>
/// <returns>One pair for each start.</returns>
let startsOf events =
    events
    |> List.choose (fun { What = what } ->
        match what with
        | Fonia.Engine.Direct(Fonia.Engine.StartInstance(Fonia.Engine.DefinitionId definition, Fonia.Engine.InstanceId instance, _)) ->
            Some(definition, instance)
        | Fonia.Engine.Direct _
        | Fonia.Engine.RampOver _
        | Fonia.Engine.PlacedStart _
        | Fonia.Engine.PlaceMove _
        | Fonia.Engine.PlaceGlide _ -> None)

/// <summary>
/// The sample and the instance number of every release among timed events, in the order of the list.
/// </summary>
/// <param name="events">The timed events.</param>
/// <returns>One pair for each release; a release not on the clock is none.</returns>
let releasesOf events =
    events
    |> List.choose (fun { When = moment; What = what } ->
        match moment, what with
        | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.ReleaseInstance(Fonia.Engine.InstanceId instance)) ->
            Some(at / 1L<Fonia.Primitives.sample>, instance)
        | Fonia.Engine.OnClock _, Fonia.Engine.Direct _
        | Fonia.Engine.OnClock _, Fonia.Engine.RampOver _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlacedStart _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceMove _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceGlide _
        | Fonia.Engine.InSeconds _, _ -> None)

/// <summary>
/// The numbers of the definitions a compiled score declares, in the order of its list.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The identity numbers.</returns>
let definitionNumbers compiled =
    compiled.Sounds
    |> List.map (fun { WrittenKey = { Id = DefinitionId id } } -> id)
