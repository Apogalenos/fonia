module Fonia.Device.Tests.AdmissionLoopTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.AdmissionSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

let private total = 32000

/// <summary>
/// The piece given whole to an engine that holds every definition from the start, rendered in blocks of one size.
/// </summary>
/// <param name="block">The block size.</param>
/// <returns>The run.</returns>
let private whole block =
    let engine = Engine.enter (piece ()) (engineHolding (compiled ()))

    match Lent.make block 24 engine with
    | Error refused -> failwith $"the buffers were refused: %A{refused}"
    | Ok lent -> drive block total (fun _ -> []) lent engine

/// <summary>
/// The piece split at an event: the first events and the definitions they need are there at the start; the rest of the events and the other definitions arrive together at a turn.
/// </summary>
/// <param name="block">The block size.</param>
/// <param name="cut">How many events are in the first half.</param>
/// <param name="turn">The number of the turn the second half arrives at.</param>
/// <param name="admissionFirst">Whether the admission comes before the events in the mailbox or after them.</param>
/// <returns>The run.</returns>
let private split block cut turn admissionFirst =
    let first, second = piece () |> List.splitAt cut
    let needed = neededBy first
    let engine = Engine.enter first (engineHolding (definitionsOfKeys needed))

    let arrivals =
        match definitionsBesides needed with
        | [] -> [ Events second ]
        | rest when admissionFirst -> [ Admit(admissionOf block rest); Events second ]
        | rest -> [ Events second; Admit(admissionOf block rest) ]

    match Lent.make block 24 engine with
    | Error refused -> failwith $"the buffers were refused: %A{refused}"
    | Ok lent -> drive block total (fun number -> if number = turn then arrivals else []) lent engine

/// <summary>
/// The turns a second half may arrive at for an event that is cut before: the first turn, the one before the turn that renders the event's sample, and that turn itself.
/// </summary>
/// <param name="block">The block size.</param>
/// <param name="cut">The index of the first event of the second half.</param>
/// <returns>The turn numbers, none twice.</returns>
let private turnsFor block cut =
    let events = piece ()

    match cut >= List.length events with
    | true -> [ 0 ]
    | false ->
        let latest = int (events[cut].At / 1L<sample>) / block
        [ 0; max 0 (latest - 1); latest ] |> List.distinct

/// <summary>
/// The entries a run applied or refused, without the admissions.
/// </summary>
/// <param name="run">The run.</param>
/// <returns>The entries.</returns>
let private withoutAdmissions run =
    run.RunEntries |> List.filter (isAdmission >> not)

/// <summary>
/// A piece whose definitions and events are admitted in two halves renders the same samples, bit for bit, and records the same events, as the piece given whole, at every cut between its events (the first, between two at one sample, in the middle of a note, the last, and none left for the second half), at every turn the second half may arrive at, in either order of the mailbox, and at two block sizes.
/// </summary>
/// <param name="block">The block size.</param>
[<Theory>]
[<InlineData(7)>]
[<InlineData(128)>]
let ``a piece admitted in two halves renders the bits of the piece given whole at every cut`` block =
    let reference = whole block
    let events = piece ()

    let splits =
        [ for cut in 0 .. List.length events do
              for turn in turnsFor block cut do
                  for admissionFirst in [ true; false ] -> cut, turn, admissionFirst ]

    for cut, turn, admissionFirst in splits do
        let made = split block cut turn admissionFirst
        sameSamples reference.RunSamples made.RunSamples
        same reference.RunEntries (withoutAdmissions made)

    Assert.True(List.length splits >= 2 * (List.length events + 1), $"only {List.length splits} splits were made")

/// <summary>
/// The reference render is not silent, so the comparison above compares sound.
/// </summary>
[<Fact>]
let ``the piece given whole is not silent`` () =
    let reference = whole 128
    Assert.True(reference.RunSamples |> Array.exists (fun sample -> sample <> 0.0f))
    same 13 (reference.RunEntries |> List.filter (isAdmission >> not) |> List.length)

/// <summary>
/// An empty admission, a key twice in one and a plan compiled for another rate are refused where the admission is made, with a typed fault.
/// </summary>
[<Fact>]
let ``an admission that cannot be made is refused with a typed fault`` () =
    let rate = SampleRate.create 48000 |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let one = definitionsOfKeys [ keyOf 1L 1 ]

    same true (match Admission.make rate 128 [] with | Error AdmitsNothing -> true | _ -> false)
    same true (match Admission.make rate 128 (one @ one) with | Error(NotAdmitted(HeldAlready key)) -> key = keyOf 1L 1 | _ -> false)

    let other =
        match Fonia.Engine.Score.definitions 44100 [ Fonia.Engine.Score.definition 9 1 0.01 (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0)) ] with
        | Ok made -> Definitions.toList made
        | Error faults -> failwith $"%A{faults}"

    same true (match Admission.make rate 128 other with | Error(NotAdmitted(AdmitRateDiffers key)) -> key = keyOf 9L 1 | _ -> false)

/// <summary>
/// An admission of a key the engine holds is refused as a whole: the engine is as it was, and the journal says which key.
/// </summary>
[<Fact>]
let ``an admission of a key already held is refused whole and journalled`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])

    let lent =
        match Lent.make 128 4 engine with
        | Ok made -> made
        | Error refused -> failwith $"%A{refused}"

    let both = admissionOf 128 (definitionsOfKeys [ keyOf 2L 1; keyOf 1L 1 ])
    let struct (after, _, entries) = RenderLoop.arrive [ Admit both ] engine lent

    same [ AdmissionRefused(keyOf 1L 1) ] entries
    same (Engine.definitionKeys engine) (Engine.definitionKeys after)
    same None (Engine.current (DefinitionId 2L) after)

/// <summary>
/// Two admissions in one arrival, the second of a key the first has taken, are applied in order: the first is made and the second refused.
/// </summary>
[<Fact>]
let ``admissions are applied in the order they were posted`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])

    let lent =
        match Lent.make 128 4 engine with
        | Ok made -> made
        | Error refused -> failwith $"%A{refused}"

    let admission = admissionOf 128 (definitionsOfKeys [ keyOf 2L 1 ])
    let struct (after, _, entries) = RenderLoop.arrive [ Admit admission; Events [ ev 0L 1L (Score.start 2 1 []) ]; Admit admission ] engine lent

    same [ Admitted [ keyOf 2L 1 ]; AdmissionRefused(keyOf 2L 1) ] entries
    same [ keyOf 1L 1; keyOf 2L 1 ] (Engine.definitionKeys after)
    same 1 (Pending.count (Engine.pending after))

/// <summary>
/// A start whose definition has not arrived is refused as unknown where it is applied, as before; the same start sent after the admission finds it.
/// </summary>
[<Fact>]
let ``a start finds its definition when it is applied`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])
    let admission = admissionOf 128 (definitionsOfKeys [ keyOf 2L 1 ])
    let early = [ ev 10L 1L (Score.start 2 7 []) ]
    let late = [ ev 400L 2L (Score.start 2 8 []) ]

    let lent =
        match Lent.make 128 4 engine with
        | Ok made -> made
        | Error refused -> failwith $"%A{refused}"

    let run =
        drive 128 640 (fun turn ->
            match turn with
            | 0 -> [ Events early ]
            | 2 -> [ Admit admission; Events late ]
            | _ -> []) lent engine

    same [ Reason.UnknownDefinition ] (run.RunEntries |> List.choose (function Refused(_, reason) -> Some reason | _ -> None))
    same 1 (run.RunEntries |> List.filter (function Applied _ -> true | _ -> false) |> List.length)
    same 0 (Pending.count (Engine.pending run.RunEnded))

/// <summary>
/// An identity the engine did not hold starts with the lowest version of those admitted for it, as one made with them does; an identity it held keeps its version.
/// </summary>
[<Fact>]
let ``an admitted identity starts with its lowest version and a held one keeps its own`` () =
    let none = engineHolding []
    let both = Engine.admit (definitionsOfKeys [ keyOf 4L 2; keyOf 4L 1 ]) none
    same (Ok(Some(keyOf 4L 1))) (both |> Result.map (Engine.current (DefinitionId 4L)))

    let laterFirst = Engine.admit (definitionsOfKeys [ keyOf 4L 2 ]) none |> Result.bind (Engine.admit (definitionsOfKeys [ keyOf 4L 1 ]))
    same (Ok(Some(keyOf 4L 2))) (laterFirst |> Result.map (Engine.current (DefinitionId 4L)))

/// <summary>
/// What a stopped player had left in its mailbox is applied in order to the engine the render thread ended with.
/// </summary>
[<Fact>]
let ``what was left at a stop is applied in order`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])
    let admission = admissionOf 128 (definitionsOfKeys [ keyOf 2L 1 ])
    let struct (settled, entries) = RenderLoop.settle [ Events [ ev 5L 1L (Score.start 2 1 []) ]; Admit admission ] engine

    same [ Admitted [ keyOf 2L 1 ] ] entries
    same 1 (Pending.count (Engine.pending settled))
    same [ keyOf 1L 1; keyOf 2L 1 ] (Engine.definitionKeys settled)
