module Fonia.Engine.Tests.BusRefusalTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Synth
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// Plays events in one call of 3000 samples and gives the reasons of the refusals, in the order of the journal.
/// </summary>
/// <param name="delivery">What the engine delivers.</param>
/// <param name="buses">How many buses the engine may have.</param>
/// <param name="written">The written events.</param>
/// <returns>The sequence number of each refused event and its reason.</returns>
let private refusalsOf delivery buses written =
    let engine = busEngineOf delivery 4 buses
    let _, entries, _ = playedIn engine (scheduled written) 3000 3000

    entries
    |> List.choose (function
        | Refused(landed, reason) -> Some(landed.Effective.Sequence, reason)
        | Applied _ -> None
        | Stole _ -> None
        | Admitted _ -> None
        | AdmissionRefused _ -> None
        | Withdrew(_, _) -> None)

/// <summary>
/// The events of a written list at one sample each, in order.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>The written events, event k at sample 10 k.</returns>
let private spaced events =
    events |> List.mapi (fun index event -> Score.at (int64 (10 * index) * 1L<sample>) event)

/// <summary>
/// The destination that is the bus of a name.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The destination.</returns>
let private onto name = Bus(BusName name)

/// <summary>
/// A bus whose effect is a definition the engine does not have is refused as an unknown definition, and nothing changes.
/// </summary>
[<Fact>]
let ``a bus of a definition that does not exist is refused as unknown`` () =
    same [ 1L, Reason.UnknownDefinition ] (refusalsOf MixedOnly 1 (spaced [ Score.declareBus "a" 99 Main ]))

/// <summary>
/// A definition that is not an effect with exactly one audio input and one output is refused: a voice with none, and an effect with two.
/// </summary>
[<Fact>]
let ``a definition without exactly one audio input is refused as not a bus effect`` () =
    same
        [ 1L, Reason.NotABusEffect; 2L, Reason.NotABusEffect ]
        (refusalsOf MixedOnly 1 (spaced [ Score.declareBus "a" voiceId Main; Score.declareBus "b" notAnEffectId Main ]))

/// <summary>
/// A second bus of a name is refused whether the first is open or closing.
/// </summary>
[<Fact>]
let ``a second bus of the same name is refused as a duplicate`` () =
    same
        [ 2L, Reason.DuplicateBus; 4L, Reason.DuplicateBus ]
        (refusalsOf
            MixedOnly
            2
            (spaced [ Score.declareBus "a" echoBusId Main; Score.declareBus "a" echoBusId Main; Score.removeBus "a"; Score.declareBus "a" echoBusId Main ]))

/// <summary>
/// An output that is not a bus declared before, the bus itself included, is refused as unknown: a cycle cannot be written.
/// </summary>
[<Fact>]
let ``a bus that delivers to itself or to a bus not yet declared is refused as unknown`` () =
    same
        [ 1L, Reason.UnknownBus; 2L, Reason.UnknownBus ]
        (refusalsOf
            MixedOnly
            3
            (spaced [ Score.declareBus "a" echoBusId (onto "a"); Score.declareBus "a" echoBusId (onto "b"); Score.declareBus "b" echoBusId Main ]))

/// <summary>
/// A bus that delivers to a bus that is closing is refused as not sounding.
/// </summary>
[<Fact>]
let ``a bus that delivers to a closing bus is refused as not sounding`` () =
    same
        [ 3L, Reason.BusNotSounding ]
        (refusalsOf
            MixedOnly
            2
            (spaced [ Score.declareBus "a" echoBusId Main; Score.removeBus "a"; Score.declareBus "b" echoBusId (onto "a") ]))

/// <summary>
/// The number of buses is the capacity, open and closing ones counted, and an engine with no capacity has no bus.
/// </summary>
[<Fact>]
let ``a bus beyond the capacity is refused as full`` () =
    same [ 2L, Reason.BusesFull ] (refusalsOf MixedOnly 1 (spaced [ Score.declareBus "a" echoBusId Main; Score.declareBus "b" echoBusId Main ]))
    same [ 1L, Reason.BusesFull ] (refusalsOf MixedOnly 0 (spaced [ Score.declareBus "a" echoBusId Main ]))

    same
        [ 3L, Reason.BusesFull ]
        (refusalsOf MixedOnly 1 (spaced [ Score.declareBus "a" echoBusId Main; Score.removeBus "a"; Score.declareBus "b" echoBusId Main ]))

/// <summary>
/// A route of an instance the engine does not have, to a bus it does not have, or to a closing bus is refused, in that order of checking.
/// </summary>
[<Fact>]
let ``a route to nothing is refused by what is missing`` () =
    same
        [ 1L, Reason.UnknownInstance; 4L, Reason.UnknownBus; 6L, Reason.BusNotSounding ]
        (refusalsOf
            MixedOnly
            1
            (spaced
                [ Score.routeTo 7 (onto "a")
                  Score.declareBus "a" echoBusId Main
                  Score.start voiceId 1 []
                  Score.routeTo 1 (onto "zz")
                  Score.removeBus "a"
                  Score.routeTo 1 (onto "a") ]))

/// <summary>
/// An instance that has a place keeps it: routing it to a bus is refused, and routing it to the main mix is not.
/// </summary>
[<Fact>]
let ``a placed voice cannot be routed to a bus`` () =
    let place = Fonia.Place.Point.saturated 0.1 0.0 -1.0

    same
        [ 3L, Reason.RoutedPlaced ]
        (refusalsOf
            WithVoices
            1
            (spaced
                [ Score.declareBus "a" echoBusId Main
                  StartPlaced(DefinitionId(int64 voiceId), InstanceId 1L, Map.empty, place)
                  Score.routeTo 1 (onto "a")
                  Score.routeTo 1 Main ]))

/// <summary>
/// A bus that an instance or another bus delivers to cannot be removed, and the same bus can be removed when they are gone; a second removal and an unknown name are refused.
/// </summary>
[<Fact>]
let ``a bus in use cannot be removed`` () =
    same
        [ 5L, Reason.BusInUse; 6L, Reason.BusInUse; 9L, Reason.BusNotSounding; 10L, Reason.UnknownBus ]
        (refusalsOf
            MixedOnly
            2
            (spaced
                [ Score.declareBus "outer" reverbBusId Main
                  Score.declareBus "inner" echoBusId (onto "outer")
                  Score.start voiceId 1 []
                  Score.routeTo 1 (onto "inner")
                  Score.removeBus "outer"
                  Score.removeBus "inner"
                  Score.routeTo 1 Main
                  Score.removeBus "inner"
                  Score.removeBus "inner"
                  Score.removeBus "nothing" ]))

/// <summary>
/// A refused event changes nothing: the samples are those of the score without it.
/// </summary>
[<Fact>]
let ``a refused bus event leaves the samples as they would be without it`` () =
    let kept =
        [ declared "a" echoBusId ] @ startedInto 0L voiceId 1 "a"

    let refused =
        [ Score.at 500L<sample> (Score.declareBus "a" echoBusId Main)
          Score.at 600L<sample> (Score.routeTo 5 Main)
          Score.at 700L<sample> (Score.removeBus "zz")
          Score.at 800L<sample> (Score.declareBus "b" 99 Main) ]

    let without, _, _ = playedIn (busEngineOf MixedOnly 4 2) (scheduled kept) 1000 6000
    let withThem, _, _ = playedIn (busEngineOf MixedOnly 4 2) (scheduled (kept @ refused)) 1000 6000
    sameBits "the score with refused events" without withThem

/// <summary>
/// No event can set, ramp or send a flow to the audio input of an effect played as a voice, and a start cannot give it an argument.
/// </summary>
[<Fact>]
let ``the audio input port cannot be driven by an event`` () =
    same
        [ 2L, Reason.NotDrivable; 3L, Reason.NotDrivable; 5L, Reason.NotDrivable ]
        (refusalsOf
            MixedOnly
            0
            (spaced
                [ Score.start echoBusId 1 []
                  Score.set 1 "bus-in" 1.0
                  Score.ramp 1 "bus-in" 1.0 100L<sample>
                  Score.start echoBusId 2 []
                  Score.start echoBusId 3 [ "bus-in", 0.5 ] ]))

/// <summary>
/// A call whose engine may have more buses than the buffers lent were made for is refused before anything is written.
/// </summary>
[<Fact>]
let ``a call with buffers lent for fewer buses than the engine may have is refused`` () =
    let engine = busEngineOf MixedOnly 4 3
    let lent = lentOf 100 (busEngineOf MixedOnly 4 1)
    let output = Array.zeroCreate<float32> 10

    match Advance.advance lent 10 (System.Memory<float32>(output)) engine with
    | Error(BusesBeyondLent(needed, held)) ->
        same 3 needed
        same 1 held
    | other -> Assert.Fail $"expected a refusal for buffers lent for too few buses, got %A{other}"
