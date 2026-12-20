[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.BusAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// An engine with a number of buses declared in a chain, each delivering to the one before, and a number of voices routed to the last, advanced to a sample.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="buses">How many buses.</param>
/// <param name="voices">How many voices, each routed to the latest bus.</param>
/// <returns>The engine.</returns>
let private playing lent buses voices =
    let engine = busEngineOf MixedOnly 8 4

    let declare number =
        let output =
            match number with
            | 0 -> Main
            | earlier -> Bus(BusName $"b{earlier - 1}")

        Score.at 0L<sample> (Score.declareBus $"b{number}" echoBusId output)

    let routes =
        [ for number in 1..voices do
              Score.at 0L<sample> (Score.start voiceId number [])
              Score.at 0L<sample> (Score.routeTo number (Bus(BusName $"b{buses - 1}"))) ]

    let output = Array.zeroCreate<float32> 10
    let events = scheduled ([ for number in 0 .. buses - 1 -> declare number ] @ routes)
    calledOnce lent output 0 10 (Engine.enter events engine) |> fst

/// <summary>
/// An engine with some instances of the first effect played as voices, advanced to a sample: the same plan, with the same delay lines, as the buses of the other engines have.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="count">How many instances.</param>
/// <returns>The engine.</returns>
let private asInstances lent count =
    let engine = busEngineOf MixedOnly 8 4
    let output = Array.zeroCreate<float32> 10
    let events = scheduled [ for number in 1..count -> Score.at 0L<sample> (Score.start echoBusId number []) ]
    calledOnce lent output 0 10 (Engine.enter events engine) |> fst

let private lengths = [ 1; 128; 129; 256; 1000; 4000 ]

/// <summary>
/// The bytes a call of each length allocates, for an engine.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine.</param>
/// <returns>The bytes for each length, in the order of the lengths.</returns>
let private figures lent engine =
    let output = Array.zeroCreate<float32> 4000
    [ for count in lengths -> bytesOf (fun () -> calledOnce lent output 0 count engine |> ignore) ]

/// <summary>
/// An engine that has room for buses and none declared allocates, in a call, exactly what an engine with no room for them does.
/// </summary>
/// <remarks>
/// The figure of the older test of the empty engine: 1024 bytes since P16.S01 (1160 before; see that test), whatever the length. The engine's one field for the version of each definition and the buses is the same record as before.
/// </remarks>
[<Fact>]
let ``an engine with room for buses and none declared allocates what an engine without them does`` () =
    let engine = engineOf 8 480
    let withRoom = Engine.withBusCapacity 3 engine |> Result.defaultWith (fun refused -> failwith $"%A{refused}")
    let output = Array.zeroCreate<float32> 4000
    let plain = lentFor 4000 engine
    let roomy = lentFor 4000 withRoom

    for count in [ 1; 4000 ] do
        same 1024L (bytesOf (fun () -> calledOnce plain output 0 count engine |> ignore))
        same 1024L (bytesOf (fun () -> calledOnce roomy output 0 count withRoom |> ignore))

/// <summary>
/// A call over buses allocates for each bus what the same effect allocates as an instance, beyond a fixed difference, and nothing for the buses themselves by the sample or by the inner block: the bytes of a call of any length, less the bytes of a call of one sample, are those of the instances of the same plan.
/// </summary>
/// <remarks>
/// The effect has a delay line, whose ring is made again by each call at a size that grows with the call; that cost is the effect's, the same for an instance and for a bus, and it is what the subtraction cancels. The measure is the bytes the thread allocates, with tiered compilation off (PITFALLS T-022). The count of the bytes of a bus's own bookkeeping, not derived from the source line by line, is in the next test.
/// </remarks>
[<Fact>]
let ``buses allocate nothing by the sample or by the inner block beyond what the same effect allocates as an instance`` () =
    let lent = lentOf 4000 (busEngineOf MixedOnly 8 4)

    for buses in [ 1; 2; 3 ] do
        let onBuses = figures lent (playing lent buses 0)
        let onInstances = figures lent (asInstances lent buses)
        let growth figures = figures |> List.map (fun bytes -> bytes - List.head figures)
        same (growth onInstances) (growth onBuses)

/// <summary>
/// The bytes a call of one sample allocates with one, two and three buses and with voices routed to the first, are the figures measured, each the figure of the same plan as an instance less the bookkeeping a bus does not have.
/// </summary>
/// <remarks>
/// Measured, with tiered compilation off and nothing else claimed (the figures of one, two and three buses and those of the instances are 136 bytes lower since P16.S01, the cut that has nothing due): one bus costs 248 bytes less than one instance of its definition in a call of any length, and the bookkeeping of the buses is the same for every length.
/// </remarks>
[<Fact>]
let ``the bytes of a call over buses are the figures measured`` () =
    let lent = lentOf 4000 (busEngineOf MixedOnly 8 4)
    let first engine = List.head (figures lent engine)

    same [ 1576L; 2112L; 2616L ] [ for buses in [ 1; 2; 3 ] -> first (playing lent buses 0) ]
    same [ 1824L; 2928L; 4040L ] [ for instances in [ 1; 2; 3 ] -> first (asInstances lent instances) ]
    same [ 2192L; 3112L; 2728L ] [ first (playing lent 1 1); first (playing lent 1 2); first (playing lent 2 1) ]
