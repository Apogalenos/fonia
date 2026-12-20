[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.AdvanceAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Engine
open Fonia.Primitives
open Fonia.Place
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// An engine with some instances sounding, advanced to a sample.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="instances">How many instances.</param>
/// <returns>The engine.</returns>
let private soundingEngine lent instances =
    let engine = engineOf 8 480
    let output = Array.zeroCreate<float32> 10
    let events = [ for number in 1 .. instances -> ev 0L (int64 number) (Score.start 1 number [ "pitch", 220.0 + float number ]) ]
    calledOnce lent output 0 10 (Engine.enter events engine) |> fst

/// <summary>
/// What a call allocates depends on the number of instances and on the number of inner blocks of 128 samples, never on the number of samples: lengths with the same number of inner blocks allocate the same bytes, and each further inner block costs nothing for an instance that has no delay line: its step is written in place into the one state its call makes (P9.S02; before it each further inner block cost 104 bytes for each instance).
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a call allocates by the instances and the inner blocks and nothing per sample`` () =
    let engine = engineOf 8 480
    let lent = lentFor 4000 engine
    let output = Array.zeroCreate<float32> 4000

    for instances in [ 0; 1; 2; 3; 4 ] do
        let sounding = soundingEngine lent instances
        let bytesFor count = bytesOf (fun () -> calledOnce lent output 0 count sounding |> ignore)

        same (bytesFor 1) (bytesFor 128)
        same (bytesFor 129) (bytesFor 256)
        same (bytesFor 1000) (bytesFor 1024)
        same 0L (bytesFor 129 - bytesFor 128)
        same 0L (bytesFor 1000 - bytesFor 128)
        same 0L (bytesFor 4000 - bytesFor 128)

/// <summary>
/// A call with no instance and no event allocates the bytes of the call's own values alone: 1024 bytes since P16.S01, whatever the length (1160 before: a cut with nothing due made the partition's pair, its two lists and the grouping of the events applied, 136 bytes that a cut with nothing due no longer makes). Of these the test's tuple is 32 and the call's own 1128: the 1072 of before the engine published voices, and 56 more counted from the source, a segment that holds the store it publishes to (a struct option of 16 bytes), two copies of the record of what the call has made, which holds the ranges begun (16 bytes each), and the closure of a stretch, which holds the pass (8 bytes).
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a call of an empty engine allocates a fixed number of bytes`` () =
    let engine = engineOf 8 480
    let lent = lentFor 4000 engine
    let output = Array.zeroCreate<float32> 4000

    for count in [ 1; 4000 ] do
        same 1024L (bytesOf (fun () -> calledOnce lent output 0 count engine |> ignore))

/// <summary>
/// An engine that delivers voices with instances sounding, each given a place or none, advanced to a sample.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine.</param>
/// <param name="placed">Whether the instances start at a place.</param>
/// <param name="instances">How many instances.</param>
/// <returns>The engine.</returns>
let private soundingVoices lent engine placed instances =
    let output = Array.zeroCreate<float32> 10

    let pointOf number =
        match Point.create (0.25 * float (number % 4)) 0.0 (-1.0 - float number) with
        | Ok made -> made
        | Error fault -> failwith $"the point of the test was refused: %A{fault}"

    let startOf number =
        let arguments = Map.ofList [ ParameterName "pitch", 220.0f + float32 number ]

        match placed with
        | true -> StartPlaced(DefinitionId 1L, InstanceId(int64 number), arguments, pointOf number)
        | false -> StartInstance(DefinitionId 1L, InstanceId(int64 number), arguments)

    let events = [ for number in 1 .. instances -> ev 0L (int64 number) (startOf number) ]
    calledOnce lent output 0 10 (Engine.enter events engine) |> fst

/// <summary>
/// A call of an engine that delivers voices with no instance allocates exactly 256 bytes more than a call of a mixed-only engine; with instances it allocates the same extra for every number of samples, and the same bytes whether the instances are placed or not: going through the call without rendering it, which refuses a call for blocks, is what the extra is, and publishing the voices, the bed and the headers of the stores allocates nothing.
/// </summary>
/// <remarks>
/// Counted from the source for the empty engine: the record of what the call has made (16 + three references + the 16 bytes of the ranges: 56), the closure of the stretch (the pass, the engine, the buffers and the call: 48), the closure of the bind in the stretch (the pass, the buffers, the call and the stretch: 48), the record again with the table and the ranges the stretch made (56), the closure of the filter of the removal samples (it holds the cursor: 24), and the function value of `min` that the fold takes (24): 256. Each instance adds what the table's list of instances and the list of removal samples allocate for it, which is a lookup in the map of identities and so grows with the map's depth: it is measured here, equal for every count of samples, not counted. The project sets TieredCompilation to false (PITFALLS T-022): under the default tiering the optimiser may keep some of these objects on the stack, so the engine allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a call of an engine that delivers voices allocates the planning of it and nothing for publishing`` () =
    let voices = engineForScript (read keyOfLabel "placed-chord")
    let mono = engineOf 8 480
    let lent = lentFor 4000 voices
    let monoLent = lentFor 4000 mono
    let output = Array.zeroCreate<float32> 4000
    let monoOutput = Array.zeroCreate<float32> 4000

    let advanced engine count = Advance.advance lent count (Memory<float32>(output)) engine |> ignore

    let monoAdvanced engine count = Advance.advance monoLent count (Memory<float32>(monoOutput)) engine |> ignore

    same 256L (bytesOf (fun () -> advanced voices 4000) - bytesOf (fun () -> monoAdvanced mono 4000))

    for instances in [ 0; 1; 2; 3; 4 ] do
        let plain = soundingVoices lent voices false instances
        let placed = soundingVoices lent voices true instances
        let monoSounding = soundingEngine monoLent instances

        let extraAt count =
            bytesOf (fun () -> advanced plain count) - bytesOf (fun () -> monoAdvanced monoSounding count)

        for count in [ 1; 128; 129; 1000; 4000 ] do
            same (extraAt 1) (extraAt count)
            same (bytesOf (fun () -> advanced plain count)) (bytesOf (fun () -> advanced placed count))

/// <summary>
/// Going through a call to count its ranges allocates the same for any number of samples; for an engine that delivers only the mix it allocates nothing (the render loop asks it at every turn).
/// </summary>
[<Fact>]
let ``asking how long a call fits allocates nothing per sample`` () =
    let voices = engineForScript (read keyOfLabel "placed-chord")
    let lent = lentFor 4000 voices
    let mono = engineOf 8 480
    let monoLent = lentFor 4000 mono

    for instances in [ 0; 1; 2; 3; 4 ] do
        let sounding = soundingVoices lent voices true instances
        let bytesFor count = bytesOf (fun () -> Advance.framesWithin lent sounding count |> ignore)
        same (bytesFor 1) (bytesFor 4000)
        same (bytesFor 128) (bytesFor 1000)

    same 0L (bytesOf (fun () -> Advance.framesWithin monoLent mono 4000 |> ignore))

/// <summary>
/// Publishing allocates nothing for a block: a call of seven ranges (three releases and their removals) allocates the same bytes whether its three instances are placed or not.
/// </summary>
[<Fact>]
let ``publishing the voices of the ranges of a call allocates nothing`` () =
    let voices = engineForScript (read keyOfLabel "placed-chord")
    let lent = lentFor 12000 voices
    let output = Array.zeroCreate<float32> 12000

    let releases =
        [ ev 1000L 10L (ReleaseInstance(InstanceId 1L))
          ev 2000L 11L (ReleaseInstance(InstanceId 2L))
          ev 3000L 12L (ReleaseInstance(InstanceId 3L)) ]

    let bytesFor placed =
        let engine = Engine.enter releases (soundingVoices lent voices placed 3)
        bytesOf (fun () -> Advance.advance lent 12000 (Memory<float32>(output)) engine |> ignore)

    same (bytesFor false) (bytesFor true)
