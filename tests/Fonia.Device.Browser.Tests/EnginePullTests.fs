module Fonia.Device.Browser.Tests.EnginePullTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage
open Fonia.Device.Browser.Tests.ProtocolTests
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A stored score made ready.
/// </summary>
/// <param name="name">The score's name.</param>
/// <returns>The script, the engine with every event entered, the buffers and the length in samples.</returns>
let storedScore name =
    let script = read keyOfLabel name
    let engine = engineOf script.ScriptCapacity (int (script.ScriptFade / 1L<sample>))
    let total = totalOf script
    script, Engine.enter (delivered script) engine, lentFor total engine, total

/// <summary>
/// Plays a stored score through the pull, the pump and a worklet model and gives what the worklet put out, and the score rendered offline in one call.
/// </summary>
/// <param name="name">The score's name.</param>
/// <param name="delivery">The delivery.</param>
/// <param name="quanta">The worklet's quanta, in turn.</param>
/// <param name="ringFrames">The ring's frames.</param>
/// <returns>The samples put out, the samples rendered offline and the number of samples.</returns>
let throughBrowser name delivery quanta ringFrames =
    let _, engine, lent, total = storedScore name
    let offline = Array.zeroCreate total
    let _, _, offlineLent, _ = storedScore name
    calledOnce offlineLent offline 0 total engine |> ignore
    let pull = EnginePull.make lent 1024 engine
    let ring = shapeOf ringFrames 1
    let model = worklet ring
    let sink = sinkOver delivery model ignore
    let block = Array.zeroCreate 700

    let fill =
        fun filled frames ->
            let span = Span<float32>(filled, 0, frames)
            pull.Source.Fill span

    let rec turns write turn collected =
        match List.length collected >= total with
        | true -> collected
        | false ->
            let struct (next, _) = Pump.tick fill block ring sink write
            let quantum = List.item (turn % List.length quanta) quanta
            turns next (turn + 1) (collected @ List.ofArray (drainReal 2 model quantum))

    let heard = turns 0 0 []
    List.take total heard |> Array.ofList, offline, total

/// <summary>
/// A stored score played through the pull, the pump and the worklet equals the offline render bit for bit.
/// </summary>
[<Fact>]
let ``a stored score played through the pull, the pump and the worklet equals the offline render bit for bit`` () =
    for name in [ "chord"; "echo-release" ] do
        for delivery in [ SharedRing; Messages ] do
            for quanta in [ [ 128 ]; [ 1; 127; 129; 300 ] ] do
                let heard, offline, _ = throughBrowser name delivery quanta 5000
                same (patternsOf offline |> List.ofArray) (patternsOf heard |> List.ofArray)

/// <summary>
/// Events sent while the pull runs are applied and journalled, and the engine can be read.
/// </summary>
[<Fact>]
let ``events sent while the pull runs are applied and journalled, and the engine can be read`` () =
    let _, engine, lent, _ = storedScore "chord"
    let pull = EnginePull.make lent 256 engine
    let block = Array.zeroCreate<float32> 256
    let given = pull.Source.Fill(Span<float32>(block, 0, 256))
    same true (given > 0)
    same true (pull.Send [])
    same true (match pull.Current() with | Ok _ -> true | Error _ -> false)
    same 2 (List.length (pull.TakeJournal().Entries))
    same 0 (List.length (pull.TakeJournal().Entries))
