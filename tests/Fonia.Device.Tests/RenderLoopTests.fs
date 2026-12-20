module Fonia.Device.Tests.RenderLoopTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// Runs the pure core over a sequence of free-space figures, taken in turn and repeated, each cut to what is still to be rendered, the arrived events given at the first turn only.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="largest">The largest block.</param>
/// <param name="room">The free-space figures; at least one is above zero.</param>
/// <param name="total">The samples to render.</param>
/// <param name="arrived">The events that arrive before the first turn.</param>
/// <param name="engine">The engine at the start.</param>
/// <returns>The samples rendered, the journals of the turns joined, and the engine at the end.</returns>
let private driven lent largest room total arrived engine =
    let block = Memory<float32>(Array.zeroCreate<float32> largest)
    let samples = Array.zeroCreate<float32> total
    let figures = Array.ofList room

    let rec go turnNumber rendered entries events engine =
        match rendered >= total with
        | true -> samples, { Entries = List.rev entries |> List.concat }, engine
        | false ->
            let free = min (total - rendered) figures[turnNumber % figures.Length]

            match RenderLoop.turn lent largest block free events engine with
            | Error fault -> failwith $"a turn was refused: %A{fault}"
            | Ok made ->
                block.Span.Slice(0, made.Written).CopyTo(Span<float32>(samples, rendered, made.Written))
                go (turnNumber + 1) (rendered + made.Written) (made.Recorded.Entries :: entries) [] made.Next

    go 0 0 [] arrived engine

let private figures =
    [ [ 1 ]
      [ 7; 0; 13; 0; 0; 5 ]
      [ 128 ]
      [ 100000 ]
      [ 3; 4096; 1; 1000; 17 ]
      [ -5; 64; 0 ] ]

/// <summary>
/// A stored score through the pure core, with each set of free-space figures and two largest blocks, gives the stored samples bit for bit and the stored journal entry for entry.
/// </summary>
/// <param name="name">The score.</param>
[<Theory>]
[<InlineData("chord")>]
[<InlineData("ramps")>]
[<InlineData("steals")>]
[<InlineData("replace")>]
[<InlineData("echo-release")>]
let ``a stored score through the core gives the stored samples and journal whatever the room`` name =
    let _, engine, lent, total = storedScore name

    for largest in [ 64; 4096 ] do
        for room in figures do
            let samples, journal, _ = driven lent largest room total [] engine
            sameSamples (storedSamplesOf name) samples
            same (storedJournalOf name |> List.map byName) (linesOf journal)

/// <summary>
/// For any free-space figures, the samples the core gives concatenated are the samples one long advance gives, and so is the journal when no event is late.
/// </summary>
/// <param name="room">Free-space figures, made to hold at least one positive one.</param>
/// <param name="largestBlock">A number from which the largest block, one to 300, is made.</param>
[<Property(MaxTest = 60)>]
let ``any sequence of free-space figures gives the samples and journal of one long call`` (room: int list) (largestBlock: int) =
    let largest = 1 + (abs (largestBlock % 300))
    let figuresOf = (1 + abs (List.sum room) % 200) :: List.map (fun figure -> figure % 500) room
    let _, engine, lent, total = storedScore "steals"
    let samples, journal, _ = driven lent largest figuresOf total [] engine
    let whole = Array.zeroCreate<float32> total
    let _, recorded = calledOnce lent whole 0 total engine
    sameSamples whole samples
    same (recorded |> List.map (lineOf true)) (journal.Entries |> List.map (lineOf true))

/// <summary>
/// A turn writes the free space cut to the largest block, never more, and nothing for a free space of zero or less; the clock moves by what was written.
/// </summary>
/// <param name="free">The free space.</param>
/// <param name="largest">The largest block.</param>
[<Theory>]
[<InlineData(0, 64, 0)>]
[<InlineData(-3, 64, 0)>]
[<InlineData(1, 64, 1)>]
[<InlineData(63, 64, 63)>]
[<InlineData(64, 64, 64)>]
[<InlineData(65, 64, 64)>]
[<InlineData(100000, 64, 64)>]
[<InlineData(7, 1, 1)>]
let ``a turn writes the room cut to the largest block`` free largest expected =
    let engine, lent = emptyEngine ()
    let block = Memory<float32>(Array.zeroCreate<float32> largest)

    match RenderLoop.turn lent largest block free [] engine with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok made ->
        same expected made.Written
        same (int64 expected) (Engine.clock made.Next / 1L<sample>)
        same [] made.Recorded.Entries

/// <summary>
/// Events that arrive in a turn that renders nothing are entered and stay pending, to be applied by a later turn.
/// </summary>
[<Fact>]
let ``events that arrive when there is no room are kept for a later turn`` () =
    let engine, lent = emptyEngine ()
    let block = Memory<float32>(Array.zeroCreate<float32> 64)
    let arrived = [ ev 10L 1L (Score.start 1 1 [ "pitch", 440.0 ]) ]

    match RenderLoop.turn lent 64 block 0 arrived engine with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok idle ->
        same 1 (Pending.count (Engine.pending idle.Next))
        same [] idle.Recorded.Entries

        match RenderLoop.turn lent 64 block 64 [] idle.Next with
        | Error fault -> Assert.Fail $"refused: %A{fault}"
        | Ok later ->
            same 0 (Pending.count (Engine.pending later.Next))
            same 1 (List.length later.Recorded.Entries)

/// <summary>
/// An event for a sample already rendered takes the first sample not yet rendered, and the journal holds the sample asked for and the one it took; an event for the future takes its own.
/// </summary>
[<Fact>]
let ``a late event lands at the clock and the journal holds both samples`` () =
    let engine, lent = emptyEngine ()
    let block = Memory<float32>(Array.zeroCreate<float32> 100)

    let first =
        match RenderLoop.turn lent 100 block 100 [] engine with
        | Ok made -> made
        | Error fault -> failwith $"refused: %A{fault}"

    let arrived = [ ev 5L 1L (Score.start 1 1 []); ev 130L 2L (Score.start 1 2 []) ]

    match RenderLoop.turn lent 100 block 100 arrived first.Next with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok second ->
        let samples =
            second.Recorded.Entries
            |> List.choose (function
                | Applied landed -> Some(landed.Requested / 1L<sample>, landed.Effective.At / 1L<sample>)
                | Refused(_, _) -> None
                | Stole(_, _) -> None
                | Admitted _ -> None
                | AdmissionRefused _ -> None
                | Withdrew(_, _) -> None)

        same [ 5L, 100L; 130L, 130L ] samples

/// <summary>
/// A largest block above what the buffers were lent for is refused as a typed fault, and nothing is written.
/// </summary>
[<Fact>]
let ``a block longer than the lent buffers is a typed fault`` () =
    let engine, lent = emptyEngine ()
    let block = Memory<float32>(Array.zeroCreate<float32> 5000)

    match RenderLoop.turn lent 5000 block 5000 [] engine with
    | Error(CallBeyondLent(5000, 4096)) -> ()
    | other -> Assert.Fail $"expected CallBeyondLent but got %A{other}"
