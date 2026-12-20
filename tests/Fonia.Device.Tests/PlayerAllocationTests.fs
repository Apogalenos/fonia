[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.PlayerAllocationTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.RingSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Tests.Allocation

let private clocks = Array.zeroCreate<int64> 1

/// <summary>
/// Taking from an empty open mailbox allocates no byte on the calling thread: the render thread takes at every turn.
/// </summary>
[<Fact>]
let ``taking from an empty mailbox allocates nothing`` () =
    let box = Mailbox.make ()

    let pass () =
        for _ in 1..10000 do
            Mailbox.takeAll box |> ignore

    same 0L (bytesOf pass)

/// <summary>
/// The frame source the device calls allocates nothing, whether the ring has what was asked, part of it or nothing: figure zero, the call makes only spans, integers and a state that is a 32-bit number.
/// </summary>
[<Fact>]
let ``the frame source allocates nothing whatever the ring holds`` () =
    let writer, reader = ringOf 1 1000
    let source = RingSource.make (LateStage.identity ()) reader
    let supply = Array.zeroCreate<float32> 3000
    let block = Array.zeroCreate<float32> 3000

    let pass () =
        for index in 0..9999 do
            Ring.write writer (ReadOnlySpan<float32>(supply, 0, (index * 31) % 700)) |> ignore
            source.Source.Fill(Span<float32>(block, 0, (index * 17) % 900)) |> ignore
            source.Starved() |> ignore

    same 0L (bytesOf pass)

/// <summary>
/// The result of a turn is a value of a value type, as the result of advance is: this is the premise of the figure below, that no cell holds a turn on the heap.
/// </summary>
[<Fact>]
let ``the result of a turn is a value type and so is the result of advance`` () =
    Assert.True(typeof<Result<Turn, AdvanceFault>>.IsValueType)
    Assert.True(typeof<Result<Engine * Journal<DefinitionKey, Reason>, AdvanceFault>>.IsValueType)

/// <summary>
/// A turn allocates exactly what Advance.advance allocates, no byte more, for an engine with no instance and for one with one or three sounding.
/// </summary>
/// <param name="instances">How many instances sound.</param>
/// <remarks>
/// Written after the first run had refuted the figure first written. That figure, 40 bytes, assumed that the result of
/// a turn is a reference cell (an object header of 16 bytes and the turn's 24); the first run read 0 (the earlier
/// test, which accepted 0 or 40, had never read 40), and a second reading with every result boxed read 16 more for the
/// turn, the difference of the two boxes (56 and 40 bytes), not of the turns. Result is a value type in this
/// FSharp.Core, so is Turn, and a value is returned in registers or in the caller's frame: no cell exists to be
/// made or kept on the stack, which is why no tier, no profile and no inlining can change the figure. What a turn adds to
/// advance is therefore nothing: it enters no event when none arrived, it matches the result without a closure and it
/// builds the turn as a value. The test consumes each result the same way, by storing the clock of the engine it holds
/// into a static array of numbers (a static, so the JIT cannot prove the store dead), and compares the two
/// readings, whose absolute value moves with the tier (PITFALLS T-017). The project sets TieredCompilation to false (PITFALLS T-022): the figure counts every allocation of the code, and under the default tiering the engine allocates the same or less, never more.
/// </remarks>
[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(3)>]
let ``a turn allocates exactly what advance allocates`` instances =
    let engine = engineOf 8 480
    let lent = lentFor 4096 engine
    let output = Array.zeroCreate<float32> 4096
    let block = Memory<float32>(output)
    let events = [ for number in 1..instances -> ev 0L (int64 number) (Score.start 1 number [ "pitch", 220.0 + float number ]) ]
    let sounding = calledOnce lent output 0 10 (Engine.enter events engine) |> fst

    let advanceBytes =
        bytesOf (fun () ->
            match Advance.advance lent 300 block sounding with
            | Ok(next, _) -> Array.set clocks 0 (int64 (Engine.clock next))
            | Error _ -> Array.set clocks 0 -1L)

    let turnBytes =
        bytesOf (fun () ->
            match RenderLoop.turn lent 4096 block 300 [] sounding with
            | Ok turn -> Array.set clocks 0 (int64 (Engine.clock turn.Next))
            | Error _ -> Array.set clocks 0 -1L)

    same (int64 (Engine.clock sounding) + 300L) clocks[0]
    same 0L (turnBytes - advanceBytes)

/// <summary>
/// Starting and stopping a player leave no thread behind: after twenty rounds, each with a device on a thread of its own, the process has no more threads than before, within the two the runtime may have added for itself.
/// </summary>
[<Fact>]
let ``starting and stopping twice over leaves the thread count where it was`` () =
    let engine = engineOf 8 480

    let round () =
        let simulation = deviceAsking [ 64; 64; 64 ]

        match Player.start (Player.settings monoLayout 256 64) (LateStage.identity ()) engine simulation.Device with
        | Error fault -> failwith $"refused: %A{fault}"
        | Ok player ->
            match Player.stop player with
            | Ok _ -> ()
            | Error fault -> failwith $"could not stop: %A{fault}"

    round ()
    round ()
    let before = threadCount ()

    for _ in 1..20 do
        round ()

    Assert.True(threadCount () <= before + 2, $"threads before {before}, after {threadCount ()}")

/// <summary>
/// A player that is refused at the start, or whose device threw, leaves no thread behind either.
/// </summary>
[<Fact>]
let ``a refused start and a device that threw leave the thread count where it was`` () =
    let engine = engineOf 8 480

    let round () =
        let gone = deviceAsking [ 8 ]
        Player.start (Player.settings monoLayout 64 16) (LateStage.identity ()) engine gone.Device |> Result.map (fun player -> Player.stop player) |> ignore
        let refusing = opened { scriptOf [ 4 ] with Presence = GoneBeforeStart } (floatRequest ())
        Player.start (Player.settings monoLayout 64 16) (LateStage.identity ()) engine refusing.Device |> ignore
        let throwingDevice = deviceAsking [ 8; 8 ]

        match Player.start (Player.settings monoLayout 64 16) ThrowingStage engine throwingDevice.Device with
        | Ok player -> Player.stop player |> ignore
        | Error _ -> ()

    round ()
    round ()
    let before = threadCount ()

    for _ in 1..20 do
        round ()

    Assert.True(threadCount () <= before + 2, $"threads before {before}, after {threadCount ()}")
