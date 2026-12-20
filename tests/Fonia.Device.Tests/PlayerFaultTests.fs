module Fonia.Device.Tests.PlayerFaultTests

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
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// Stopping a player twice is a typed fault the second time, and sending after the stop is one too; nothing throws.
/// </summary>
[<Fact>]
let ``stopping twice and sending after the stop are typed faults`` () =
    let engine, _ = emptyEngine ()
    let simulation = deviceAsking [ 16 ]

    match Player.start (Player.settings monoLayout 64 16) (LateStage.identity ()) engine simulation.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        Assert.True(Result.isOk (Player.stop player))
        same (Error AlreadyStopped) (Player.stop player |> Result.map ignore)
        same (Error AlreadyStopped) (Player.send [ ev 0L 1L (Score.release 1) ] player)
        same [] (Player.takeJournal player).Entries

/// <summary>
/// Events sent and never taken by an applying turn are not lost at the stop: they are in the final engine's pending events, none twice.
/// </summary>
[<Fact>]
let ``events sent but not yet applied are pending in the final engine`` () =
    let engine, _ = emptyEngine ()
    let device, _ = drivenDevice ()
    let settings = { Player.settings monoLayout 64 16 with PrimeFrames = 0; RoomSeen = fun _ -> 0 }

    match Player.start settings (LateStage.identity ()) engine device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        for number in 1L..7L do
            Player.send [ ev (1000L * number) number (Score.release 1) ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

        match Player.stop player with
        | Error fault -> failwith $"could not stop: %A{fault}"
        | Ok(ended, journal) ->
            same [] journal.Entries
            same [ 1L..7L ] (Pending.toList (Engine.pending ended) |> List.map _.Sequence)

/// <summary>
/// A late stage that throws on the device's thread, whether the simulated device runs on the caller's thread or its own, comes out as a typed fault from the stop, with the render thread stopped all the same.
/// </summary>
/// <param name="driving">Where the device runs its source.</param>
[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``a stage that throws is a typed fault of the stop and not an exception`` ownThread =
    let engine, _ = emptyEngine ()
    let driving = if ownThread then OnOwnThread else OnCallersThread
    let simulation = opened { scriptOf [ 8; 8 ] with Driving = driving } (floatRequest ())

    match Player.start (Player.settings monoLayout 64 16) ThrowingStage engine simulation.Device with
    | Error(DeviceThrew(kind, _)) -> same "System.InvalidOperationException" kind
    | Error fault -> failwith $"refused with %A{fault}"
    | Ok player ->
        match Player.stop player with
        | Error(DeviceThrew(kind, message)) ->
            same "System.InvalidOperationException" kind
            same "the stage of the test throws" message
        | other -> Assert.Fail $"expected DeviceThrew but got %A{other}"

/// <summary>
/// What the player refuses at the start, and why.
/// </summary>
[<Fact>]
let ``a player refuses a ring or a block it cannot make and a device that will not start`` () =
    let engine, _ = emptyEngine ()
    let device, _ = drivenDevice ()
    let stage = LateStage.identity ()

    same (Error(RingRefused(LengthNotPositive 0))) (Player.start (Player.settings monoLayout 0 16) stage engine device |> Result.map ignore)
    same (Error(BuffersRefused(CallLengthBelowOne 0))) (Player.start (Player.settings monoLayout 64 0) stage engine device |> Result.map ignore)

    let gone = opened { scriptOf [ 4 ] with Presence = GoneBeforeStart } (floatRequest ())
    same (Error(DeviceRefused DeviceGone)) (Player.start (Player.settings monoLayout 64 16) stage engine gone.Device |> Result.map ignore)

    let first = Player.start (Player.settings monoLayout 64 16) stage engine device
    Assert.True(Result.isOk first)
    same (Error(DeviceRefused AlreadyStarted)) (Player.start (Player.settings monoLayout 64 16) stage engine device |> Result.map ignore)
    Player.stop (Result.defaultWith (fun fault -> failwith $"%A{fault}") first) |> ignore

/// <summary>
/// A render thread given a block longer than its buffers ends with the engine's typed fault, which the player reports from its start when it is priming.
/// </summary>
[<Fact>]
let ``a render thread whose buffers are too short ends with the engine's fault`` () =
    let engine, _ = emptyEngine ()
    let lent = lentFor 100 engine

    let writer, _ = Fonia.Device.Tests.RingSupport.ringOf 1 400
    let inbox = Mailbox.make ()
    let outbox = Mailbox.make ()
    use halt = new CancellationTokenSource()
    let work = RenderThread.start { Largest = 200; RoomSeen = id } lent writer inbox outbox (fun () -> halt.IsCancellationRequested) engine

    match work.Result with
    | Error(CallBeyondLent(200, 100)) -> ()
    | other -> Assert.Fail $"expected CallBeyondLent but got %A{other}"

/// <summary>
/// A script of one block for a device that offers one rate and grants it, on the caller's thread.
/// </summary>
/// <param name="hertz">The rate.</param>
/// <returns>The simulation.</returns>
let private deviceAt hertz =
    let offer = { destination with RatesOffered = OnlyRate hertz; NaturalRate = hertz }
    opened { scriptOf [ 16 ] with Offer = offer } (floatRequest ())

/// <summary>
/// An engine made for 48000 hertz against a device that granted another rate is refused with both rates, the engine's first, before the device is started: it stays stopped and asks for nothing.
/// </summary>
/// <param name="granted">The rate the device grants.</param>
[<Theory>]
[<InlineData(44100)>]
[<InlineData(96000)>]
[<InlineData(8000)>]
let ``an engine made for another rate than the device granted is refused before the device starts`` granted =
    let engine, _ = emptyEngine ()
    let simulation = deviceAt granted
    same granted simulation.Device.Granted.GrantedRate

    match Player.start (Player.settings monoLayout 64 16) (LateStage.identity ()) engine simulation.Device with
    | Ok _ -> failwith "a player was made at a rate the engine was not compiled for"
    | Error fault -> same (EngineRateDiffers(48000, granted)) fault

    same Stopped (simulation.Device.State())
    same [] (simulation.Heard()).BlocksAsked

/// <summary>
/// The rate is checked before anything is made: a mismatch and a ring that cannot be made together give the rate fault, so no ring, buffer or thread exists when it is refused.
/// </summary>
[<Fact>]
let ``the rate is checked before the ring and the buffers are made`` () =
    let engine, _ = emptyEngine ()
    let simulation = deviceAt 44100

    match Player.start (Player.settings monoLayout 0 0) (LateStage.identity ()) engine simulation.Device with
    | Ok _ -> failwith "a player was made"
    | Error fault -> same (EngineRateDiffers(48000, 44100)) fault

/// <summary>
/// An engine and a device at the same rate are not refused by the rate: the player starts and stops as before.
/// </summary>
[<Fact>]
let ``an engine and a device at the same rate play`` () =
    let engine, _ = emptyEngine ()
    let simulation = deviceAt 48000

    match Player.start (Player.settings monoLayout 64 16) (LateStage.identity ()) engine simulation.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player -> Assert.True(Result.isOk (Player.stop player))
