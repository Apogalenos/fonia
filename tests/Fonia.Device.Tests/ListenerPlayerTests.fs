module Fonia.Device.Tests.ListenerPlayerTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Device.Tests.PlacedAllocationTests
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A stored placed score as an engine with every event entered, and its length.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The engine and the length in samples.</returns>
let private placedEngine name =
    let script = read keyOfLabel name
    Engine.enter (delivered script) (engineForScript script), totalOf script

/// <summary>
/// The settings of a player of headphones over a score with a listener.
/// </summary>
/// <param name="listener">The listener at the start.</param>
/// <param name="record">The callbacks the record holds.</param>
/// <returns>The settings.</returns>
let private headphonesWith listener record =
    { PlacedLayout = Headphones
      QueueBlocks = 4
      PlacedLargest = 256
      TurnBlocks = 8
      PlacedAdmissible = 16
      PlacedModel = inverseModel ()
      PlacedHead = handHead ()
      PlacedListener = { listener with ListenerRecord = record } }

/// <summary>
/// Spins until a condition holds, giving up after a bound so that a test that cannot go on fails and does not hang.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Whether it held.</returns>
let private awaited condition =
    let rec spin count =
        match condition (), count > 20000000 with
        | true, _ -> true
        | false, true -> false
        | false, false ->
            Thread.Yield() |> ignore
            spin (count + 1)

    spin 0

/// <summary>
/// While a device plays on its own thread and a host thread sends a pose after every fifty callbacks, in lock step so that every pose lands between two known callbacks, each callback used the version published before it; the record says which, every version rebuilds from its own record to the same content, and the headphone composition of the frames played, each run by the version the record names, equals bit for bit what the device heard, which is not what a single version would have given.
/// </summary>
[<Fact>]
let ``the poses sent while the device plays are replayed exactly from the record`` () =
    let every = 50
    let versions = 12
    let engine, total = placedEngine "placed-chord"
    let rng = Random 7
    let blocks = List.init (versions * every + 40) (fun _ -> 1 + rng.Next 40)
    let simulation = deviceOfChannels 2 blocks
    let reached = ref 0
    let gate = ref 0
    let stuck = ref 0

    let stepped =
        deviceWrapping simulation.Device (fun source ->
            let calls = ref 0

            { new IFrameSource with
                /// <summary>Fills the block whole, counts the call and waits for the host at every fiftieth.</summary>
                /// <param name="target">The block lent.</param>
                /// <returns>The real frames.</returns>
                member _.Fill target =
                    let given = patientFill source 2 target 0 0
                    calls.Value <- calls.Value + 1
                    Volatile.Write(&reached.contents, calls.Value)

                    match calls.Value % every = 0 && calls.Value <= versions * every with
                    | false -> given
                    | true ->
                        match awaited (fun () -> Volatile.Read(&gate.contents) >= calls.Value / every) with
                        | true -> given
                        | false ->
                            Volatile.Write(&stuck.contents, 1)
                            given })

    match Player.startPlaced (headphonesWith (stillSettings ()) 100000) engine stepped with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        let yaws = List.scan (fun yaw _ -> yaw + float (rng.Next(-30, 31))) 0.0 [ 1..versions ]

        let host =
            Thread(fun () ->
                for k in 1..versions do
                    match awaited (fun () -> Volatile.Read(&reached.contents) >= k * every) with
                    | false -> Volatile.Write(&stuck.contents, 1)
                    | true ->
                        let update =
                            { UpdateSamples = [ yawPose (Player.playedFrames player) (List.item k yaws) ]
                              UpdateAnchors = [] }

                        match Player.sendPose update player with
                        | Ok _ -> ()
                        | Error _ -> Volatile.Write(&stuck.contents, 1)

                        Volatile.Write(&gate.contents, k))

        host.Start()
        Assert.True(host.Join(TimeSpan.FromSeconds 60.0), "the host thread did not end within a minute")

        match Player.stop player with
        | Error fault -> failwith $"could not stop: %A{fault}"
        | Ok _ ->
            same 0 stuck.Value
            same 0 (Player.refusals player)
            Assert.False(Player.recordOverflowed player, "the record overflowed")
            let entries = Player.callbackRecord player
            let log = Player.listenerLog player
            same (versions + 1) (List.length log)
            same (List.init (versions + 1) id) (log |> List.map _.VersionNumber)
            let used = entries |> List.map (fun (version, _, _) -> version)
            Assert.True((used = List.sort used), "a callback used an older version than one before it")
            same (List.init (versions + 1) id) (List.distinct used)

            let rebuilt =
                log
                |> List.map (fun recorded ->
                    let again = made (Listener.rebuild recorded)
                    Assert.True((Trajectory.pieces again.VersionTrajectory = Trajectory.pieces recorded.VersionTrajectory), $"version {recorded.VersionNumber} does not rebuild to the same trajectory")
                    Assert.True((again.VersionHeld |> ValueOption.map Trajectory.pieces = (recorded.VersionHeld |> ValueOption.map Trajectory.pieces)), $"version {recorded.VersionNumber} does not rebuild to the same held trajectory")
                    again)

            let runs = entries |> List.filter (fun (_, _, frames) -> frames > 0) |> List.map (fun (version, first, frames) -> first, frames, List.item version rebuilt)
            let heard = receivedChannels 2 (simulation.Heard())
            Assert.True(heard.Length >= total * 2, "the device heard fewer frames than the score has")
            let replayed = offlineHeadphonesReplay engine total (handHead ()) runs

            let differing a b = Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits(Array.item index a) <> BitConverter.SingleToUInt32Bits(Array.item index b)) (seq { 0 .. total * 2 - 1 })
            Assert.True((differing heard replayed).IsNone, $"the replay differs from what was heard at {differing heard replayed}")
            let single = offlineHeadphonesReplay engine total (handHead ()) (runs |> List.map (fun (first, frames, _) -> first, frames, List.head rebuilt))
            Assert.True((differing heard single).IsSome, "the poses changed nothing: the test shows nothing")

/// <summary>
/// Two host threads sending poses at once through the one cell lose no version: the versions are numbered one after the other with no gap, every pose is in the newest version's samples or the log, and none is refused.
/// </summary>
[<Fact>]
let ``two host threads sending poses at once lose no version`` () =
    let engine, _ = placedEngine "placed-chord"
    let simulation = deviceOfChannels 2 (List.init 400 (fun _ -> 64))
    let each = 200
    let refused = ref 0

    match Player.startPlaced (headphonesWith (stillSettings ()) 100000) engine simulation.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        let sender who =
            Thread(fun () ->
                for k in 1..each do
                    let update = { UpdateSamples = [ yawPose (int64 (1000 * k + who)) (float k) ]; UpdateAnchors = [] }

                    match Player.sendPose update player with
                    | Ok _ -> ()
                    | Error _ -> Interlocked.Increment(&refused.contents) |> ignore)

        let first = sender 1
        let second = sender 2
        first.Start()
        second.Start()
        Assert.True(first.Join(TimeSpan.FromSeconds 60.0), "the first sender thread did not end within a minute")
        Assert.True(second.Join(TimeSpan.FromSeconds 60.0), "the second sender thread did not end within a minute")
        Player.stop player |> made |> ignore
        same 0 refused.Value
        same (List.init (2 * each + 1) id) (Player.listenerLog player |> List.map _.VersionNumber)

/// <summary>
/// A malformed update is refused with the typed fault and changes nothing: the anchors do not ascend, and the log holds the versions it held.
/// </summary>
[<Fact>]
let ``a pose update that does not make a trajectory is refused and changes nothing`` () =
    let engine, _ = placedEngine "placed-chord"
    let simulation = deviceOfChannels 2 [ 64; 64 ]

    match Player.startPlaced (headphonesWith (stillSettings ()) 1000) engine simulation.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        let backwards = { UpdateSamples = []; UpdateAnchors = [ made (ClockAnchor.create 1L 1L) ] }

        match Player.sendPose backwards player with
        | Error(ListenerRefused(MapRefused _)) -> ()
        | other -> failwith $"expected the anchors refused: %A{other}"

        Player.stop player |> made |> ignore
        same [ 0 ] (Player.listenerLog player |> List.map _.VersionNumber)

/// <summary>
/// A head that turns a quarter turn to the left within the first thousand frames, while the sources of the chord stay put in front of it, brings the sound to the right ear: the right channel is louder than the left after the turn, and a quarter turn to the right gives the opposite; what the device heard equals bit for bit the offline composition with the trajectory made by hand from the same poses.
/// </summary>
/// <param name="degrees">The turn to the left in degrees.</param>
/// <param name="rightLouder">Whether the right ear is to hear more.</param>
[<Theory>]
[<InlineData(90.0, true)>]
[<InlineData(-90.0, false)>]
let ``a head turned a quarter turn moves the sound to the near ear`` degrees rightLouder =
    let engine, total = placedEngine "placed-chord"
    let poses = [ yawPose 0L 0.0; yawPose 1000L degrees ]
    let simulation = deviceOfChannels 2 (List.init 400 (fun _ -> 64))

    match Player.startPlaced (headphonesWith (listenerWith poses) 1000) engine (deviceWrapping simulation.Device (patientSource 2)) with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        Player.stop player |> made |> ignore
        same 0 (Player.refusals player)
        let heard = receivedChannels 2 (simulation.Heard())
        let offline = offlineHeadphones engine total (handHead ()) (wholeTrajectory poses 1000000)
        let differing = Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits heard[index] <> BitConverter.SingleToUInt32Bits offline[index]) (seq { 0 .. total * 2 - 1 })
        Assert.True(differing.IsNone, $"the device differs from the offline composition at {differing}")
        let energy ear = [ 3000..8000 ] |> List.sumBy (fun frame -> float (heard[2 * frame + ear]) ** 2.0)
        Assert.True((energy 1 > energy 0) = rightLouder, $"left {energy 0}, right {energy 1}")

/// <summary>
/// Where a window ends in a held pose, a frame after its end is served by the held trajectory; where the head still moves at the window's end it is not served by any, and a frame inside is served by the window's trajectory up to its end.
/// </summary>
[<Fact>]
let ``a version serves the frames after its window by the held pose or by none`` () =
    let plan window =
        { PlanClock = trackerClock ()
          PlanSpan = MapSpan.standard
          PlanHorizon = Horizon.standard
          PlanWindow = window
          PlanKeep = 8
          PlanKeepVersions = 8 }

    let still = made (Listener.build 0 (plan 100L) [ yawPose 0L 0.0 ] (identityAnchors ()) 0L)
    let spinning = { yawPose 0L 0.0 with SampleAngular = Some(made (Velocity.angular 0.0 1.0 0.0)) }
    let moving = made (Listener.build 0 (plan 100L) [ spinning ] (identityAnchors ()) 0L)
    let moved = made (Listener.build 0 (plan 3000L) [ spinning ] (identityAnchors ()) 0L)
    let struct (inside, served) = Listener.choose still 50L 100
    Assert.True(inside.IsSome)
    same 50 served
    let struct (after, whole) = Listener.choose still 100L 7
    Assert.True(after.IsSome)
    same 7 whole
    Assert.True((Listener.choose moving 100L 7 |> fun struct (held, _) -> held.IsNone), "a moving head at the window's end must not be held")
    Assert.True((Listener.choose moved 3000L 7 |> fun struct (held, _) -> held.IsSome), "a head whose horizon is over inside the window is held after it")

/// <summary>
/// A stage whose version holds a moving head at the end of a window of a hundred frames plays the hundred frames, then gives up the block the window does not cover: silence after them and a counted refusal, nothing allocated and nothing waiting.
/// </summary>
[<Fact>]
let ``a frame no trajectory covers is silence and a counted refusal`` () =
    let plan =
        { PlanClock = trackerClock ()
          PlanSpan = MapSpan.standard
          PlanHorizon = Horizon.standard
          PlanWindow = 100L
          PlanKeep = 8
          PlanKeepVersions = 8 }

    let spinning = { yawPose 0L 0.0 with SampleAngular = Some(made (Velocity.angular 0.0 1.0 0.0)) }
    let cell = LatestValue.make (made (Listener.start plan [ spinning ] (identityAnchors ()) 0L))

    let stageOf reader slots = made (HeadStage.make reader (handHead ()) slots 256 { stillLinks () with LinkListener = cell })
    let source, _, _, refusals = filledWith stageOf 2
    let target = Array.zeroCreate<float32> (2 * 400)
    let filled = source.Fill(Span<float32>(target))
    same 100 filled
    Assert.True(refusals () > 0, "no refusal was counted")
    Assert.True(Array.forall (fun sample -> sample = 0.0f) target[2 * 100 ..], "sound after the end of the window")
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) target[.. 2 * 100 - 1], "no sound inside the window")

/// <summary>
/// When the record of used versions is full the stage stops recording and raises the flag, and goes on playing: it never allocates, blocks or overwrites.
/// </summary>
[<Fact>]
let ``a full record stops recording and raises its flag while the stage plays on`` () =
    let record = UseRecord.make 3
    let stageOf reader slots = made (HeadStage.make reader (handHead ()) slots 256 { stillLinks () with LinkUse = record })
    let source, _, _, _ = filledWith stageOf 2
    let target = Array.zeroCreate<float32> (2 * 50)

    for _ in 1..10 do
        source.Fill(Span<float32>(target)) |> ignore

    same 3 (List.length (UseRecord.entries record))
    Assert.True(UseRecord.overflowed record)
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) target, "the stage stopped playing with the record")
