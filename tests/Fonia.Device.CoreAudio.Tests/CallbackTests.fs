module Fonia.Device.CoreAudio.Tests.CallbackTests

open System
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

let sizes = [ 1; 2; 3; 7; 127; 128; 129; 511; 512; 513; 558; 1000; 4096; 0; 5 ]

/// <summary>
/// The samples the callback leaves are the source's, whatever the block sizes, and the stream has no gap or repeat.
/// </summary>
[<Fact>]
let ``the buffer holds the source's frames in order on every block size`` () =
    for channels in [ 1; 2; 6 ] do
        let fake = make [] { builtIn with OutputChannels = 6 }
        let device = opened fake { automatic with AskedChannels = Fonia.Output.ChannelsOf channels }
        let source, calls = counting 1000000 channels
        same (Ok()) (device.Port.Start source)

        let heard =
            sizes
            |> List.collect (fun frames ->
                let status, samples, _ = ask fake channels frames
                same 0 status
                List.ofArray samples)

        let total = List.sum sizes * channels
        same (List.init total (fun index -> float32 (index + 1))) heard
        same (List.length (List.filter (fun frames -> frames > 0) sizes)) (calls ())
        same (int64 (List.sum sizes)) (device.Counts()).FramesGiven
        same 0 (device.Counts()).ShortBlocks

/// <summary>
/// A source that has fewer frames than asked is padded with silence, the block is counted short, and a block with no frame is flagged silent.
/// </summary>
[<Fact>]
let ``a short block is padded with silence and counted and an empty one is flagged silent`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, _ = counting 5 2
    same (Ok()) (device.Port.Start source)
    let status, samples, flagged = ask fake 2 8
    same 0 status
    same (List.init 10 (fun index -> float32 (index + 1)) @ List.replicate 6 0.0f) (List.ofArray samples)
    same false flagged
    let _, empty, flaggedEmpty = ask fake 2 4
    same (List.replicate 8 0.0f) (List.ofArray empty)
    same true flaggedEmpty
    same 2 (device.Counts()).ShortBlocks
    same 2 (device.Counts()).Calls
    same 5L (device.Counts()).FramesGiven

/// <summary>
/// Before the start and after the stop the callback answers silence and never asks the source.
/// </summary>
[<Fact>]
let ``the callback answers silence and does not ask the source when the device is not started`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, calls = counting 100 2
    let _, before, flaggedBefore = ask fake 2 16
    same (List.replicate 32 0.0f) (List.ofArray before)
    same true flaggedBefore
    same (Ok()) (device.Port.Start source)
    ask fake 2 16 |> ignore
    same 1 (calls ())
    same (Ok()) (device.Port.Stop())
    let _, after, _ = ask fake 2 16
    same (List.replicate 32 0.0f) (List.ofArray after)
    same 1 (calls ())
    same 2 (device.Counts()).Silenced

/// <summary>
/// Lists of buffers, as a unit of iOS lends them, of a shape the backend did not ask for are made silent and never crash it: no list, two buffers, other channels, a buffer smaller than the frames asked for, no data, a size of zero.
/// </summary>
[<Fact>]
let ``a list of buffers of another shape is made silent and the source is not asked`` () =
    let shared = Callback.make 2
    let source, calls = counting 1000 2
    Volatile.Write(&shared.SourceCell.contents, source)
    Volatile.Write(&shared.PhaseCell.contents, Running)
    let invoke flags list = Callback.guarded shared (fun _ _ -> ()) flags 64 list
    same 0 (invoke 0n 0n)

    let shapes =
        [
            "two buffers",
            (fun list data ->
                Marshal.WriteInt32(list, 0, 2)
                Marshal.WriteInt32(list, 24, 2)
                Marshal.WriteInt32(list, 28, 64 * 2 * 4)
                Marshal.WriteIntPtr(list, 32, data)),
            128
            "one channel", (fun list _ -> Marshal.WriteInt32(list, 8, 1)), 128
            "too small", (fun list _ -> Marshal.WriteInt32(list, 12, 8)), 2
            "no data", (fun list _ -> Marshal.WriteIntPtr(list, 16, 0n)), 0
            "no bytes", (fun list _ -> Marshal.WriteInt32(list, 12, 0)), 0
            "no buffer", (fun list _ -> Marshal.WriteInt32(list, 0, 0)), 0
        ]

    for _, damage, silenced in shapes do
        withList 2 64 (fun list data flags ->
            damage list data
            let status = invoke flags list
            same 0 status
            same true ((Marshal.ReadInt32 flags &&& 16) <> 0)
            same (List.replicate silenced 0.0f) (List.ofArray (samplesAt data silenced)))

    same 0 (calls ())
    same 7 (Callback.counts shared).Silenced

/// <summary>
/// Buffers of a queue that are not there, have no data or hold less than a frame are left alone and never crash the backend: they are not handed over and the source is not asked.
/// </summary>
[<Fact>]
let ``a damaged buffer of the queue is left alone and the source is not asked`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, calls = counting 1000 2
    same (Ok()) (device.Port.Start source)
    fake.Callback().Invoke(0n, 7n, 0n)

    let damages =
        [ (fun buffer -> Marshal.WriteIntPtr(buffer, 8, 0n))
          (fun buffer -> Marshal.WriteInt32(buffer, 0, 0))
          (fun buffer -> Marshal.WriteInt32(buffer, 0, 7))
          (fun buffer -> Marshal.WriteInt32(buffer, 0, -8)) ]

    for damage in damages do
        withBuffer 2 64 (fun buffer _ ->
            damage buffer
            fake.Callback().Invoke(0n, 7n, buffer)
            same 0 (Marshal.ReadInt32(buffer, 32)))

    same 0 (calls ())
    same 5 (device.Counts()).Silenced

/// <summary>
/// A source that gives a negative count or more than was asked is clamped: nothing is written beyond the lent block.
/// </summary>
[<Fact>]
let ``a source that answers more than asked or less than nothing is clamped`` () =
    let fake = make [] builtIn
    let device = opened fake automatic

    for answer in [ -5; 1000 ] do
        let source =
            { new IFrameSource with
                /// <summary>Fills with ones and answers what the test says.</summary>
                /// <param name="target">The span lent.</param>
                /// <returns>The test's answer.</returns>
                member _.Fill target =
                    target.Fill 1.0f
                    answer }

        same (Ok()) (device.Port.Start source)
        let _, samples, _ = ask fake 2 4

        match answer < 0 with
        | true -> same (List.replicate 8 0.0f) (List.ofArray samples)
        | false -> same (List.replicate 8 1.0f) (List.ofArray samples)

        same (Ok()) (device.Port.Stop())

/// <summary>
/// After a stop returns, the source is never called again, however the system's thread is placed: a thread asks as fast as it can while the host stops, and the number of calls does not move after the stop.
/// </summary>
[<Fact>]
let ``the source is not called after the stop has returned`` () =
    for round in 1..40 do
        let fake = make [] builtIn
        let device = opened fake automatic
        let source, calls = counting Int32.MaxValue 2
        same (Ok()) (device.Port.Start source)
        let halt = ref false

        let driver =
            Thread(fun () ->
                withBuffer 2 256 (fun buffer _ ->
                    while not (Volatile.Read(&halt.contents)) do
                        fake.Callback().Invoke(0n, 7n, buffer)))

        driver.Start()
        Thread.Sleep(round % 5)
        same (Ok()) (device.Port.Stop())
        let atStop = calls ()
        Thread.Sleep 2
        same atStop (calls ())
        Volatile.Write(&halt.contents, true)
        driver.Join()
        device.Close() |> ignore

/// <summary>
/// A stop waits for a callback that is inside the source, and the source is not entered again: the order of what happened is entered, stop requested, source left, stop returned, and no second entry. No sleep orders it: the source holds on a latch until the test has seen the stop reach the system's own stop call, and has seen that the stop has not returned.
/// </summary>
[<Fact>]
let ``a stop waits for the call that is inside the source`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let happened = ResizeArray<string>()
    let note event = lock happened (fun () -> happened.Add event)
    let entered = new ManualResetEventSlim(false)
    let release = new ManualResetEventSlim(false)

    let holding =
        { new IFrameSource with
            /// <summary>Says it has entered, waits on the latch, says it has left.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>No frame.</returns>
            member _.Fill _ =
                note "entered"
                entered.Set()
                release.Wait 10000 |> ignore
                note "left"
                0 }

    same (Ok()) (device.Port.Start holding)

    let driver =
        Thread(fun () ->
            withBuffer 2 64 (fun buffer _ ->
                for _ in 1..3 do
                    fake.Callback().Invoke(0n, 7n, buffer)))

    let stopper =
        Thread(fun () ->
            note "stop requested"
            device.Port.Stop() |> ignore
            note "stop returned")

    driver.Start()
    same true (entered.Wait 10000)
    stopper.Start()
    same true (SpinWait.SpinUntil((fun () -> List.contains "Stop" (fake.Log())), 10000))
    same false (stopper.Join 100)
    release.Set()
    same true (stopper.Join 10000)
    same true (driver.Join 10000)
    same [ "entered"; "stop requested"; "left"; "stop returned" ] (List.ofSeq happened)

/// <summary>
/// The delegate the system holds a pointer to is kept alive by the backend for as long as the device is open: with the fake's own reference gone and the collector run three times, it is still alive and still answers; the interop probes of P13.S01 saw a dropped delegate collected and its pointer dangle.
/// </summary>
[<Fact>]
let ``the function given to the queue stays alive while the device is open`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, _ = counting 100 2
    same (Ok()) (device.Port.Start source)
    fake.ForgetCallback()

    for _ in 1..3 do
        GC.Collect(2, GCCollectionMode.Forced, true)

    same true (fake.CallbackAlive())
    same (Ok()) (device.Port.Stop())
    same [] (device.Close())
