module Fonia.Device.Tests.PlayerSupport

open System
open System.Diagnostics
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Output
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A late stage that throws at its first block, as a defective stage would on the device's thread.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type ThrowingStage =
    | ThrowingStage

    interface ILateStage<ThrowingStage> with
        /// <summary>Throws.</summary>
        /// <param name="block">The block lent.</param>
        /// <param name="filled">The frames the ring held.</param>
        /// <param name="channels">The samples of a frame.</param>
        /// <returns>Nothing: it throws.</returns>
        member _.Run(_, _, _) = invalidOp "the stage of the test throws"

        /// <summary>None.</summary>
        member _.Starved = 0

/// <summary>
/// A late stage that is not the identity: it doubles the frames the ring held, silences the rest, and keeps the number of blocks it has made as its state.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type DoublingStage =
    {
        /// <summary>The blocks made so far.</summary>
        BlocksMade: int
    }

    interface ILateStage<DoublingStage> with
        /// <summary>Doubles the first frames and clears the rest.</summary>
        /// <param name="block">The block lent.</param>
        /// <param name="filled">The frames the ring held.</param>
        /// <param name="channels">The samples of a frame.</param>
        /// <returns>The stage after one more block.</returns>
        member stage.Run(block, filled, channels) =
            for index in 0 .. filled * channels - 1 do
                block[index] <- block[index] * 2.0f

            block.Slice(filled * channels).Clear()
            { BlocksMade = stage.BlocksMade + 1 }

        /// <summary>The number of blocks, which the test reads as the count.</summary>
        member stage.Starved = stage.BlocksMade

/// <summary>
/// A stored score made ready: its script, an engine holding every event of the script as pending, the buffers for the whole score and its length.
/// </summary>
/// <param name="name">The name of the score, as in tests/vectors/hashes/score-NAME.script.</param>
/// <returns>The script, the engine with the events entered, the buffers and the length in samples.</returns>
let storedScore name =
    let script = read keyOfLabel name
    let engine = engineOf script.ScriptCapacity (int (script.ScriptFade / 1L<sample>))
    let total = totalOf script
    script, Engine.enter (delivered script) engine, lentFor total engine, total

/// <summary>
/// An engine with no event, for the scores a test writes itself.
/// </summary>
/// <returns>The engine and buffers for a call of at most four thousand samples.</returns>
let emptyEngine () =
    let engine = engineOf 8 480
    engine, lentFor 4096 engine

/// <summary>
/// Plays an engine offline for a number of samples in one call after entering the events of a journal at the samples it recorded.
/// </summary>
/// <param name="engine">A fresh engine, with no event.</param>
/// <param name="lent">Buffers for at least the length.</param>
/// <param name="journal">The journal a run recorded.</param>
/// <param name="length">The number of samples.</param>
/// <returns>The samples and the journal of the replay.</returns>
let replayed lent engine journal length =
    let output = Array.zeroCreate<float32> length
    let entered = Engine.enter (Pending.toList (Journal.replay journal)) engine
    let _, recorded = calledOnce lent output 0 length entered
    output, recorded

/// <summary>
/// The frames a device really received from its source, taken out of what it recorded: the first frames of each block it asked for, as many as the source gave.
/// </summary>
/// <param name="heard">What the simulated device recorded, in float32 and one channel.</param>
/// <returns>The samples in the order they were played, without the silence the device padded.</returns>
let received heard =
    let all = Array.init (heard.HeardBytes.Length / 4) (fun index -> BitConverter.ToSingle(heard.HeardBytes, 4 * index))
    let starts = List.scan (+) 0 heard.BlocksAsked |> List.truncate (List.length heard.BlocksAsked)

    List.zip3 starts heard.BlocksAsked heard.FramesProvided
    |> List.collect (fun (start, _, given) -> [ for index in start .. start + given - 1 -> all[index] ])
    |> Array.ofList

/// <summary>
/// The request for the format the stored scores are heard in: 48000 hertz, one channel, float32, so that the device keeps the samples' bits.
/// </summary>
/// <returns>The request.</returns>
let floatRequest () =
    { Request.automatic 7UL with
        AskedEncoding = EncodingOf FloatingPoint32
        AskedChannels = ChannelsOf 1 }

/// <summary>
/// A standard layout, or a failed test when the layout is refused.
/// </summary>
/// <param name="made">The result of making the standard layout.</param>
/// <returns>The layout.</returns>
let layoutOf made =
    match made with
    | Ok layout -> layout
    | Error fault -> failwithf "layout refused with %A" fault

let monoLayout = layoutOf StandardLayout.mono

let stereoLayout = layoutOf StandardLayout.stereo

/// <summary>
/// A simulated device that asks for blocks of the given sizes on a thread of its own.
/// </summary>
/// <param name="blocks">The sizes of the blocks it asks for, in order.</param>
/// <returns>The simulation.</returns>
let deviceAsking blocks =
    opened { scriptOf blocks with Driving = OnOwnThread } (floatRequest ())

/// <summary>
/// A device the test drives itself: starting it keeps the source, and the test asks for blocks when it likes.
/// </summary>
/// <returns>The device and the function that gives the source it was started with.</returns>
let drivenDevice () =
    let held = ref None
    let simulation = opened (scriptOf []) (floatRequest ())

    let device =
        { new IDevice with
            /// <summary>What the simulated device offers.</summary>
            member _.Offered = simulation.Device.Offered
            /// <summary>What the simulated device granted.</summary>
            member _.Granted = simulation.Device.Granted
            /// <summary>Started while a source is held.</summary>
            /// <returns>The state.</returns>
            member _.State() = if held.Value.IsSome then Started else Stopped

            /// <summary>Keeps the source for the test to call.</summary>
            /// <param name="source">The source.</param>
            /// <returns>Unit, or that the device is started.</returns>
            member _.Start source =
                match held.Value with
                | Some _ -> Error AlreadyStarted
                | None ->
                    held.Value <- Some source
                    Ok()

            /// <summary>Lets the source go.</summary>
            /// <returns>Unit, or that the device is not started.</returns>
            member _.Stop() =
                match held.Value with
                | None -> Error NotStarted
                | Some _ ->
                    held.Value <- None
                    Ok()

            /// <summary>The driven device raises no events.</summary>
            /// <returns>None.</returns>
            member _.TakeEvents() = []

            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = PlaysAsAsked
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency _ = Urgency.none
            /// <summary>The driven device reports no latency.</summary>
            /// <returns>LatencyNotReported.</returns>
            member _.Latency() = LatencyNotReported }

    device, (fun () -> held.Value)

/// <summary>
/// Asks a source for one block.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="size">The block's length.</param>
/// <returns>The frames the source gave, as a copy.</returns>
let askedFor (source: IFrameSource) size =
    let block = Array.create size 99.0f
    let given = source.Fill(Span<float32>(block))
    Array.sub block 0 given, block

/// <summary>
/// Waits, without a time limit but with a count of turns that fails the test, until a condition holds.
/// </summary>
/// <param name="what">What is waited for, for the failure message.</param>
/// <param name="condition">The condition.</param>
/// <returns>Unit.</returns>
let eventually what condition =
    let rec go turns =
        match condition (), turns with
        | true, _ -> ()
        | false, 0 -> Assert.Fail $"never happened: {what}"
        | false, _ ->
            Thread.Sleep 1
            go (turns - 1)

    go 20000

/// <summary>
/// The number of threads the process has.
/// </summary>
/// <returns>The count.</returns>
let threadCount () =
    use current = Process.GetCurrentProcess()
    current.Threads.Count

/// <summary>
/// The lines of a journal, for comparing two journals entry for entry.
/// </summary>
/// <param name="journal">The journal.</param>
/// <returns>One line for each entry, with both samples of an event, the arguments of a start in the order of their names.</returns>
let linesOf journal = journal.Entries |> List.map (lineOf true >> byName)

/// <summary>
/// Pulls real frames from a source, as a device would, cycling through block sizes, and waiting when the ring had nothing, until a number of frames has been received.
/// </summary>
/// <param name="source">The source the player gave the device.</param>
/// <param name="sizes">The block sizes in turn, none zero.</param>
/// <param name="frames">The frames to receive at least.</param>
/// <param name="received">The frames received so far, in order.</param>
/// <returns>The frames received, in order, with the ones from before.</returns>
let pull source sizes frames received =
    let rec go asked have turns =
        match List.length have >= frames, turns with
        | true, _ -> have
        | false, 0 -> failwith "the player did not give the frames"
        | false, _ ->
            let given, _ = askedFor source (List.item (asked % List.length sizes) sizes)

            match Array.length given with
            | 0 ->
                Thread.Sleep 1
                go (asked + 1) have (turns - 1)
            | _ -> go (asked + 1) (have @ List.ofArray given) 20000

    go 0 received 20000
