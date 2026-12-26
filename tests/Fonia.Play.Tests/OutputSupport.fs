module Fonia.Play.Tests.OutputSupport

open System
open System.Threading
open Xunit
open Fonia
open Fonia.Music
open Fonia.Engine
open Fonia.Device
open Fonia.Output
open Fonia.Primitives

let settings =
    { OutputSettings.standard with
        HoldSeconds = 0.05<s>
        Voices = 32 }

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or built by another path.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when two sample arrays differ in a single bit.
/// </summary>
/// <param name="expected">The samples made by the other path.</param>
/// <param name="actual">The samples heard.</param>
let sameSamples (expected: float32[]) (actual: float32[]) =
    same (Array.length expected) (Array.length actual)

    let differing =
        Array.zip expected actual
        |> Array.tryFindIndex (fun (left, right) -> BitConverter.SingleToInt32Bits left <> BitConverter.SingleToInt32Bits right)

    match differing with
    | None -> ()
    | Some index -> Assert.Fail $"the samples differ first at {index}: {expected[index]} against {actual[index]}"

let held = Synth.sawNote A4

let lasting =
    Synth.sineNote E5
    |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.04<s> }

let echoing =
    Synth.triangleNote C5
    |> Synth.envelope { Envelope.pluck with Attack = 0.002<s>; Decay = 0.03<s> }
    |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.02<s>; Feedback = 0.4 }

/// <summary>
/// A device the test drives itself: starting it keeps the source, and the test asks for blocks when it likes.
/// </summary>
/// <returns>The device, the function that gives the source it was started with, and the count of releases.</returns>
let drivenDevice () =
    let held = ref None

    let script =
        { Offer =
            { RatesOffered = OnlyRate 48000
              NaturalRate = 48000
              ChannelsOffered = 1
              NaturalChannels = 1
              EncodingsOffered = [ FloatingPoint32 ]
              NaturalEncoding = FloatingPoint32 }
          Blocks = []
          Driving = OnCallersThread
          Presence = Stays
          Acceptance = AcceptsFormat }

    let simulation =
        match
            SimulatedDevice.create
                script
                { Request.automatic 7UL with
                    AskedEncoding = EncodingOf FloatingPoint32
                    AskedChannels = ChannelsOf 1 }
        with
        | Ok made -> made
        | Error fault -> failwith $"the simulated device was refused: %A{fault}"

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
/// Asks a source for blocks of the given sizes in turn until it has given a number of frames.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="sizes">The block sizes in turn, none zero.</param>
/// <param name="frames">The frames wanted.</param>
/// <returns>The frames, in order, as many as were wanted.</returns>
let pulled (source: IFrameSource) sizes frames =
    let rec go asked have turns =
        match List.length have >= frames, turns with
        | true, _ -> have
        | false, 0 -> failwith "the player did not give the frames"
        | false, _ ->
            let block = Array.create (List.item (asked % List.length sizes) sizes) 99.0f
            let given = source.Fill(Span<float32>(block))

            match given with
            | 0 ->
                Thread.Sleep 1
                go (asked + 1) have (turns - 1)
            | _ -> go (asked + 1) (have @ List.ofArray (Array.sub block 0 given)) 20000

    go 0 [] 20000 |> List.take frames |> Array.ofList

/// <summary>
/// The definition of a sound as the output makes it, with the identity the output gives the nth sound it prepares.
/// </summary>
/// <param name="number">The place of the sound among those prepared, from one.</param>
/// <param name="sound">The sound.</param>
/// <returns>The written definition.</returns>
let writtenOf number sound =
    let release =
        match Sound.release sound with
        | Some seconds -> seconds / 1.0<s>
        | None -> Score.defaultRelease / 1.0<s>

    let patch =
        match Sound.toPatch sound with
        | Ok made -> made
        | Error faults -> failwith $"the sound did not compile: %A{faults}"

    Fonia.Engine.Score.definition number 1 release patch

/// <summary>
/// The frames after its start at which a fired sound is released: its length when it ends by itself, otherwise the hold of the settings.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The frames at 48 kHz.</returns>
let releaseAfter sound =
    match Sound.length sound with
    | SoundLength.Lasts seconds -> int64 (ceil (seconds / 1.0<s> * 48000.0))
    | SoundLength.Holds -> int64 (ceil (settings.HoldSeconds / 1.0<s> * 48000.0))

/// <summary>
/// The events of one fired sound, written by hand: its start and its release.
/// </summary>
/// <param name="definition">The identity the output gave the sound.</param>
/// <param name="instance">The number of the firing, from one.</param>
/// <param name="frame">The sample it starts at.</param>
/// <param name="sound">The sound.</param>
/// <returns>The scheduled events, whose sequence number is the instance's.</returns>
let eventsOf definition instance frame sound =
    let start =
        { At = frame * 1L<sample>
          Sequence = int64 instance
          Event = StartInstance(DefinitionId(int64 definition), InstanceId(int64 instance), Map.empty) }

    [ start
      { At = (frame + releaseAfter sound) * 1L<sample>
        Sequence = int64 instance
        Event = ReleaseInstance(InstanceId(int64 instance)) } ]

/// <summary>
/// What the sounds fired at the given frames give when the engine is given every event at once and rendered offline.
/// </summary>
/// <param name="firings">The sounds with their frames, in the order they are fired, the sounds distinct by content numbered in the order they first appear.</param>
/// <param name="frames">How many samples to render.</param>
/// <returns>The samples.</returns>
let offline firings frames =
    let distinct = firings |> List.map fst |> List.distinct
    let numberOf sound = (List.findIndex ((=) sound) distinct) + 1

    let made =
        match Fonia.Engine.Score.definitions 48000 (distinct |> List.mapi (fun index sound -> writtenOf (index + 1) sound)) with
        | Ok definitions -> definitions
        | Error faults -> failwith $"%A{faults}"

    let events =
        firings
        |> List.mapi (fun index (sound, frame) -> eventsOf (numberOf sound) (index + 1) frame sound)
        |> List.concat

    let engine =
        match Engine.create 48000 settings.Voices settings.StealSeconds made with
        | Ok created -> created |> Engine.enter events
        | Error fault -> failwith $"%A{fault}"

    let lent =
        match Lent.make settings.LargestBlock 24 engine with
        | Ok made -> made
        | Error refused -> failwith $"%A{refused}"

    let block = Memory<float32>(Array.zeroCreate<float32> settings.LargestBlock)
    let samples = Array.zeroCreate<float32> frames

    let rec go rendered lent engine =
        match rendered >= frames with
        | true -> samples
        | false ->
            let struct (entered, lentNow, _) = RenderLoop.arrive [] engine lent

            match RenderLoop.turn lentNow settings.LargestBlock block (frames - rendered) [] entered with
            | Error fault -> failwith $"a turn was refused: %A{fault}"
            | Ok made ->
                block.Span.Slice(0, made.Written).CopyTo(Span<float32>(samples, rendered, made.Written))
                go (rendered + made.Written) lentNow made.Next

    go 0 lent engine
