module Fonia.Play.Tests.PlacedOutputSupport

open System
open System.Threading
open Fonia
open Fonia.Engine
open Fonia.Device
open Fonia.Output
open Fonia.Place
open Fonia.Primitives
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Play.Tests.OutputSupport

/// <summary>
/// One firing of a sound as the placed oracle states it.
/// </summary>
type Firing =
    {
        /// The sound whose definition the firing starts.
        Sound: Sound
        /// The sample it starts at.
        Frame: int64
        /// The point it is placed at, or nothing for a firing with no place.
        Place: Point option
        /// The arguments the instance starts with.
        Arguments: Map<ParameterName, float32>
    }

/// <summary>
/// A point on the flat screen in front of the listener, made by hand.
/// </summary>
/// <param name="across">Metres to the right.</param>
/// <param name="up">Metres up.</param>
/// <returns>The point one metre in front.</returns>
let screenPoint across up = Point.saturated across up -1.0

/// <summary>
/// A device of some channels that the test drives: it keeps the source it is started with.
/// </summary>
/// <param name="channels">The channels it is granted.</param>
/// <returns>The device and a function that gives the source once started.</returns>
let drivenDeviceOf channels =
    let held = ref None
    let simulation = deviceOfChannels channels []

    let device =
        { new IDevice with
            /// <summary>What the device offers.</summary>
            member _.Offered = simulation.Device.Offered
            /// <summary>What it was granted.</summary>
            member _.Granted = simulation.Device.Granted
            /// <summary>Started while a source is held.</summary>
            /// <returns>The state.</returns>
            member _.State() = if held.Value.IsSome then Started else Stopped

            /// <summary>Keeps the source.</summary>
            /// <param name="source">The source.</param>
            /// <returns>The result.</returns>
            member _.Start source =
                match held.Value with
                | Some _ -> Error AlreadyStarted
                | None ->
                    held.Value <- Some source
                    Ok()

            /// <summary>Lets the source go.</summary>
            /// <returns>The result.</returns>
            member _.Stop() =
                match held.Value with
                | None -> Error NotStarted
                | Some _ ->
                    held.Value <- None
                    Ok()

            /// <summary>The events: none.</summary>
            /// <returns>An empty list.</returns>
            member _.TakeEvents() = []

            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = PlaysAsAsked
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency _ = Urgency.none
            /// <summary>The latency: not reported.</summary>
            /// <returns>That it is not reported.</returns>
            member _.Latency() = LatencyNotReported }

    device, (fun () -> held.Value)

/// <summary>
/// Asks a source of some channels for blocks of the given sizes in turn until it has given a number of frames.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="channels">The channels of a frame.</param>
/// <param name="sizes">The block sizes in frames, in turn, none zero.</param>
/// <param name="frames">The frames wanted.</param>
/// <returns>The interleaved samples of as many frames as were wanted.</returns>
let pulledChannels (source: IFrameSource) channels sizes frames =
    let rec go asked have heard turns =
        match heard >= frames, turns with
        | true, _ -> have
        | false, 0 -> failwith "the player did not give the frames"
        | false, _ ->
            let block = Array.create (List.item (asked % List.length sizes) sizes * channels) 99.0f
            let given = source.Fill(Span<float32>(block))

            match given with
            | 0 ->
                Thread.Sleep 1
                go (asked + 1) have heard (turns - 1)
            | _ -> go (asked + 1) (Array.sub block 0 (given * channels) :: have) (heard + given) 20000

    go 0 [] 0 20000 |> List.rev |> Array.concat |> Array.truncate (frames * channels)

/// <summary>
/// The events of one firing written by hand: a start at a place or with no place, and for a sound that holds its release after the hold.
/// </summary>
/// <param name="definition">The identity the output gave the sound.</param>
/// <param name="instance">The number of the firing, from one.</param>
/// <param name="firing">The firing.</param>
/// <returns>The scheduled events, whose sequence number is the instance's.</returns>
let placedEventsOf definition instance firing =
    let identity = DefinitionId(int64 definition)

    let start =
        { At = firing.Frame * 1L<sample>
          Sequence = int64 instance
          Event =
            match firing.Place with
            | Some point -> StartPlaced(identity, InstanceId(int64 instance), firing.Arguments, point)
            | None -> StartInstance(identity, InstanceId(int64 instance), firing.Arguments) }

    match Sound.length firing.Sound with
    | SoundLength.Lasts _ -> [ start ]
    | SoundLength.Holds ->
        let hold = int64 (ceil (settings.HoldSeconds / 1.0<s> * 48000.0))

        [ start
          { At = (firing.Frame + hold) * 1L<sample>
            Sequence = int64 instance
            Event = ReleaseInstance(InstanceId(int64 instance)) } ]

/// <summary>
/// What the firings give when the engine that delivers voices is given every event at once, and the placed voices are composed offline onto loudspeakers.
/// </summary>
/// <param name="firings">The firings in the order they are made, the sounds distinct by content numbered in the order they first appear.</param>
/// <param name="layout">The layout of loudspeakers.</param>
/// <param name="frames">How many frames to render.</param>
/// <returns>The interleaved samples.</returns>
let offlinePlaced firings layout frames =
    let distinct = firings |> List.map _.Sound |> List.distinct

    let made =
        match Fonia.Engine.Score.definitions 48000 (distinct |> List.mapi (fun index sound -> writtenOf (index + 1) sound)) with
        | Ok definitions -> definitions
        | Error faults -> failwith $"%A{faults}"

    let events =
        firings
        |> List.mapi (fun index firing -> placedEventsOf ((List.findIndex ((=) firing.Sound) distinct) + 1) (index + 1) firing)
        |> List.concat

    let engine =
        match Engine.createDelivering WithVoices 48000 settings.Voices settings.StealSeconds made with
        | Ok created -> created |> Engine.enter events
        | Error fault -> failwith $"%A{fault}"

    offlineSpeakers engine frames (arrangementIn layout) (stillListener 4000000L)

/// <summary>
/// The sum of the squares of one channel of interleaved samples.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="channel">The channel, from zero.</param>
/// <param name="samples">The interleaved samples.</param>
/// <returns>The energy.</returns>
let energyOf channels channel (samples: float32[]) =
    samples
    |> Array.mapi (fun index sample -> index % channels = channel, float sample * float sample)
    |> Array.sumBy (fun (inChannel, square) -> if inChannel then square else 0.0)

/// <summary>
/// The crossings of zero of a run of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>How many times the sign changes.</returns>
let crossingsOf (samples: float32[]) =
    samples |> Array.pairwise |> Array.sumBy (fun (before, after) -> if before < 0.0f && after >= 0.0f || before >= 0.0f && after < 0.0f then 1 else 0)
