module Fonia.Device.Ios.Tests.FakeSystem

open System
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.Ios

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let simulator =
    {
        ClaimedRate = 48000.0
        BufferSeconds = 0.01
        LatencySeconds = 0.0001
        OutputChannels = 2
        Route = "Speaker"
    }

let hardware44100 = { Hertz = 44100.0; ChannelCount = 2 }

/// <summary>
/// A fake of the system: its calls, the log of what was called, the render callback it was given, the observer, and a way to change what it reports.
/// </summary>
[<NoEquality; NoComparison>]
type Fake =
    {
        /// The calls to open a device with.
        Calls: IosCalls
        /// The log of the calls, oldest first; a call that was made to fail ends in an exclamation mark.
        Log: unit -> string list
        /// The render callback the backend gave the unit.
        Callback: unit -> RenderCallback
        /// Announces something to the backend as the session would.
        Announce: SessionNotification -> unit
        /// Whether the render callback the backend gave the unit is still alive, as a collector sees it: the fake keeps no reference to it but a weak one.
        CallbackAlive: unit -> bool
        /// Lets go of the fake's own reference to the callback, so that only the backend's keeps it alive.
        ForgetCallback: unit -> unit
        /// Changes what the unit reports on its hardware side from now on.
        Report: HardwareReading -> unit
        /// Makes the next reads of the hardware side fail with an outcome.
        Unreadable: IosOutcome -> unit
        /// Stops the named calls from failing.
        Repair: unit -> unit
    }

/// <summary>
/// The name of a category in the log.
/// </summary>
/// <param name="category">The category.</param>
/// <returns>The name.</returns>
let private nameOfCategory category =
    match category with
    | Ambient -> "Ambient"
    | SoloAmbient -> "SoloAmbient"
    | Playback -> "Playback"

/// <summary>
/// Makes a fake of the system that reports a session and a hardware side and fails the calls it is told to.
/// </summary>
/// <param name="failing">The calls that fail: the name as the log writes it without the exclamation mark, the occurrence counted from one, and what it comes to.</param>
/// <param name="session">What the session claims.</param>
/// <param name="reported">What the hardware side reports at first.</param>
/// <returns>The fake.</returns>
let make failing session reported =
    let log = ref []
    let current = ref (Ok reported)
    let callback = ref None
    let weak = ref None
    let observer = ref ignore
    let failures = ref failing
    let seen = ref Map.empty

    let record entry =
        lock log (fun () -> log.Value <- entry :: log.Value)

    let attempt call name work =
        let occurrence = (Map.tryFind name seen.Value |> Option.defaultValue 0) + 1
        seen.Value <- Map.add name occurrence seen.Value

        match List.tryFind (fun (failed, nth, _) -> failed = name && nth = occurrence) failures.Value with
        | Some(_, _, outcome) ->
            record (name + "!")
            Error { Call = call; Cause = outcome }
        | None ->
            record name
            Ok(work ())

    let calls =
        {
            Activate = fun category -> attempt ActivateSession $"Activate {nameOfCategory category}" ignore
            Deactivate = fun () -> attempt DeactivateSession "Deactivate" ignore
            ReadSession = fun () -> attempt ReadSession "ReadSession" (fun () -> session)
            Observe = fun handler -> attempt ObserveSession "Observe" (fun () -> observer.Value <- handler)
            Unobserve = fun () -> attempt UnobserveSession "Unobserve" (fun () -> observer.Value <- ignore)
            New = fun () -> attempt NewUnit "New" (fun () -> 7n)
            Initialise = fun _ -> attempt InitialiseUnit "Initialise" ignore
            ReadHardware =
                fun _ ->
                    match attempt ReadHardware "ReadHardware" (fun () -> current.Value) with
                    | Ok(Ok now) -> Ok now
                    | Ok(Error cause) -> Error { Call = ReadHardware; Cause = cause }
                    | Error failure -> Error failure
            Uninitialise = fun _ -> attempt UninitialiseUnit "Uninitialise" ignore
            SetFormat = fun _ rate channels -> attempt SetClientFormat $"SetFormat {rate} {channels}" ignore
            SetCallback =
                fun _ delegate' ->
                    attempt SetRenderCallback "SetCallback" (fun () ->
                        callback.Value <- Some delegate'
                        weak.Value <- Some(WeakReference delegate'))
            Start = fun _ -> attempt StartUnit "Start" ignore
            Stop = fun _ -> attempt StopUnit "Stop" ignore
            Dispose = fun _ -> attempt DisposeUnit "Dispose" ignore
        }

    {
        Calls = calls
        Log = fun () -> lock log (fun () -> List.rev log.Value)
        Callback = fun () -> Option.get callback.Value
        Announce = fun notification -> observer.Value notification
        CallbackAlive = fun () -> weak.Value |> Option.exists _.IsAlive
        ForgetCallback = fun () -> callback.Value <- None
        Report = fun now -> current.Value <- Ok now
        Unreadable = fun cause -> current.Value <- Error cause
        Repair = fun () -> failures.Value <- []
    }

let openingLog =
    [ "Activate Ambient"
      "ReadSession"
      "New"
      "Initialise"
      "ReadHardware"
      "Uninitialise"
      "SetFormat 44100 2"
      "SetCallback"
      "Initialise"
      "Observe" ]

let releasingLog = [ "Unobserve"; "Uninitialise"; "Dispose"; "Deactivate" ]

let automatic = Fonia.Output.Request.automatic 7UL

/// <summary>
/// Opens a device on a fake, which must open.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="request">The request.</param>
/// <returns>The opened device.</returns>
let opened fake request =
    match IosDevice.openWith fake.Calls Ambient request with
    | Ok device -> device
    | Error fault -> failwith $"the device was refused: %A{fault}"

/// <summary>
/// A list of buffers in native memory, as the system lends one: one interleaved buffer.
/// </summary>
/// <param name="channels">The channels of the buffer.</param>
/// <param name="frames">The frames the buffer holds.</param>
/// <param name="work">What is done with the address of the list, of its data and of the action flags.</param>
/// <returns>What the work returns.</returns>
let withList channels frames work =
    let bytes = max 4 (frames * channels * 4)
    let data = Marshal.AllocHGlobal bytes
    let list = Marshal.AllocHGlobal 48
    let flags = Marshal.AllocHGlobal 8

    try
        for index in 0 .. bytes / 4 - 1 do
            Marshal.WriteInt32(data, index * 4, 0x7fc00000)

        for index in 0 .. 11 do
            Marshal.WriteInt32(list, index * 4, 0)

        Marshal.WriteInt32(list, 0, 1)
        Marshal.WriteInt32(list, 4, 0)
        Marshal.WriteInt32(list, 8, channels)
        Marshal.WriteInt32(list, 12, frames * channels * 4)
        Marshal.WriteIntPtr(list, 16, data)
        Marshal.WriteInt32(flags, 0, 0)
        work list data flags
    finally
        Marshal.FreeHGlobal flags
        Marshal.FreeHGlobal list
        Marshal.FreeHGlobal data

/// <summary>
/// The samples of a buffer in native memory.
/// </summary>
/// <param name="data">The address.</param>
/// <param name="count">The samples.</param>
/// <returns>The samples.</returns>
let samplesAt data count =
    Array.init count (fun index -> BitConverter.Int32BitsToSingle(Marshal.ReadInt32(data, index * 4)))

/// <summary>
/// Asks the callback for a block, as the system would, and reads what it left.
/// </summary>
/// <param name="fake">The fake that holds the callback.</param>
/// <param name="channels">The channels of the buffer.</param>
/// <param name="frames">The frames asked for.</param>
/// <returns>The status, the samples of the block, and whether the output was flagged silent.</returns>
let ask fake channels frames =
    withList channels frames (fun list data flags ->
        let status = fake.Callback().Invoke(0n, flags, 0n, 0u, uint32 frames, list)
        status, samplesAt data (frames * channels), (Marshal.ReadInt32 flags &&& 16) <> 0)

/// <summary>
/// A source that gives the numbers 1, 2, 3 and so on, one for each sample, up to a limit, and counts its calls.
/// </summary>
/// <param name="limit">The frames it can give in all.</param>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The source, and the number of calls so far.</returns>
let counting limit channels =
    let given = ref 0
    let calls = ref 0

    { new IFrameSource with
        /// <summary>Gives the next numbers.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames given.</returns>
        member _.Fill target =
            Interlocked.Increment(&calls.contents) |> ignore
            let frames = min (target.Length / channels) (limit - given.Value)

            for index in 0 .. frames * channels - 1 do
                target[index] <- float32 (given.Value * channels + index + 1)

            given.Value <- given.Value + frames
            frames },
    (fun () -> Volatile.Read(&calls.contents))
