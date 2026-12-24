module Fonia.Device.CoreAudio.Tests.FakeSystem

open System
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let builtIn =
    {
        DeviceId = 113u
        NominalRate = 44100.0
        OutputChannels = 2
        BufferFrames = 512
        LatencyFrames = 16
        SafetyOffsetFrames = 93
        Alive = true
    }

/// <summary>
/// A fake of the system: its calls, the log of what was called, the delegates it was given, and a way to change what it reports.
/// </summary>
[<NoEquality; NoComparison>]
type Fake =
    {
        /// The calls to open a device with.
        Calls: SystemCalls
        /// The log of the calls, oldest first; a call that was made to fail ends in an exclamation mark.
        Log: unit -> string list
        /// The function the backend gave the queue for the buffers it has done with.
        Callback: unit -> BufferReturned
        /// The listener the backend gave the properties.
        Listener: unit -> PropertyListener
        /// Whether the function the backend gave the queue is still alive, as a collector sees it: the fake keeps no reference to it but a weak one.
        CallbackAlive: unit -> bool
        /// Lets go of the fake's own reference to the callback, so that only the backend's keeps it alive.
        ForgetCallback: unit -> unit
        /// Changes what the system reports from now on.
        Report: DeviceReading -> unit
        /// Makes the next reads of the device fail with an outcome.
        Unreadable: Outcome -> unit
        /// Sets the sample time of the queue that is heard; before the first, the queue has no time to tell.
        Hear: float -> unit
        /// The status the queue answers a buffer with from now on.
        Answer: int -> unit
        /// The buffers the queue has taken, oldest first, each with the sample time it was asked to begin at, not a number when none was.
        Taken: unit -> (nativeint * float) list
    }

/// <summary>
/// The name of a watch in the log.
/// </summary>
/// <param name="watch">The watch.</param>
/// <returns>The name.</returns>
let private nameOfWatch watch =
    match watch with
    | WatchDefaultOutput -> "default"
    | WatchAlive device -> $"alive {device}"
    | WatchRate device -> $"rate {device}"
    | WatchFormat stream -> $"format {stream}"

/// <summary>
/// Makes a fake of the system that reports a device and fails the calls it is told to.
/// </summary>
/// <param name="failing">The names of the calls that fail, as the log writes them without the exclamation mark, each with what it comes to.</param>
/// <param name="reading">What the system reports at first.</param>
/// <returns>The fake.</returns>
let make failing reading =
    let log = ref []
    let current = ref (Ok reading)
    let callback = ref None
    let weak = ref None
    let listener = ref None
    let heard = ref Double.NaN
    let answer = ref 0
    let ends = ref 0.0
    let taken = ref []
    let width = ref 1
    let keeping = ref false

    let record entry =
        lock log (fun () -> log.Value <- entry :: log.Value)

    let attempt call name work =
        match List.tryFind (fun (failed, _) -> failed = name) failing with
        | Some(_, outcome) ->
            record (name + "!")
            Error { FailedCall = call; Outcome = outcome }
        | None ->
            record name
            Ok(work ())

    let calls =
        {
            Read =
                fun () ->
                    match attempt ReadDefaultOutput "Read" (fun () -> current.Value) with
                    | Ok now -> now
                    | Error failure -> Error failure
            New =
                fun rate channels delegate' ->
                    attempt NewQueue $"New {rate} {channels}" (fun () ->
                        callback.Value <- Some delegate'
                        weak.Value <- Some(WeakReference delegate')
                        width.Value <- channels
                        7n)
            Allocate =
                fun _ bytes ->
                    attempt AllocateBuffer $"Allocate {bytes}" (fun () ->
                        let buffer = Marshal.AllocHGlobal(40 + bytes)
                        Marshal.WriteInt32(buffer, 0, bytes)
                        Marshal.WriteIntPtr(buffer, 8, buffer + 40n)
                        Marshal.WriteInt64(buffer, 24, 0L)
                        buffer)
            Enqueue =
                fun _ buffer start ->
                    match answer.Value with
                    | 0 ->
                        let begins = if Double.IsNaN start then ends.Value else start
                        ends.Value <- begins + float (Marshal.ReadInt32(buffer, 16) / (4 * width.Value))
                        Marshal.WriteInt32(buffer, 32, 1)

                        match keeping.Value with
                        | true -> taken.Value <- (buffer, start) :: taken.Value
                        | false -> ()

                        struct (0, begins)
                    | refused -> struct (refused, 0.0)
            Now =
                fun _ ->
                    match Double.IsNaN heard.Value with
                    | true -> struct (-66678, 0.0)
                    | false -> struct (0, heard.Value)
            Start = fun _ -> attempt StartQueue "Start" ignore
            Stop = fun _ -> attempt StopQueue "Stop" ignore
            Dispose = fun _ -> attempt DisposeQueue "Dispose" ignore
            Urgency =
                fun milliseconds ->
                    { Urgency.none with
                        Raise =
                            fun () ->
                                record $"Raise {milliseconds}"
                                true
                        Lower = fun () -> record "Lower" }
            Listen = fun watch handler -> attempt AddListener $"Listen {nameOfWatch watch}" (fun () -> listener.Value <- Some handler)
            Unlisten = fun watch _ -> attempt RemoveListener $"Unlisten {nameOfWatch watch}" ignore
        }

    {
        Calls = calls
        Log = fun () -> lock log (fun () -> List.rev log.Value)
        Callback = fun () -> Option.get callback.Value
        Listener = fun () -> Option.get listener.Value
        CallbackAlive = fun () -> weak.Value |> Option.exists _.IsAlive
        ForgetCallback = fun () -> callback.Value <- None
        Report = fun now -> current.Value <- Ok now
        Hear =
            fun time ->
                heard.Value <- time
                keeping.Value <- true
        Answer = fun status -> answer.Value <- status
        Taken = fun () -> List.rev taken.Value
        Unreadable = fun outcome -> current.Value <- Error { FailedCall = ReadDefaultOutput; Outcome = outcome }
    }

let openingLog =
    [ "Read"; "New 44100 2"; "Listen default"; "Listen alive 113"; "Listen rate 113" ]

/// <summary>
/// Opens a device on a fake with a queue that has no buffer of its own, so that every block is one the test gives back.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="request">The request.</param>
/// <returns>What the opening comes to.</returns>
let openBare fake request =
    CoreAudioDevice.openShaped (fun _ _ -> { FramesEach = 0; Buffers = 0 }) fake.Calls request

/// <summary>
/// Opens a device on a fake, which must open.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="request">The request.</param>
/// <returns>The opened device.</returns>
let opened fake request =
    match openBare fake request with
    | Ok device -> device
    | Error fault -> failwith $"the device was refused: %A{fault}"

let automatic = Fonia.Output.Request.automatic 7UL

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
/// A buffer of a queue in native memory, as the system gives one back: its size in bytes, the address of its data, the bytes used and the program's own eight bytes. Behind them is a place where the fake notes that it took the buffer.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="frames">The frames the buffer holds.</param>
/// <param name="work">What is done with the address of the buffer and of its data.</param>
/// <returns>What the work returns.</returns>
let withBuffer channels frames work =
    let bytes = frames * channels * 4
    let data = Marshal.AllocHGlobal(max 4 bytes)
    let buffer = Marshal.AllocHGlobal 40

    try
        for index in 0 .. bytes / 4 - 1 do
            Marshal.WriteInt32(data, index * 4, 0x7fc00000)

        for index in 0..9 do
            Marshal.WriteInt32(buffer, index * 4, 0)

        Marshal.WriteInt32(buffer, 0, bytes)
        Marshal.WriteIntPtr(buffer, 8, data)
        work buffer data
    finally
        Marshal.FreeHGlobal buffer
        Marshal.FreeHGlobal data

/// <summary>
/// Gives a buffer back to the backend, as the system would, and reads what is played for it: what the backend left when it handed the buffer over again, and silence when it kept it.
/// </summary>
/// <param name="fake">The fake that holds the function.</param>
/// <param name="channels">The channels of the buffer.</param>
/// <param name="frames">The frames the buffer holds.</param>
/// <returns>Zero, since the function answers nothing; the samples played; and whether they are all silent.</returns>
let ask fake channels frames =
    withBuffer channels frames (fun buffer data ->
        fake.Callback().Invoke(0n, 7n, buffer)

        let played =
            match Marshal.ReadInt32(buffer, 32) with
            | 1 ->
                same (frames * channels * 4) (Marshal.ReadInt32(buffer, 16))
                samplesAt data (frames * channels)
            | _ -> Array.zeroCreate (frames * channels)

        0, played, Array.forall (fun sample -> sample = 0.0f) played)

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
