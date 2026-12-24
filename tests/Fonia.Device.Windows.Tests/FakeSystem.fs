module Fonia.Device.Windows.Tests.FakeSystem

open System
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support

let stereoMix =
    { Samples = IeeeFloat
      Channels = 2
      Rate = 48000
      ContainerBits = 32
      ValidBits = 32
      ChannelMask = 3u }

let builtIn =
    { EndpointId = "{0.0.0.00000000}.{aaaa0001-0000-0000-0000-000000000001}"
      Mix = stereoMix
      DefaultPeriod = 100000L
      MinimumPeriod = 30000L }

let fast = { Timing.standard with LeastWaitMilliseconds = 1; JoinMilliseconds = 3000 }

/// <summary>
/// The call a name of the fake's log stands for.
/// </summary>
/// <param name="name">The name as the log writes it.</param>
/// <returns>The call.</returns>
let callOf name =
    match name with
    | "Read" -> ReadEndpoint
    | "Activate" -> ActivateClient
    | "Supports" -> CheckFormat
    | "Initialise" -> InitialiseClient
    | "MakeEvent" -> MakeEvent
    | "BindEvent" -> BindEvent
    | "BufferFrames" -> ReadBufferSize
    | "StreamLatency" -> ReadStreamLatency
    | "OpenStream" -> OpenRenderClient
    | "Start" -> StartClient
    | "Stop" -> StopClient
    | "Reset" -> ResetClient
    | "CloseEvent" -> CloseEvent
    | "Enter" -> EnterThread
    | other -> failwith $"no call is named {other}"

/// <summary>
/// One buffer handed back to the system, as the fake saw it.
/// </summary>
type Given =
    {
        /// The frames written.
        Frames: int
        /// The flags.
        Flags: int
        /// The samples of the frames written, copied when the buffer was given back.
        Samples: float32[]
    }

/// <summary>
/// A fake of the system: its calls, the log of what was called, and the controls of what the stream answers.
/// </summary>
[<NoEquality; NoComparison>]
type Fake =
    {
        /// The calls to open a device with.
        Calls: SystemCalls
        /// The log of the calls, oldest first; a call that was made to fail ends in an exclamation mark.
        Log: unit -> string list
        /// Lets the loop's wait for the event end signalled once.
        Tick: unit -> unit
        /// Replaces the answer of a wait; the milliseconds are passed to it.
        OnWait: (int -> int) -> unit
        /// Sets what the padding call answers: the code and the frames.
        OnPadding: (unit -> struct (int * int)) -> unit
        /// Sets the code the take call answers; zero for success.
        OnTake: (unit -> int) -> unit
        /// Sets the code the give call answers.
        OnGive: (unit -> int) -> unit
        /// Changes what the system reports from now on.
        Report: Result<EndpointReading, Failure> -> unit
        /// The buffers given back so far, oldest first.
        Given: unit -> Given list
        /// Waits until the number of buffers given back reaches a count.
        AwaitGiven: int -> bool
        /// Sets what entering a thread answers.
        OnEnter: Result<ThreadScope, Failure> -> unit
        /// The lengths of buffer asked at each initialisation, oldest first, in units of a hundred nanoseconds.
        Durations: unit -> int64 list
        /// Frees the native memory of the fake.
        Free: unit -> unit
    }

/// <summary>
/// Makes a fake of the system that reports an endpoint and fails the calls it is told to.
/// </summary>
/// <param name="failing">The names of the calls that fail, as the log writes them without the exclamation mark, each with what it comes to.</param>
/// <param name="bufferFrames">The frames the buffer the system grants holds.</param>
/// <param name="reading">What the system reports at first.</param>
/// <returns>The fake.</returns>
let make failing bufferFrames reading =
    let log = ref []
    let current = ref (Ok reading)
    let ticks = new SemaphoreSlim(0)
    let waiting = ref None
    let padding = ref (fun () -> struct (0, 0))
    let taking = ref (fun () -> 0)
    let giving = ref (fun () -> 0)
    let given = ref []
    let entering = ref None
    let durations = ref []
    let channels = reading.Mix.Channels
    let memory = Marshal.AllocHGlobal(max 16 (bufferFrames * channels * 4))

    let record entry =
        lock log (fun () -> log.Value <- entry :: log.Value)

    let attempt name work =
        match List.tryFind (fun (failed, _) -> failed = name) failing with
        | Some(_, outcome) ->
            record (name + "!")
            Error { FailedCall = callOf name; Outcome = outcome }
        | None ->
            record name
            Ok(work ())

    let poison () =
        for index in 0 .. bufferFrames * channels - 1 do
            Marshal.WriteInt32(memory, index * 4, 0x7fc00000)

    let stream =
        {
            Wait =
                fun milliseconds ->
                    match waiting.Value with
                    | Some answer -> answer milliseconds
                    | None ->
                        match ticks.Wait milliseconds with
                        | true -> 0
                        | false -> 258
            Padding = fun () -> padding.Value ()
            Take =
                fun _ ->
                    match taking.Value () with
                    | 0 ->
                        poison ()
                        struct (0, memory)
                    | code -> struct (code, 0n)
            Give =
                fun frames flags ->
                    let samples = Array.init (frames * channels) (fun index -> BitConverter.Int32BitsToSingle(Marshal.ReadInt32(memory, index * 4)))
                    lock given (fun () -> given.Value <- { Frames = frames; Flags = flags; Samples = samples } :: given.Value)
                    giving.Value ()
            Wake = fun () -> ticks.Release() |> ignore
            Release = fun () -> record "ReleaseStream"
        }

    let calls =
        {
            Read =
                fun () ->
                    match attempt "Read" (fun () -> current.Value) with
                    | Ok now -> now
                    | Error failure -> Error failure
            Activate = fun () -> attempt "Activate" (fun () -> 11n)
            Supports = fun _ _ -> attempt "Supports" ignore
            Initialise =
                fun _ _ duration ->
                    durations.Value <- duration :: durations.Value
                    attempt "Initialise" ignore
            MakeEvent = fun () -> attempt "MakeEvent" (fun () -> 13n)
            BindEvent = fun _ _ -> attempt "BindEvent" ignore
            BufferFrames = fun _ -> attempt "BufferFrames" (fun () -> bufferFrames)
            StreamLatency = fun _ -> attempt "StreamLatency" (fun () -> 123456L)
            OpenStream = fun _ _ -> attempt "OpenStream" (fun () -> stream)
            Start = fun _ -> attempt "Start" ignore
            Stop = fun _ -> attempt "Stop" ignore
            Reset = fun _ -> attempt "Reset" ignore
            ReleaseClient = fun _ -> record "ReleaseClient"
            CloseEvent = fun _ -> attempt "CloseEvent" ignore
            Enter =
                fun () ->
                    match entering.Value with
                    | Some scripted ->
                        record (match scripted with
                                | Ok _ -> "Enter"
                                | Error _ -> "Enter!")
                        scripted
                    | None ->
                        match attempt "Enter" (fun () -> { Leave = (fun () -> record "Leave"); Refused = None }) with
                        | Ok scope -> Ok scope
                        | Error failure -> Error failure
            Spawn =
                fun work ->
                    record "Spawn"
                    let thread = Thread(work, IsBackground = true)
                    thread.Start()
                    { Join = fun milliseconds -> thread.Join milliseconds }
        }

    {
        Calls = calls
        Log = fun () -> lock log (fun () -> List.rev log.Value)
        Tick = fun () -> ticks.Release() |> ignore
        OnWait = fun answer -> waiting.Value <- Some answer
        OnPadding = fun answer -> padding.Value <- answer
        OnTake = fun answer -> taking.Value <- answer
        OnGive = fun answer -> giving.Value <- answer
        Report = fun now -> current.Value <- now
        Given = fun () -> lock given (fun () -> List.rev given.Value)
        AwaitGiven = fun count -> SpinWait.SpinUntil((fun () -> lock given (fun () -> List.length given.Value) >= count), 5000)
        OnEnter = fun scripted -> entering.Value <- Some scripted
        Durations = fun () -> List.rev durations.Value
        Free = fun () -> Marshal.FreeHGlobal memory
    }

let openingLog =
    [ "Read"; "Activate"; "Supports"; "Initialise"; "MakeEvent"; "BindEvent"; "BufferFrames"; "StreamLatency"; "OpenStream" ]

/// <summary>
/// Opens a device on a fake, which must open.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="request">The request.</param>
/// <returns>The opened device.</returns>
let opened fake request =
    match WindowsDevice.openTimed fast fake.Calls request with
    | Ok device -> device
    | Error fault -> failwith $"the device was refused: %A{fault}"

let automatic = Fonia.Output.Request.automatic 7UL

/// <summary>
/// A source that gives the numbers 1, 2, 3 and so on, one for each sample, up to a limit, and counts its calls and the frames it was asked for.
/// </summary>
/// <param name="limit">The frames it can give in all.</param>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The source, the number of calls so far, and the sizes of the blocks asked, in frames, oldest first.</returns>
let counting limit channels =
    let given = ref 0
    let calls = ref 0
    let asked = ref []

    { new IFrameSource with
        /// <summary>Gives the next numbers.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames given.</returns>
        member _.Fill target =
            Interlocked.Increment(&calls.contents) |> ignore
            let length = target.Length
            lock asked (fun () -> asked.Value <- length / channels :: asked.Value)
            let frames = min (length / channels) (limit - given.Value)

            for index in 0 .. frames * channels - 1 do
                target[index] <- float32 (given.Value * channels + index + 1)

            given.Value <- given.Value + frames
            frames },
    (fun () -> Volatile.Read(&calls.contents)),
    (fun () -> lock asked (fun () -> List.rev asked.Value))

/// <summary>
/// The samples the counting source gives for a count of frames from a first frame.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="first">The index of the first frame.</param>
/// <param name="frames">The frames.</param>
/// <returns>The samples, one for each sample of each frame.</returns>
let numbers channels first frames =
    Array.init (frames * channels) (fun index -> float32 (first * channels + index + 1))

/// <summary>
/// Waits until a condition holds, for at most five seconds.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Whether it held.</returns>
let eventually condition =
    SpinWait.SpinUntil((fun () -> condition ()), 5000)
