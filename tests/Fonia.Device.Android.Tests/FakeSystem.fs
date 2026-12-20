module Fonia.Device.Android.Tests.FakeSystem

open System
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Output
open Fonia.Device.Android

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let emulator =
    {
        StreamRate = 48000
        StreamChannels = 2
        StreamEncoding = Some FloatingPoint32
        FramesPerBurst = 1058
        BufferSize = 2116
        BufferCapacity = 4232
        StreamPerformance = PerformanceNone
        StreamSharing = Shared
    }

let automatic = Request.automatic 7UL

/// <summary>
/// A fake of the system: its calls, the log of what was called, what it was handed to write and a way to change what it reports.
/// </summary>
[<NoEquality; NoComparison>]
type Fake =
    {
        /// The calls to open a stream with.
        Calls: SystemCalls
        /// The log of the calls, oldest first, with a call that was made to fail ending in an exclamation mark; writes are not logged.
        Log: unit -> string list
        /// Every byte the system took, in order.
        Heard: unit -> byte[]
        /// The number of writes called.
        Writes: unit -> int
        /// The bytes the thread of the writes had allocated when each write was called, in order.
        AllocatedAtWrite: unit -> int64[]
        /// The identifiers of the managed threads that called the system's prioritise and write.
        Threads: unit -> int list
        /// Changes the count of underruns the system reports from now on.
        Underrun: int -> unit
        /// Lets every write return nothing from now on, as a device that has stopped taking frames does.
        Park: unit -> unit
        /// Lets the system take that many more frames, up to the capacity the fake was made with.
        Allow: int -> unit
    }

/// <summary>
/// The calls of the system that a route stands for when one of its calls fails.
/// </summary>
type Names =
    {
        /// The call that opens the stream.
        OpenCall: Call
        /// The call that starts the stream.
        StartCall: Call
        /// The call that stops the stream.
        StopCall: Call
        /// The call that closes the stream.
        CloseCall: Call
    }

let aaudioNames =
    {
        OpenCall = OpenStream
        StartCall = StartStream
        StopCall = StopStream
        CloseCall = CloseStream
    }

let trackNames =
    {
        OpenCall = BuildTrack
        StartCall = PlayTrack
        StopCall = PauseTrack
        CloseCall = ReleaseTrack
    }

/// <summary>
/// Makes a fake of the system whose failed calls are named by the route it stands for.
/// </summary>
/// <param name="names">The calls the route makes to open, start, stop and close a stream.</param>
/// <param name="facts">What the stream reports.</param>
/// <param name="failing">The calls that fail, each with what it comes to.</param>
/// <param name="reply">The frames the write of an index takes, from the index of the write and the frames offered: a number from zero to the frames offered, or a negative result code.</param>
/// <param name="capacity">The most frames the fake can ever keep.</param>
/// <param name="allowance">The frames the fake takes before it parks, until it is allowed more: every later write returns nothing after a short sleep, so the writing thread idles until a stop.</param>
/// <returns>The fake.</returns>
let makeNamed names facts failing reply capacity allowance =
    let log = ref []
    let width = SampleEncoding.bytesPerSample (Option.defaultValue FloatingPoint32 facts.StreamEncoding) * facts.StreamChannels
    let heard = Array.zeroCreate<byte> (capacity * width + 1)
    let allowed = ref (allowance * width + 1)
    let heardLength = ref 0
    let writes = ref 0
    let allocated = Array.zeroCreate<int64> 100000
    let threads = ref []
    let underruns = ref 0
    let parked = ref false

    let record entry =
        lock log (fun () -> log.Value <- entry :: log.Value)

    let fails name =
        failing |> List.tryFind (fun (called, _) -> called = name) |> Option.map snd

    let answer name call result =
        match fails name with
        | Some outcome ->
            record (name + "!")
            Error { FailedCall = call; Outcome = outcome }
        | None ->
            record name
            Ok result

    let calls =
        {
            Open = fun _ -> answer "open" names.OpenCall 1n
            Read =
                fun _ ->
                    record "read"
                    facts
            Start = fun _ -> answer "start" names.StartCall ()
            Write =
                fun _ bytes offset frames _ ->
                    let index = writes.Value
                    writes.Value <- index + 1

                    match index < allocated.Length with
                    | true -> allocated.[index] <- GC.GetAllocatedBytesForCurrentThread()
                    | false -> ()

                    match Volatile.Read(&parked.contents) || int64 heardLength.Value + int64 (frames * width) > int64 (min allowed.Value heard.Length) with
                    | true ->
                        Thread.Sleep 1
                        0
                    | false ->
                        match reply index frames with
                        | refused when refused <= 0 ->
                            Thread.Sleep 1
                            refused
                        | taken ->
                            Buffer.BlockCopy(bytes, offset, heard, heardLength.Value, taken * width)
                            heardLength.Value <- heardLength.Value + taken * width
                            taken
            Stop = fun _ -> answer "stop" names.StopCall ()
            UnderrunCount = fun _ -> underruns.Value
            Resize =
                fun _ size ->
                    record $"resize {size}"
                    size
            Close = fun _ -> answer "close" names.CloseCall ()
            Prioritise =
                fun () ->
                    lock threads (fun () -> threads.Value <- Environment.CurrentManagedThreadId :: threads.Value)
                    record "prioritise"
        }

    {
        Calls = calls
        Log = fun () -> lock log (fun () -> List.rev log.Value)
        Heard = fun () -> Array.sub heard 0 heardLength.Value
        Writes = fun () -> writes.Value
        AllocatedAtWrite = fun () -> Array.sub allocated 0 (min writes.Value allocated.Length)
        Threads = fun () -> lock threads (fun () -> List.rev threads.Value)
        Underrun = fun count -> underruns.Value <- count
        Park = fun () -> Volatile.Write(&parked.contents, true)
        Allow = fun frames -> Volatile.Write(&allowed.contents, min heard.Length (Volatile.Read(&allowed.contents) + frames * width))
    }

/// <summary>
/// Makes a fake of the system for the AAudio route.
/// </summary>
/// <param name="facts">What the stream reports.</param>
/// <param name="failing">The calls that fail, each with what it comes to.</param>
/// <param name="reply">The frames the write of an index takes, from the index of the write and the frames offered: a number from zero to the frames offered, or a negative result code.</param>
/// <param name="capacity">The most frames the fake can ever keep.</param>
/// <param name="allowance">The frames the fake takes before it parks, until it is allowed more: every later write returns nothing after a short sleep, so the writing thread idles until a stop.</param>
/// <returns>The fake.</returns>
let makeWith facts failing reply capacity allowance = makeNamed aaudioNames facts failing reply capacity allowance

/// <summary>
/// Makes a fake of the system that takes up to a room of frames and then parks.
/// </summary>
/// <param name="facts">What the stream reports.</param>
/// <param name="failing">The calls that fail, each with what it comes to.</param>
/// <param name="reply">The frames the write of an index takes, from the index of the write and the frames offered.</param>
/// <param name="room">The most frames the fake takes before it parks.</param>
/// <returns>The fake.</returns>
let make facts failing reply room = makeWith facts failing reply room room

/// <summary>
/// A fake that takes every write whole, up to a room of frames.
/// </summary>
/// <param name="facts">What the stream reports.</param>
/// <param name="room">The most frames it takes.</param>
/// <returns>The fake.</returns>
let takingAll facts room = make facts [] (fun _ frames -> frames) room

/// <summary>
/// The sample of a frame and channel of the test stream, a number a float32 holds exactly.
/// </summary>
/// <param name="denominator">The power of two it is divided by.</param>
/// <param name="frame">The frame's index in the stream.</param>
/// <param name="channel">The channel.</param>
/// <returns>The sample.</returns>
let sampleAt denominator frame channel =
    float32 ((frame * 7 + channel * 3) % 2001 - 1000) / denominator

/// <summary>
/// A source that gives the test stream, a fixed number of frames in each call at most, and counts its calls.
/// </summary>
/// <param name="denominator">The power of two the samples are divided by.</param>
/// <param name="channels">The channels of a frame.</param>
/// <param name="most">The most frames it gives in one call.</param>
/// <returns>The source, and the function that reads the count of its calls.</returns>
let ramp denominator channels most =
    let position = ref 0
    let calls = ref 0

    let source =
        { new IFrameSource with
            /// <summary>Gives the next frames of the ramp.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                calls.Value <- calls.Value + 1
                let given = min most (target.Length / channels)

                for frame in 0 .. given - 1 do
                    for channel in 0 .. channels - 1 do
                        target[frame * channels + channel] <- sampleAt denominator (position.Value + frame) channel

                position.Value <- position.Value + given
                given }

    source, (fun () -> Volatile.Read(&calls.contents))

/// <summary>
/// Waits until a condition holds, for at most twenty seconds.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Whether it held.</returns>
let eventually condition =
    let deadline = DateTime.UtcNow.AddSeconds 20.0

    let rec look () =
        match condition (), DateTime.UtcNow > deadline with
        | true, _ -> true
        | false, true -> false
        | false, false ->
            Thread.Sleep 1
            look ()

    look ()

/// <summary>
/// Opens a stream through a fake and fails the test when it does not open.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="request">What the caller asks for.</param>
/// <returns>The opened stream.</returns>
let opened fake request =
    match AaudioDevice.openWith fake.Calls request with
    | Ok stream -> stream
    | Error fault -> failwith $"opening failed: %A{fault}"
