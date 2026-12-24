module Fonia.Device.Linux.Tests.FakeAlsa

open System
open System.Runtime.InteropServices
open System.Threading
open Fonia.Device
open Fonia.Device.Linux

/// <summary>
/// What the fake does with one write.
/// </summary>
type WriteStep =
    | TakeAll
    | TakeFrames of frames: int
    | Fail of code: int

/// <summary>
/// What the fake of ALSA's calls answers.
/// </summary>
type AlsaScript =
    {
        /// The answer to the probe.
        ProbeAnswer: Result<Capabilities, AlsaFailure>
        /// The answer to the opening.
        OpenAnswer: Result<unit, AlsaFailure>
        /// The rate, channels, period and buffer the fake gives whatever it was asked, when set.
        GivenOverride: (int * int * int * int) option
        /// What the first writes do, in order; every later write takes everything.
        Steps: WriteStep list
        /// What a recovery answers.
        RecoverAnswer: int
        /// What the delay of the device answers: the frames or a negative errno.
        DelayAnswer: int
        /// What holds the recovery until it is set, when there is one.
        RecoverWaits: ManualResetEventSlim option
        /// What holds the first write until it is set, when there is one.
        WriteWaits: ManualResetEventSlim option
        /// The answer to the drop.
        DropAnswer: Result<unit, AlsaFailure>
        /// The answer to the close.
        CloseAnswer: Result<unit, AlsaFailure>
    }

/// <summary>
/// A fake of ALSA's calls and what it saw.
/// </summary>
[<NoEquality; NoComparison>]
type FakeAlsa =
    {
        /// The calls to give the backend.
        AlsaCalls: AlsaCalls
        /// What was called, oldest first.
        Log: unit -> string list
        /// Every sample the fake was handed, in order, up to a million.
        Heard: unit -> float32[]
        /// The asks of every opening, oldest first.
        Asks: unit -> AlsaAsk list
        /// The threads that run ahead of others now.
        Raised: unit -> int
    }

let capabilities =
    {
        LowestRate = 8000
        HighestRate = 192000
        MostChannels = 2
    }

let alsaWorking =
    {
        ProbeAnswer = Ok capabilities
        OpenAnswer = Ok()
        GivenOverride = None
        Steps = []
        RecoverAnswer = 0
        DelayAnswer = 0
        RecoverWaits = None
        WriteWaits = None
        DropAnswer = Ok()
        CloseAnswer = Ok()
    }

/// <summary>
/// A failure of an ALSA call that came to a status.
/// </summary>
/// <param name="call">The call.</param>
/// <param name="status">The status.</param>
/// <returns>The failure.</returns>
let alsaFailing call status =
    { FailedAlsaCall = call; AlsaOutcome = AlsaReturned status }

/// <summary>
/// Makes a fake for a script.
/// </summary>
/// <param name="script">What it answers.</param>
/// <returns>The fake.</returns>
let makeAlsa script =
    let gate = obj ()
    let log = ref []
    let heard = ResizeArray<float32>()
    let asks = ref []
    let channels = ref 2
    let writes = ref 0
    let raised = ref 0

    let note text =
        lock gate (fun () -> log.Value <- text :: log.Value)

    let calls =
        {
            Probe =
                fun name ->
                    note $"probe:{name}"
                    script.ProbeAnswer
            Open =
                fun name ask ->
                    note $"open:{name}:{ask.PcmRate}/{ask.PcmChannels}/{defaultArg ask.PeriodAsked 0}/{defaultArg ask.BufferAsked 0}"
                    lock gate (fun () -> asks.Value <- ask :: asks.Value)

                    script.OpenAnswer
                    |> Result.map (fun () ->
                        let rate, given, period, buffer =
                            defaultArg script.GivenOverride (ask.PcmRate, ask.PcmChannels, defaultArg ask.PeriodAsked 480, defaultArg ask.BufferAsked 1920)

                        channels.Value <- given

                        {
                            Pcm = 5n
                            PcmRateGiven = rate
                            PcmChannelsGiven = given
                            PeriodGiven = period
                            BufferGiven = buffer
                        })
            Write =
                fun _ address frames ->
                    script.WriteWaits |> Option.iter (fun held -> held.Wait 10000 |> ignore)
                    let index = lock gate (fun () -> writes.Value <- writes.Value + 1; writes.Value - 1)

                    let step =
                        match List.tryItem index script.Steps with
                        | Some step -> step
                        | None -> TakeAll

                    match step with
                    | Fail code -> code
                    | TakeAll
                    | TakeFrames _ ->
                        let taken =
                            match step with
                            | TakeFrames count -> min count frames
                            | _ -> frames

                        let samples = Array.zeroCreate<float32> (taken * channels.Value)
                        Marshal.Copy(address, samples, 0, samples.Length)

                        lock gate (fun () ->
                            match heard.Count < 1000000 with
                            | true -> heard.AddRange samples
                            | false -> ())

                        Thread.Sleep 1
                        taken
            Recover =
                fun _ code ->
                    note $"recover:{code}"
                    script.RecoverWaits |> Option.iter (fun held -> held.Wait 10000 |> ignore)
                    script.RecoverAnswer
            Delay = fun _ -> script.DelayAnswer
            Drop =
                fun _ ->
                    note "drop"
                    script.DropAnswer
            Close =
                fun _ ->
                    note "close"
                    script.CloseAnswer
            Urgency =
                { Urgency.none with
                    Raise =
                        fun () ->
                            Interlocked.Increment(&raised.contents) |> ignore
                            true
                    Lower = fun () -> Interlocked.Decrement(&raised.contents) |> ignore }
        }

    {
        AlsaCalls = calls
        Log = fun () -> lock gate (fun () -> List.rev log.Value)
        Heard = fun () -> lock gate (fun () -> heard.ToArray())
        Asks = fun () -> lock gate (fun () -> List.rev asks.Value)
        Raised = fun () -> Volatile.Read(&raised.contents)
    }
