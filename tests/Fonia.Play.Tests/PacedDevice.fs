module Fonia.Play.Tests.PacedDevice

open System
open System.Threading
open Xunit
open Fonia
open Fonia.Output
open Fonia.Device

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or built by another path.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// What a paced device heard.
/// </summary>
[<NoEquality; NoComparison>]
type Pacing =
    {
        /// The backend that opens the device.
        Backend: Backend
        /// The frames the source gave, in order, read at any time.
        Heard: unit -> float32[]
        /// How many times the device was opened.
        Opened: unit -> int
        /// How many times the device was released.
        Released: unit -> int
    }

/// <summary>
/// A backend of a device that, once started, asks its source for a block of 512 frames every millisecond on a thread of its own and keeps the frames the source gave, as a real device pulls.
/// </summary>
/// <param name="rate">The rate the device offers and grants, in hertz.</param>
/// <param name="giving">Whether the device takes the frames: a device that never asks stalls the playing.</param>
/// <returns>The pacing.</returns>
let paced rate giving =
    let destination =
        { RatesOffered = OnlyRate rate
          NaturalRate = rate
          ChannelsOffered = 1
          NaturalChannels = 1
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    let heard = ResizeArray<float32>()
    let opened = ref 0
    let released = ref 0

    let openIt request =
        Interlocked.Increment(&opened.contents) |> ignore
        let halt = ref false
        let worker = ref None
        let granted = Request.grant request destination

        let device =
            { new IDevice with
                /// <summary>What the device offers.</summary>
                member _.Offered = destination
                /// <summary>The grant.</summary>
                member _.Granted = granted
                /// <summary>Started when a thread runs.</summary>
                /// <returns>The state.</returns>
                member _.State() =
                    match worker.Value with
                    | Some _ -> Started
                    | None -> Stopped

                /// <summary>Starts the thread that pulls.</summary>
                /// <param name="source">Where the frames come from.</param>
                /// <returns>Unit.</returns>
                member _.Start source =
                    let buffer = Array.zeroCreate<float32> 512

                    let thread =
                        Thread(fun () ->
                            while giving && not (Volatile.Read(&halt.contents)) do
                                let given = source.Fill(Span<float32>(buffer))

                                lock heard (fun () -> heard.AddRange(Array.sub buffer 0 given))
                                Thread.Sleep 1)

                    worker.Value <- Some thread
                    thread.Start()
                    Ok()

                /// <summary>Ends the thread.</summary>
                /// <returns>Unit.</returns>
                member _.Stop() =
                    Volatile.Write(&halt.contents, true)
                    worker.Value |> Option.iter (fun thread -> thread.Join())
                    worker.Value <- None
                    Ok()

                /// <summary>A paced device raises no events.</summary>
                /// <returns>None.</returns>
                member _.TakeEvents() = []

                /// <summary>What the device holds of the sound it was handed.</summary>
                /// <returns>The reading.</returns>
                member _.Ahead() = PlaysAsAsked
                /// <summary>The platform's means to run a thread ahead of others.</summary>
                /// <param name="frames">The frames of a turn.</param>
                /// <returns>The means.</returns>
                member _.Urgency _ = Urgency.none
                /// <summary>A paced device reports no latency.</summary>
                /// <returns>LatencyNotReported.</returns>
                member _.Latency() = LatencyNotReported }

        Ok
            { Playing = device
              FramesPlayed = fun () -> int64 (lock heard (fun () -> heard.Count))
              Levels = snd (Metering.observed device)
              Poll = ignore
              Release = fun () -> Interlocked.Increment(&released.contents) |> ignore }

    { Backend = { Open = openIt }
      Heard = fun () -> lock heard (fun () -> heard.ToArray())
      Opened = fun () -> Volatile.Read(&opened.contents)
      Released = fun () -> Volatile.Read(&released.contents) }

/// <summary>
/// A backend of a device that takes the start, never asks for a frame, and reports the state it is given: a device that ends while it is asked to play.
/// </summary>
/// <param name="rate">The rate the device offers and grants, in hertz.</param>
/// <param name="state">The state it reports, once started.</param>
/// <returns>The backend.</returns>
let endingAs rate state =
    let destination =
        { RatesOffered = OnlyRate rate
          NaturalRate = rate
          ChannelsOffered = 1
          NaturalChannels = 1
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    let openIt request =
        let granted = Request.grant request destination

        let device =
            { new IDevice with
                /// <summary>What the device offers.</summary>
                member _.Offered = destination
                /// <summary>The grant.</summary>
                member _.Granted = granted
                /// <summary>The state it was given.</summary>
                /// <returns>The state.</returns>
                member _.State() = state
                /// <summary>Takes the start and asks for nothing.</summary>
                /// <param name="source">Where the frames come from.</param>
                /// <returns>Unit.</returns>
                member _.Start _ = Ok()
                /// <summary>Takes the stop.</summary>
                /// <returns>Unit.</returns>
                member _.Stop() = Ok()
                /// <summary>Raises no events.</summary>
                /// <returns>None.</returns>
                member _.TakeEvents() = []
                /// <summary>What the device holds of the sound it was handed.</summary>
                /// <returns>The reading.</returns>
                member _.Ahead() = PlaysAsAsked
                /// <summary>The platform's means to run a thread ahead of others.</summary>
                /// <param name="frames">The frames of a turn.</param>
                /// <returns>The means.</returns>
                member _.Urgency _ = Urgency.none
                /// <summary>Reports no latency.</summary>
                /// <returns>LatencyNotReported.</returns>
                member _.Latency() = LatencyNotReported }

        Ok
            { Playing = device
              Levels = snd (Metering.observed device)
              FramesPlayed = fun () -> 0L
              Poll = ignore
              Release = ignore }

    { Open = openIt }

/// <summary>
/// The bit patterns of samples, so that a comparison is bit for bit.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let patternsOf samples = Array.map BitConverter.SingleToUInt32Bits samples
