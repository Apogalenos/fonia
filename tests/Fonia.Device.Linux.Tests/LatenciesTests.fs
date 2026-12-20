module Fonia.Device.Linux.Tests.LatenciesTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// The figures of an answer that reported a latency, or nothing when it reported none.
/// </summary>
/// <param name="answer">The answer.</param>
/// <returns>The figures, or nothing when no latency was reported.</returns>
let figuresReported answer =
    match answer with
    | LatencyReported latency -> Some(Latency.figures latency)
    | LatencyNotReported -> None
    | LatencyNotYetKnown -> None

/// <summary>
/// A PulseAudio reading with no timing yet is not yet known and a released stream reports no latency.
/// </summary>
[<Fact>]
let ``a PulseAudio reading with no timing yet is not yet known and a released stream reports no latency`` () =
    same LatencyNotYetKnown (Latencies.ofPulse NoTimingYet)
    same LatencyNotReported (Latencies.ofPulse StreamReleased)

/// <summary>
/// A PulseAudio reading in microseconds reports one figure of the stream in seconds.
/// </summary>
[<Fact>]
let ``a PulseAudio reading in microseconds reports one figure of the stream in seconds`` () =
    same
        (Some [ { Covers = Stream; Amount = InSeconds 0.02 } ])
        (figuresReported (Latencies.ofPulse (Microseconds 20000L)))
    same
        (Some [ { Covers = Stream; Amount = InSeconds 0.000001 } ])
        (figuresReported (Latencies.ofPulse (Microseconds 1L)))

/// <summary>
/// A PulseAudio reading of zero or a negative number of microseconds reports no latency.
/// </summary>
[<Fact>]
let ``a PulseAudio reading of zero or a negative number of microseconds reports no latency`` () =
    same LatencyNotReported (Latencies.ofPulse (Microseconds 0L))
    same LatencyNotReported (Latencies.ofPulse (Microseconds -5L))
    same LatencyNotReported (Latencies.ofPulse (Microseconds Int64.MinValue))

/// <summary>
/// The largest PulseAudio reading of microseconds is a huge positive figure and is reported.
/// </summary>
[<Fact>]
let ``the largest PulseAudio reading of microseconds is a huge positive figure and is reported`` () =
    match Latencies.ofPulse (Microseconds Int64.MaxValue) with
    | LatencyReported latency ->
        let figures = Latency.figures latency
        same 1 (List.length figures)
        same [ Stream ] (figures |> List.map _.Covers)

        let positive =
            figures
            |> List.forall (function
                | { Amount = InSeconds seconds } -> seconds > 0.0
                | { Amount = InFrames _ } -> false)

        same true positive
    | LatencyNotReported
    | LatencyNotYetKnown -> Assert.Fail "expected the largest positive reading to be reported"

/// <summary>
/// An ALSA delay with no delay yet is not yet known and zero or a negative errno reports no latency.
/// </summary>
[<Fact>]
let ``an ALSA delay with no delay yet is not yet known and zero or a negative errno reports no latency`` () =
    same LatencyNotYetKnown (Latencies.ofAlsa Latencies.noDelayYet)
    same LatencyNotReported (Latencies.ofAlsa 0)
    same LatencyNotReported (Latencies.ofAlsa -1)
    same LatencyNotReported (Latencies.ofAlsa -32)

/// <summary>
/// A positive ALSA delay reports one figure of the stream in frames.
/// </summary>
[<Fact>]
let ``a positive ALSA delay reports one figure of the stream in frames`` () =
    same (Some [ { Covers = Stream; Amount = InFrames 1 } ]) (figuresReported (Latencies.ofAlsa 1))
    same (Some [ { Covers = Stream; Amount = InFrames 960 } ]) (figuresReported (Latencies.ofAlsa 960))
    same (Some [ { Covers = Stream; Amount = InFrames 2147483647 } ]) (figuresReported (Latencies.ofAlsa Int32.MaxValue))
