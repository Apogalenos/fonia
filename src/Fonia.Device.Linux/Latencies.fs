namespace Fonia.Device.Linux

open Fonia.Device

module Latencies =

    [<Literal>]
    let noDelayYet = System.Int32.MinValue

    /// <summary>
    /// What a PulseAudio reading of a stream's latency reports.
    /// </summary>
    /// <param name="reading">The library's reading.</param>
    /// <returns>Not yet known before timing arrives, not reported for a released stream or a refused figure, or the latency in seconds.</returns>
    let ofPulse reading =
        match reading with
        | NoTimingYet -> LatencyNotYetKnown
        | StreamReleased -> LatencyNotReported
        | Microseconds microseconds ->
            Latency.create [ { Covers = Stream; Amount = InSeconds(float microseconds / 1000000.0) } ]
            |> function
                | Ok latency -> LatencyReported latency
                | Error NoFigure
                | Error(FigureNotPositive _)
                | Error(FigureNotFinite _) -> LatencyNotReported

    /// <summary>
    /// What an ALSA delay reports.
    /// </summary>
    /// <param name="delay">The frames between the last frame written and the one playing, a negative errno, or the value that says no delay is known yet.</param>
    /// <returns>Not yet known for the sentinel, not reported for zero or a negative errno, or the latency in frames.</returns>
    let ofAlsa delay =
        match delay with
        | delay when delay = noDelayYet -> LatencyNotYetKnown
        | delay when delay > 0 ->
            Latency.create [ { Covers = Stream; Amount = InFrames delay } ]
            |> function
                | Ok latency -> LatencyReported latency
                | Error NoFigure
                | Error(FigureNotPositive _)
                | Error(FigureNotFinite _) -> LatencyNotReported
        | _ -> LatencyNotReported
