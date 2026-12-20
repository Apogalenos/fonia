module Fonia.Device.Tests.LatencyTests

open Xunit
open FsCheck.Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport

/// <summary>
/// A figure.
/// </summary>
/// <param name="covers">What it covers.</param>
/// <param name="amount">How much.</param>
/// <returns>The figure.</returns>
let private figure covers amount = { Covers = covers; Amount = amount }

/// <summary>
/// No figure is no latency.
/// </summary>
[<Fact>]
let ``a latency without a figure is refused`` () =
    same (Error NoFigure) (Latency.create [])

/// <summary>
/// The edges of a figure in frames.
/// </summary>
[<Fact>]
let ``a figure in frames below one is refused and one frame is taken`` () =
    same (Error(FigureNotPositive(figure Buffer (InFrames 0)))) (Latency.create [ figure Buffer (InFrames 0) ])
    same (Error(FigureNotPositive(figure Device (InFrames -5)))) (Latency.create [ figure Buffer (InFrames 4); figure Device (InFrames -5) ])
    same true (Latency.create [ figure Buffer (InFrames 1) ] |> Result.isOk)

/// <summary>
/// The edges of a figure in seconds.
/// </summary>
[<Fact>]
let ``a figure in seconds that is zero, negative, infinite or not a number is refused`` () =
    same (Error(FigureNotPositive(figure Stream (InSeconds 0.0)))) (Latency.create [ figure Stream (InSeconds 0.0) ])
    same (Error(FigureNotPositive(figure Stream (InSeconds -0.01)))) (Latency.create [ figure Stream (InSeconds -0.01) ])
    same (Error(FigureNotFinite(figure Stream (InSeconds infinity)))) (Latency.create [ figure Stream (InSeconds infinity) ])
    same true (match Latency.create [ figure Stream (InSeconds nan) ] with Error(FigureNotFinite _) -> true | _ -> false)

/// <summary>
/// The figures are kept in order and summed in frames by hand.
/// </summary>
[<Fact>]
let ``the latency keeps its figures and counts them in frames at a rate`` () =
    let figures = [ figure Buffer (InFrames 512); figure Device (InSeconds 0.003); figure SafetyOffset (InFrames 24); figure Stream (InSeconds 0.0105) ]

    match Latency.create figures with
    | Ok latency ->
        same figures (Latency.figures latency)
        same (512 + 24 + 648) (Latency.frames 48000 latency)
    | Error refusal -> Assert.Fail $"refused with %A{refusal}"

/// <summary>
/// Any positive finite figures make a latency of more frames than its frame figure.
/// </summary>
/// <param name="frames">Any integer, taken to a positive frame count.</param>
/// <param name="millis">Any integer, taken to a positive number of milliseconds.</param>
/// <returns>True when the count is more than the frames.</returns>
[<Property>]
let ``a latency of positive finite figures counts at least its figures in frames`` frames millis =
    let count = 1 + abs (frames % 100000)
    let seconds = float (1 + abs (millis % 5000)) / 1000.0

    match Latency.create [ figure Buffer (InFrames count); figure Device (InSeconds seconds) ] with
    | Ok latency -> Latency.frames 44100 latency > count
    | Error _ -> false
