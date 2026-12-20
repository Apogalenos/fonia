module Fonia.Flow.Tests.SketchTests

open Xunit
open Fonia.Primitives
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.Meaning

/// <summary>
/// The sketch of a flow in hertz at 48 000 hertz, as text or the refusal.
/// </summary>
/// <param name="window">The seconds of the window.</param>
/// <param name="columns">The count of columns.</param>
/// <param name="flow">The flow.</param>
/// <returns>The text or the refusal.</returns>
let private sketched window columns flow = Flow.sketch UnitName.hertz (rateOf 48000) (seconds window) columns flow

/// <summary>
/// The four lines joined by a line feed.
/// </summary>
/// <param name="lines">The lines.</param>
/// <returns>The text.</returns>
let private joined lines = String.concat "\n" lines

let private ramp = Flow.between (hertz 0.0) (hertz 8.0) (seconds 1.0) Ease.linear

/// <summary>
/// A ramp from nought to eight over the window, in four columns: the text is written out by hand. The sixty-four sampled
/// points are 750 samples apart, so the value at point i is i over eight exactly, the greatest is the last point's
/// 7.875 at 63 sixty-fourths of a second, and the four columns read points 0, 16, 32 and 48: 0, 2, 4 and 6 of 7.875,
/// which is the bars of indices 0, 2, 4 and 6 of eight. The bounds are proven by the form: between the move's two ends.
/// </summary>
[<Fact>]
let ``a ramp is sketched in four lines written out by hand`` () =
    same
        (Ok(
            joined
                [ "hertz over 1 s, columns 4"
                  "▁▃▅▇"
                  "least 0 at 0 s, greatest 7.875 at 0.984375 s"
                  "proven within 0 to 8; least and greatest sampled over 64 points" ]
        ))
        (sketched 1.0 4 ramp)

/// <summary>
/// A constant is proven constant, and drawn in the middle of the bars.
/// </summary>
[<Fact>]
let ``a constant is proven and drawn level`` () =
    same
        (Ok(joined [ "hertz over 1 s, columns 4"; "▄▄▄▄"; "least 3 at 0 s, greatest 3 at 0 s"; "proven constant 3; 64 points sampled" ]))
        (sketched 1.0 4 (Flow.constant (hertz 3.0)))

/// <summary>
/// A window of no length samples the instant of the start at every point: the same text shape, with the move's start
/// at every column, and its bounds still proven by the form.
/// </summary>
[<Fact>]
let ``a window of no length is the start at every column`` () =
    same
        (Ok(
            joined
                [ "hertz over 0 s, columns 4"
                  "▄▄▄▄"
                  "least 0 at 0 s, greatest 0 at 0 s"
                  "proven within 0 to 8; least and greatest sampled over 64 points" ]
        ))
        (sketched 0.0 4 ramp)

/// <summary>
/// One column has sixteen points, 3000 samples apart: the value at point i is i over two, the greatest 7.5 at fifteen
/// sixteenths of a second, and the one bar is the first point's, the least.
/// </summary>
[<Fact>]
let ``one column is one bar and sixteen points`` () =
    same
        (Ok(
            joined
                [ "hertz over 1 s, columns 1"
                  "▁"
                  "least 0 at 0 s, greatest 7.5 at 0.9375 s"
                  "proven within 0 to 8; least and greatest sampled over 16 points" ]
        ))
        (sketched 1.0 1 ramp)

    same true (sketched 1.0 0 ramp = sketched 1.0 1 ramp)

/// <summary>
/// A flow that is not a number everywhere says so: question marks for bars, no least and no greatest, nothing proven.
/// </summary>
[<Fact>]
let ``a flow that is not a number has no extremes and nothing proven`` () =
    same
        (Ok(
            joined
                [ "hertz over 1 s, columns 4"
                  "????"
                  "least and greatest: none, no sample is finite"
                  "nothing proven; sampled over 64 points" ]
        ))
        (sketched 1.0 4 (Flow.constant (hertz nan)))

/// <summary>
/// A flow that is not a number at some points draws question marks there and the extremes of the others: a morph by a
/// weight rising from nought is its first side, 4, at the weight nought, and not a number wherever the weight is above.
/// </summary>
[<Fact>]
let ``a flow that is not a number at some points keeps the extremes of the others`` () =
    let weight = Flow.between 0.0 1.0 (seconds 1.0) Ease.linear
    let flow = Flow.morph weight (Flow.constant (hertz 4.0)) (Flow.constant (hertz nan))

    same
        (Ok(
            joined
                [ "hertz over 1 s, columns 4"
                  "▄???"
                  "least 4 at 0 s, greatest 4 at 0 s"
                  "nothing proven; least and greatest sampled over 64 points" ]
        ))
        (sketched 1.0 4 flow)

/// <summary>
/// The sum of a move and a scaled sine is proven between the sum of the lows and the sum of the highs: the brief's
/// example, 130 to 5120 hertz, over six seconds in sixty columns, four lines.
/// </summary>
[<Fact>]
let ``the example of the brief is proven between 130 and 5120 hertz`` () =
    let example =
        Flow.between (hertz 250.0) (hertz 5000.0) (seconds 1.2) Ease.smooth
        |> Flow.add (Flow.sine (hertz 0.25) |> Flow.scale (hertz 120.0))

    match sketched 6.0 60 example with
    | Error error -> failwith $"%A{error}"
    | Ok text ->
        let lines = text.Split '\n'
        same 4 lines.Length
        same "hertz over 6 s, columns 60" lines[0]
        same 60 lines[1].Length
        same "proven within 130 to 5120; least and greatest sampled over 960 points" lines[3]
        same (Ok text) (sketched 6.0 60 example)

/// <summary>
/// A window that R5 refuses and a flow that is not filled have no sketch, each with its typed error.
/// </summary>
[<Fact>]
let ``a window that is refused and a flow that is not filled have no sketch`` () =
    same (Error(DurationRefused TimeNotNumber)) (sketched nan 4 ramp)
    same (Error(DurationRefused(TimeNegative -1.0))) (sketched -1.0 4 ramp)
    same (Error FromNowNotFilled) (sketched 1.0 4 (Flow.fromNow (hertz 1.0) (seconds 1.0) Ease.linear))

/// <summary>
/// A bar is the eighth part its value falls in, cut down: four levels at 0, 9.8, 20 and 4.9 hertz over a window of one
/// second give 0, 3.92, 8 and 1.96 eighths of the sampled range, so the bars of indices 0, 3, 7 (the top one is the end
/// of the range, held to the last bar) and 1, and the greatest is first met at half a second.
/// </summary>
[<Fact>]
let ``a bar is the eighth its value falls in, cut down`` () =
    let level value = Flow.constant (hertz value)

    let flow =
        level 0.0
        |> Flow.forSeconds (seconds 0.25)
        |> Flow.andThen (level 9.8 |> Flow.forSeconds (seconds 0.25) |> Flow.andThen (level 20.0 |> Flow.forSeconds (seconds 0.25) |> Flow.andThen (level 4.9)))

    same
        (Ok(
            joined
                [ "hertz over 1 s, columns 4"
                  "▁▄█▂"
                  "least 0 at 0 s, greatest 20 at 0.5 s"
                  "proven within 0 to 20; least and greatest sampled over 64 points" ]
        ))
        (sketched 1.0 4 flow)
