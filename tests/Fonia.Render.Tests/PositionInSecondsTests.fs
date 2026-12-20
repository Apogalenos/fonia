module Fonia.Render.Tests.PositionInSecondsTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// Renders a constant of one through a modulated delay whose position is a constant number of seconds.
/// </summary>
/// <param name="hertz">The sample rate.</param>
/// <param name="least">The least delay in seconds.</param>
/// <param name="greatest">The greatest delay in seconds.</param>
/// <param name="position">The position in seconds.</param>
/// <returns>The first 2000 samples of the output.</returns>
/// <remarks>
/// Before the delay has anything written to reach, the output is zero; at the clock of the whole part of the position it is one minus the fraction, and from the next clock it is one.
/// </remarks>
let private rendered hertz least greatest position =
    let patch =
        Operators.sequence
            (Operators.alongside (Patch.constant 1.0f) (Patch.constant position))
            (Patch.modulatedDelay (key "m") least greatest)

    let plan = planOf (Compile.compile (specificationOf { draftFor patch with RateHertz = hertz; LengthSamples = 2000L }))
    let first, _, _ = renderCuts plan 2000 [ 32 ]
    first

/// <summary>
/// The sample of the output at a clock.
/// </summary>
/// <param name="output">The output.</param>
/// <param name="clock">The clock.</param>
/// <returns>The sample.</returns>
let private at output clock = Array.item clock output

/// <summary>
/// A hundred and twenty-eighth of a second is a dyadic number of samples at every rate, so the position the step makes from it is known exactly by hand: 44100 / 128 = 344 and 17/32, 48000 / 128 = 375, 96000 / 128 = 750, 192000 / 128 = 1500, 44101 / 128 = 344 and 69/128.
/// </summary>
[<Fact>]
let ``a position in seconds is multiplied by the rate of the render before it is read`` () =
    let cases =
        [ 44100, 344, 0.53125f
          48000, 375, 0.0f
          96000, 750, 0.0f
          192000, 1500, 0.0f
          44101, 344, 0.5390625f ]

    for hertz, whole, fraction in cases do
        let output = rendered hertz 0.001 0.02 0.0078125f
        same 0.0f (at output (whole - 1))
        same (1.0f - fraction) (at output whole)
        same 1.0f (at output (whole + 1))

/// <summary>
/// A position beyond the range is held at the range's end, which is the seconds of the range converted by rule R6: 0.005 s is 240 samples at 48000 hertz and 220.5 at 44100.
/// </summary>
[<Fact>]
let ``a position beyond the range is held at the converted end of the range`` () =
    let at48000 = rendered 48000 0.001 0.005 0.0078125f
    same 0.0f (at at48000 239)
    same 1.0f (at at48000 240)

    let at44100 = rendered 44100 0.001 0.005 0.0078125f
    same 0.0f (at at44100 219)
    same 0.5f (at at44100 220)
    same 1.0f (at at44100 221)

/// <summary>
/// A position below the range is held at its least end, 0.001 s: 48 samples at 48000 hertz.
/// </summary>
[<Fact>]
let ``a position below the range is held at the converted start of the range`` () =
    let output = rendered 48000 0.001 0.02 0.0f
    same 0.0f (at output 47)
    same 1.0f (at output 48)
