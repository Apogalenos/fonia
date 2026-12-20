module Fonia.Render.Tests.EffectSupport

open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The position of a modulated delay as a signal: a sine of a slow steady frequency, scaled and shifted to move about a centre.
/// </summary>
/// <param name="name">The name that keys the oscillator.</param>
/// <param name="hertz">The frequency of the movement.</param>
/// <param name="depth">The half width of the movement in samples.</param>
/// <param name="centre">The centre in samples.</param>
/// <returns>The patch with no input and one output.</returns>
let positionOf name hertz depth centre =
    Operators.sequence
        (Operators.alongside (Operators.sequence (sineOf name hertz) (Patch.gain (float32 (float (depth * 1.0f) / 48000.0)))) (Patch.constant (float32 (float (centre * 1.0f) / 48000.0))))
        Patch.add

/// <summary>
/// A signal through a modulated delay whose position moves, the delayed signal alone.
/// </summary>
/// <param name="name">The name that keys the nodes.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="hertz">The frequency of the position's movement.</param>
/// <returns>The patch with one input and one output.</returns>
let vibratoOf name least greatest hertz =
    let centre = (least + greatest) / 2.0f
    let depth = (greatest - least) / 2.0f
    let position = positionOf (name + "p") hertz depth centre

    Operators.sequence
        (Operators.alongside Patch.wire position)
        (Patch.modulatedDelay (key (name + "m")) (float (least * 1.0f) / 48000.0) (float (greatest * 1.0f) / 48000.0))

/// <summary>
/// The loop of a flanger: the line is written with the signal plus the feedback times what is read from it, and the output is the signal plus what is read.
/// </summary>
/// <param name="name">The name that keys the nodes.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="feedback">The feedback gain.</param>
/// <returns>The patch with one input and one output.</returns>
let flangerOf name least greatest feedback =
    let centre = (least + greatest) / 2.0f
    let depth = (greatest - least) / 2.0f

    settled
        { Draft.Inputs = 1
          Outputs = [ 8 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Sine(key (name + "p"), steady 3.0)) []
              node (Prim.Gain(real32 (float32 (float (depth * 1.0f) / 48000.0)))) [ 1 ]
              node (Prim.Constant(real32 (float32 (float (centre * 1.0f) / 48000.0)))) []
              node Prim.Add [ 2; 3 ]
              node (Prim.ModulatedDelay(key (name + "m"), real64 (float (least * 1.0f) / 48000.0), real64 (float (greatest * 1.0f) / 48000.0))) [ 7; 4 ]
              node (Prim.Gain(real32 feedback)) [ 5 ]
              node Prim.Add [ 0; 6 ]
              node Prim.Add [ 0; 5 ] ] }

/// <summary>
/// A flanger's loop with a constant position.
/// </summary>
/// <param name="name">The name that keys the nodes.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="delay">The constant position.</param>
/// <param name="feedback">The feedback gain.</param>
/// <returns>The patch with one input and one output.</returns>
let steadyFlangerOf name least greatest delay feedback =
    settled
        { Draft.Inputs = 1
          Outputs = [ 5 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Constant(real32 (float32 (float (delay * 1.0f) / 48000.0)))) []
              node (Prim.ModulatedDelay(key (name + "m"), real64 (float (least * 1.0f) / 48000.0), real64 (float (greatest * 1.0f) / 48000.0))) [ 4; 1 ]
              node (Prim.Gain(real32 feedback)) [ 2 ]
              node Prim.Add [ 0; 3 ]
              node Prim.Add [ 0; 2 ] ] }

/// <summary>
/// A compressor as a patch: the level of the signal in decibels, the reduction the curve asks for, the follower that smooths it, the gain of the smoothed reduction, and the product of the signal and that gain.
/// </summary>
/// <param name="name">The name that keys the follower.</param>
/// <returns>The patch with one input and one output.</returns>
let compressorOf name =
    settled
        { Draft.Inputs = 1
          Outputs = [ 5 ]
          Nodes =
            [ node (Prim.Input 0) []
              node Prim.DecibelLevel [ 0 ]
              node (Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)) [ 1 ]
              node (Prim.LevelFollower(key name, Decoupled, real32 0.002f, real32 0.02f)) [ 2 ]
              node Prim.DecibelGain [ 3 ]
              node Prim.Multiply [ 0; 4 ] ] }

/// <summary>
/// The lengths a patch's rings and ranges make interesting for an outer block: the reach of each delay and each range, one less and one more, and their doubles.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The lengths, at least one each, without repeats.</returns>
let reachesOf patch =
    let rate = rateOf 48000

    Patch.nodes patch
    |> List.collect (fun each ->
        [ Footprint.blockLimit rate each.Prim; Footprint.delaySamples rate each.Prim ]
        |> List.filter (fun reach -> reach > 0))
    |> List.collect (fun reach -> [ reach - 1; reach; reach + 1; 2 * reach - 1; 2 * reach; 2 * reach + 1 ])
    |> List.filter (fun length -> length >= 1)
    |> List.distinct

/// <summary>
/// A state-variable filter over a signal whose cut-off is a constant, as a patch of one input and one output.
/// </summary>
/// <param name="name">The name that keys the filter.</param>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="cutOff">The cut-off in hertz.</param>
/// <returns>The patch.</returns>
let steadyFilterOf name output quality cutOff =
    Operators.sequence
        (Operators.alongside Patch.wire (Patch.constant cutOff))
        (Patch.stateVariableFilter (key name) output quality)

/// <summary>
/// A state-variable filter over a signal whose cut-off is a ramp over the first 700 samples, as a patch of one input and one output.
/// </summary>
/// <param name="name">The name that keys the filter.</param>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="first">The cut-off at the start in hertz.</param>
/// <param name="last">The cut-off at the end in hertz.</param>
/// <returns>The patch.</returns>
let sweptFilterOf name output quality first last =
    Operators.sequence
        (Operators.alongside Patch.wire (Patch.ramp (lineBetween 0L first 700L last)))
        (Patch.stateVariableFilter (key name) output quality)

/// <summary>
/// A state-variable filter over a signal whose cut-off is a sine of peak 30000 hertz, so that it leaves the range at both ends (below zero and above 0.45 of any rate this test renders at), as a patch of one input and one output.
/// </summary>
/// <param name="name">The name that keys the filter and the sine.</param>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="hertz">The frequency of the sine.</param>
/// <returns>The patch.</returns>
let heldFilterOf name output quality hertz =
    Operators.sequence
        (Operators.alongside Patch.wire (Operators.sequence (sineOf (name + "c") hertz) (Patch.gain 30000.0f)))
        (Patch.stateVariableFilter (key name) output quality)
