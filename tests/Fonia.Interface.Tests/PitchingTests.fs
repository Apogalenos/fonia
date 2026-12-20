module Fonia.Interface.Tests.PitchingTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Tests

/// <summary>
/// Fails the test when two sample arrays differ in a single bit.
/// </summary>
/// <param name="expected">The samples of the sound written at the shifted frequency.</param>
/// <param name="actual">The samples of the steerable sound started with the argument.</param>
let private sameSamples (expected: float32[]) (actual: float32[]) =
    if Array.length expected <> Array.length actual then
        Assert.Fail "the lengths differ"

    match Array.zip expected actual |> Array.tryFindIndex (fun (left, right) -> BitConverter.SingleToInt32Bits left <> BitConverter.SingleToInt32Bits right) with
    | None -> ()
    | Some index -> Assert.Fail $"the samples differ first at {index}: {expected[index]} against {actual[index]}"

/// <summary>
/// Renders a steerable sound started with one argument.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="value">The frequency to start with.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples of a tenth of a second.</returns>
let private renderedWith name value sound =
    let patch = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"%A{faults}")
    let written = [ Fonia.Engine.Score.definition 1 1 0.005 patch ]
    let events = [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 [ name, value ]) ]

    match Fonia.Engine.Score.render 48000 1 0.005 512 written events 4800 with
    | Ok(rendered, _) -> rendered
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// A test that a sound started with the pitch argument equals the sound written at the shifted frequency to the stated bound.
/// </summary>
/// <param name="cents">The value the case states.</param>
[<Theory>]
[<InlineData(0.0)>]
[<InlineData(1200.0)>]
[<InlineData(-1200.0)>]
[<InlineData(300.0)>]
[<InlineData(-400.0)>]
[<InlineData(37.0)>]
let ``a sound started with the pitch argument equals the sound written at the shifted frequency to the stated bound`` (cents: float) =
    let plain =
        Synth.triangleNote A4
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.04<s> }
        |> Synth.level 0.4

    let shifted =
        Synth.triangleNote A4
        |> Sound.followedBy (Stage.Detuned [ cents * 1.0<cent> ])
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.04<s> }
        |> Synth.level 0.4

    let steered = plain |> Pitching.steerable |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let name, value = Pitching.argument (cents * 1.0<cent>) steered

    let expected = RenderSound.samples 48000 0.1 shifted
    let actual = renderedWith name value steered.SteeredSound
    let widest = Array.map2 (fun left right -> abs (left - right)) expected actual |> Array.max

    match cents = 0.0 || abs cents = 1200.0 with
    | true -> sameSamples expected actual
    | false -> if widest > 1e-6f then Assert.Fail $"the widest difference {widest} is above 1e-6 (DIVERGENCES D-015)"

/// <summary>
/// A test that the ratio of an octave is two and of nothing is one.
/// </summary>
[<Fact>]
let ``the ratio of an octave is two and of nothing is one`` () =
    if Pitching.ratio 1200.0<cent> <> 2.0 || Pitching.ratio -1200.0<cent> <> 0.5 || Pitching.ratio 0.0<cent> <> 1.0 then
        Assert.Fail "the ratio of the octaves is not exact"

/// <summary>
/// A test that a sound with a detune keeps its offsets and a lifted patch is not pitchable.
/// </summary>
[<Fact>]
let ``a sound with a detune keeps its offsets and a lifted patch is not pitchable`` () =
    let chord = Synth.sineNote C5 |> Synth.detune [ 0.0<cent>; 400.0<cent> ]
    let steered = chord |> Pitching.steerable |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

    if Sound.stages steered.SteeredSound <> Sound.stages chord then
        Assert.Fail "the stages changed"

    let lifted = Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 440.0) |> Sound.ofPatch

    if Pitching.steerable lifted <> Error NotPitchable then
        Assert.Fail "a lifted patch was made steerable"
