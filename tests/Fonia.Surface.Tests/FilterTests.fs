module Fonia.Surface.Tests.FilterTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// Checks that a low-pass on a port is the older swept state-variable filter on the parameter.
/// </summary>
[<Fact>]
let ``a low-pass on a port compiles to the older swept filter on its parameter`` () =
    let cutoff = Fonia.Synth.Synth.parameter "cutoff" Frequency 1000.0

    let expected =
        Fonia.Synth.Synth.sawAt pitch
        |> Fonia.Effects.StateVariable.sweptLowPass cutoff 0.8

    sameCompiled expected (Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8) |> Sound.toPatch)

/// <summary>
/// Checks that a low-pass at a quantity is the older biquad at the same hertz.
/// </summary>
[<Fact>]
let ``a low-pass at a quantity compiles to the older biquad at the same hertz`` () =
    let expected =
        Fonia.Synth.Synth.sawAt pitch
        |> Fonia.Effects.Filter.lowPass (Fonia.Synth.Synth.hertz 1600.0) 0.7

    sameCompiled expected (Synth.saw Port.pitch |> Filter.lowPassAt 1600.0<Hz> (Q 0.7) |> Sound.toPatch)

/// <summary>
/// Checks that two filters follow each other in the order written.
/// </summary>
[<Fact>]
let ``two filters follow each other in the order written`` () =
    let cutoff = Fonia.Synth.Synth.parameter "cutoff" Frequency 1000.0

    let expected =
        Fonia.Synth.Synth.sineAt pitch
        |> Fonia.Effects.Filter.lowPass (Fonia.Synth.Synth.hertz 3000.0) 0.5
        |> Fonia.Effects.StateVariable.sweptLowPass cutoff 2.0

    let sound =
        Synth.sine Port.pitch
        |> Filter.lowPassAt 3000.0<Hz> (Q 0.5)
        |> Filter.lowPass Port.cutoff (Q 2.0)

    sameCompiled expected (Sound.toPatch sound)

/// <summary>
/// Checks the examples of the filters.
/// </summary>
[<Fact>]
let ``the examples of the filters run`` () =
    let sweptSound = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    let fixedSound = Synth.saw Port.pitch |> Filter.lowPassAt 1600.0<Hz> (Q 0.7)

    for sound in [ sweptSound; fixedSound ] do
        same true (Sound.toPatch sound |> Result.isOk)
