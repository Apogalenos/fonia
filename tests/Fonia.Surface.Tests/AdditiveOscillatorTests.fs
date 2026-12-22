module Fonia.Surface.Tests.AdditiveOscillatorTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// Checks that an additive oscillator on a port is the older additive oscillator on the parameter.
/// </summary>
[<Fact>]
let ``an additive oscillator on a port compiles to the older oscillator on its parameter`` () =
    sameCompiled (Fonia.Synth.Synth.additiveSawAt pitch) (Synth.additiveSaw Port.pitch |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additiveTriangleAt pitch) (Synth.additiveTriangle Port.pitch |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additivePulseAt 0.25 pitch) (Synth.additivePulse 0.25 Port.pitch |> Sound.toPatch)

/// <summary>
/// Checks that an additive oscillator at a quantity is the older additive oscillator at the same hertz.
/// </summary>
[<Fact>]
let ``an additive oscillator at a quantity compiles to the older oscillator at the same hertz`` () =
    let hertz = Fonia.Synth.Synth.hertz 440.0
    sameCompiled (Fonia.Synth.Synth.additiveSaw hertz) (Synth.additiveSawAt 440.0<Hz> |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additiveTriangle hertz) (Synth.additiveTriangleAt 440.0<Hz> |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additivePulse 0.25 hertz) (Synth.additivePulseAt 0.25 440.0<Hz> |> Sound.toPatch)

/// <summary>
/// Checks that an additive oscillator on a note is the oscillator at the note's frequency in the standard tuning, by the bits of the compiled patch.
/// </summary>
[<Fact>]
let ``an additive oscillator on a note compiles to the oscillator at the note's frequency`` () =
    sameCompiled (Fonia.Synth.Synth.additiveSaw (Fonia.Synth.Synth.hertz 440.0)) (Synth.additiveSawNote A4 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additiveTriangle (Fonia.Synth.Synth.hertz 440.0)) (Synth.additiveTriangleNote A4 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.additivePulse 0.25 (Fonia.Synth.Synth.hertz 220.0)) (Synth.additivePulseNote 0.25 A3 |> Sound.toPatch)

/// <summary>
/// Checks the examples of the additive oscillators.
/// </summary>
[<Fact>]
let ``the examples of the additive oscillators run`` () =
    let sawOnPort = Synth.additiveSaw Port.pitch
    let sawHeld = Synth.additiveSawAt 440.0<Hz>
    let triangleOnPort = Synth.additiveTriangle Port.pitch
    let pulseOnPort = Synth.additivePulse 0.25 Port.pitch
    let pulseHeld = Synth.additivePulseAt 0.25 440.0<Hz>

    for sound in [ sawOnPort; sawHeld; triangleOnPort; pulseOnPort; pulseHeld ] do
        same true (Sound.toPatch sound |> Result.isOk)
