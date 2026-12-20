module Fonia.Surface.Tests.OscillatorTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// Checks that an oscillator on a port is the older oscillator on the parameter.
/// </summary>
[<Fact>]
let ``an oscillator on a port compiles to the older oscillator on its parameter`` () =
    sameCompiled (Fonia.Synth.Synth.sawAt pitch) (Synth.saw Port.pitch |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sineAt pitch) (Synth.sine Port.pitch |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.triangleAt pitch) (Synth.triangle Port.pitch |> Sound.toPatch)

/// <summary>
/// Checks that an oscillator at a quantity is the older oscillator at the same hertz.
/// </summary>
[<Fact>]
let ``an oscillator at a quantity compiles to the older oscillator at the same hertz`` () =
    let hertz = Fonia.Synth.Synth.hertz 440.0
    sameCompiled (Fonia.Synth.Synth.saw hertz) (Synth.sawAt 440.0<Hz> |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sine hertz) (Synth.sineAt 440.0<Hz> |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.triangle hertz) (Synth.triangleAt 440.0<Hz> |> Sound.toPatch)

/// <summary>
/// Checks that an oscillator on a note is the oscillator at the note's frequency in the standard tuning, by the bits of the compiled patch.
/// </summary>
[<Fact>]
let ``an oscillator on a note compiles to the oscillator at the note's frequency in the standard tuning`` () =
    sameCompiled (Fonia.Synth.Synth.saw (Fonia.Synth.Synth.hertz 440.0)) (Synth.sawNote A4 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 440.0)) (Synth.sineNote A4 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.triangle (Fonia.Synth.Synth.hertz 440.0)) (Synth.triangleNote A4 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.saw (Fonia.Synth.Synth.hertz 880.0)) (Synth.sawNote A5 |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0)) (Synth.sineNote A3 |> Sound.toPatch)

/// <summary>
/// Checks notes that are not an A, where the frequency is the tuning's computed one, against the function that computes it.
/// </summary>
/// <param name="number">The note's number.</param>
[<Theory>]
[<InlineData(60)>]
[<InlineData(61)>]
[<InlineData(69)>]
[<InlineData(0)>]
[<InlineData(127)>]
let ``an oscillator on any note holds the frequency the tuning gives it`` number =
    let note = Note.ofNumber number |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let hertz = Note.frequency Tuning.standard note
    sameCompiled (Fonia.Synth.Synth.saw (Fonia.Synth.Synth.hertz (float hertz))) (Synth.sawNote note |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (float hertz))) (Synth.sineNote note |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.triangle (Fonia.Synth.Synth.hertz (float hertz))) (Synth.triangleNote note |> Sound.toPatch)

/// <summary>
/// Checks that a port of another name, role and default is carried into the oscillator.
/// </summary>
[<Fact>]
let ``a custom pitch port is carried into the oscillator`` () =
    let grit = { Port.hertz "grit" with Default = 220.0<Hz> }
    sameCompiled (Fonia.Synth.Synth.sawAt (Fonia.Synth.Synth.parameter "grit" Frequency 220.0)) (Synth.saw grit |> Sound.toPatch)

/// <summary>
/// Checks the examples of the oscillators.
/// </summary>
[<Fact>]
let ``the examples of the oscillators run`` () =
    let sawOnPort = Synth.saw Port.pitch
    let sawHeld = Synth.sawAt 440.0<Hz>
    let sineOnPort = Synth.sine Port.pitch
    let sineHeld = Synth.sineAt 440.0<Hz>
    let triangleOnPort = Synth.triangle Port.pitch
    let triangleHeld = Synth.triangleAt 440.0<Hz>

    for sound in [ sawOnPort; sawHeld; sineOnPort; sineHeld; triangleOnPort; triangleHeld ] do
        same true (Sound.toPatch sound |> Result.isOk)
