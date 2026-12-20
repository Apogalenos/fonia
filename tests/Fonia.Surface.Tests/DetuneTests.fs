module Fonia.Surface.Tests.DetuneTests

open System
open Xunit
open Fonia
open Fonia.Kernels
open Fonia.Patch
open Fonia.Render
open Fonia.Primitives
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// The factor of an offset in cents as the engine's power-of-two kernel gives it.
/// </summary>
/// <param name="cents">The offset in cents.</param>
/// <returns>The factor.</returns>
let private factor cents = float (PowerOfTwo.number (float32 (cents / 1200.0)))

/// <summary>
/// The older saw on the pitch parameter raised by a factor through a gain.
/// </summary>
/// <param name="ratio">The factor.</param>
/// <returns>The patch.</returns>
let private raised ratio =
    Fonia.Synth.Synth.sawAt (Fonia.Synth.Synth.gain ratio pitch)

/// <summary>
/// Checks that three detuned saws on a port are three older saws, the outer two through a gain, added in order.
/// </summary>
[<Fact>]
let ``detune on a port is one older oscillator for each offset added in order`` () =
    let expected =
        raised (factor -8.0)
        |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.sawAt pitch)
        |> Fonia.Synth.Synth.mix (raised (factor 8.0))

    let sound = Synth.saw Port.pitch |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ]
    sameCompiled expected (Sound.toPatch sound)

/// <summary>
/// Checks that detune on a fixed frequency multiplies the frequency by the factor.
/// </summary>
[<Fact>]
let ``detune at a quantity multiplies the frequency by the factor of each offset`` () =
    let held cents =
        Fonia.Synth.Synth.saw (Fonia.Synth.Synth.hertz (440.0 * factor cents))

    let expected = held -8.0 |> Fonia.Synth.Synth.mix (held 0.0) |> Fonia.Synth.Synth.mix (held 8.0)
    let sound = Synth.sawAt 440.0<Hz> |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ]
    sameCompiled expected (Sound.toPatch sound)

/// <summary>
/// Checks that one offset is one oscillator, and none is the oscillator as it stands.
/// </summary>
[<Fact>]
let ``one offset is one oscillator and an offset of nothing is the oscillator as it stands`` () =
    sameCompiled (raised (factor 12.0)) (Synth.saw Port.pitch |> Synth.detune [ 12.0<cent> ] |> Sound.toPatch)
    sameCompiled (Fonia.Synth.Synth.sawAt pitch) (Synth.saw Port.pitch |> Synth.detune [ 0.0<cent> ] |> Sound.toPatch)

/// <summary>
/// Checks that the factor is two to the power of the cents over twelve hundred.
/// </summary>
[<Fact>]
let ``the factor of an offset is two to the power of its cents over twelve hundred`` () =
    for cents in [ -1200.0; -100.0; -8.0; 1.0; 8.0; 50.0; 100.0; 1200.0 ] do
        let exact = 2.0 ** (cents / 1200.0)
        Assert.InRange(abs (factor cents - exact) / exact, 0.0, 1.0e-6)

    same 1.0 (factor 0.0)
    same 2.0 (factor 1200.0)
    same 0.5 (factor -1200.0)

/// <summary>
/// The samples of a patch rendered at 48000 hertz for a second.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The samples of the first output.</returns>
let private rendered patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = 48000
          LengthSamples = 48000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft with
    | Error faults -> failwith $"refused: %A{faults}"
    | Ok specification ->
        match Render.run specification with
        | Error fault -> failwith $"refused: %A{fault}"
        | Ok rendering ->
            match Rendering.output 0 rendering with
            | None -> failwith "no output"
            | Some samples -> samples.ToArray()

/// <summary>
/// The root of the mean of the squares of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The root mean square.</returns>
let private rootMeanSquare samples =
    samples
    |> Array.sumBy (fun sample -> float sample * float sample)
    |> fun total -> sqrt (total / float (Array.length samples))

/// <summary>
/// Checks, and records in numbers, that the sum of detuned saws is not scaled: three of them are louder than one.
/// </summary>
[<Fact>]
let ``three detuned saws are louder than one by about the root of three`` () =
    let one = Synth.sawAt 440.0<Hz> |> Sound.toPatch |> Result.map rendered
    let three = Synth.sawAt 440.0<Hz> |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ] |> Sound.toPatch |> Result.map rendered

    match one, three with
    | Ok single, Ok triple ->
        let ratio = rootMeanSquare triple / rootMeanSquare single
        Assert.InRange(ratio, 1.6, 1.85)
        let peak = float (Array.max (Array.map abs triple) / Array.max (Array.map abs single))
        Assert.InRange(peak, 2.9, 3.0)
    | _ -> Assert.Fail "a sound was refused"

/// <summary>
/// Checks the example of detune.
/// </summary>
[<Fact>]
let ``the example of detune runs`` () =
    let sound = Synth.saw Port.pitch |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ]
    same true (Sound.toPatch sound |> Result.isOk)
