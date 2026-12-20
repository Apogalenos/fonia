module Fonia.Surface.Tests.WetTests

open System
open Xunit
open Fonia
open Fonia.Patch
open Fonia.Primitives
open Fonia.Render
open Fonia.Surface.Tests.Support

/// <summary>
/// The samples of a patch rendered at 48000 hertz.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The samples of the first output.</returns>
let private rendered patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = 48000
          LengthSamples = 6000L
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

let private dryPatch = Fonia.Synth.Synth.saw (Fonia.Synth.Synth.hertz 330.0)

/// <summary>
/// Checks that a wet of one gives the bits of the older echo, and the default settings all have a wet of one.
/// </summary>
[<Fact>]
let ``a wet of one is the older function bit for bit and every default has a wet of one`` () =
    same 1.0 Delay.dotted.Wet
    same 1.0 Delay.quarter.Wet
    same 1.0 Delay.slapback.Wet
    same 1.0 Reverb.medium.Wet

    let older = dryPatch |> Fonia.Effects.Echo.echo 0.12 0.2
    let surface = Synth.sawAt 330.0<Hz> |> Delay.echo Delay.slapback |> Sound.toPatch
    sameCompiled older surface
    same (rendered older) (surface |> Result.map rendered |> Result.defaultValue [||])

/// <summary>
/// Checks that the rendered blend is the stated arithmetic on the rendered dry sound and the rendered effect, bit for bit.
/// </summary>
[<Fact>]
let ``a wet below one renders as one less the wet times the dry plus the wet times the effect`` () =
    for wet in [ 0.0; 0.25; 0.35; 0.9 ] do
        let blended =
            Synth.sawAt 330.0<Hz>
            |> Delay.echo { Delay.slapback with Wet = wet }
            |> Sound.toPatch

        let dry = rendered dryPatch
        let wetted = rendered (Fonia.Effects.Echo.echo 0.12 0.2 dryPatch)
        let low = float32 (1.0 - wet)
        let high = float32 wet
        let expected = Array.map2 (fun d e -> low * d + high * e) dry wetted

        match blended with
        | Ok patch -> same (Array.map BitConverter.SingleToUInt32Bits expected) (Array.map BitConverter.SingleToUInt32Bits (rendered patch))
        | Error faults -> Assert.Fail $"refused: %A{faults}"

/// <summary>
/// Checks that a wet outside zero to one, or not a number, is a fault.
/// </summary>
[<Fact>]
let ``a wet outside zero to one is a fault`` () =
    for wet in [ -0.1; 1.0001; nan; infinity ] do
        let sound = Synth.sawAt 330.0<Hz> |> Delay.echo { Delay.slapback with Wet = wet }

        match Sound.toPatch sound with
        | Error [ SoundFault.WetOutsideZeroToOne _ ] -> ()
        | other -> Assert.Fail $"expected a fault of the wet for {wet}, found %A{other}"

    for wet in [ 0.0; 1.0 ] do
        same true (Synth.sawAt 330.0<Hz> |> Delay.echo { Delay.slapback with Wet = wet } |> Sound.toPatch |> Result.isOk)

/// <summary>
/// Checks that every fault of a sound is reported together, the tempo, the wet and the quality.
/// </summary>
[<Fact>]
let ``every fault of a sound is reported together`` () =
    let sound =
        Synth.sawAt 330.0<Hz>
        |> Filter.lowPassAt 900.0<Hz> (Q 0.0)
        |> Delay.echo { Delay.dotted with Wet = 2.0 }

    same
        (Error [ SoundFault.QualityNotPositive 0.0; SoundFault.TempoMissing; SoundFault.WetOutsideZeroToOne 2.0 ])
        (Sound.toPatch sound |> Result.map ignore)
