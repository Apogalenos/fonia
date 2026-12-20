module Fonia.Surface.Tests.FaultTests

open System
open Xunit
open Fonia
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that a quality that is not positive and finite is a fault of the sound.
/// </summary>
[<Fact>]
let ``a quality that is not positive and finite is a fault`` () =
    for quality in [ 0.0; -0.5; Double.NaN; Double.PositiveInfinity; Double.NegativeInfinity ] do
        let sound = Synth.sawAt 440.0<Hz> |> Filter.lowPassAt 1000.0<Hz> (Q quality)

        match Sound.toPatch sound with
        | Error [ SoundFault.QualityNotPositive found ] -> same (BitConverter.DoubleToInt64Bits quality) (BitConverter.DoubleToInt64Bits found)
        | other -> Assert.Fail $"expected one fault of quality, found %A{other}"

/// <summary>
/// Checks that the smallest positive quality is accepted.
/// </summary>
[<Fact>]
let ``the smallest positive quality is accepted`` () =
    let sound = Synth.sawAt 440.0<Hz> |> Filter.lowPassAt 1000.0<Hz> (Q Double.Epsilon)
    same true (Sound.toPatch sound |> Result.isOk)

/// <summary>
/// Checks that an empty detune is a fault.
/// </summary>
[<Fact>]
let ``a detune with no offset is a fault`` () =
    same (Error [ SoundFault.DetuneEmpty ]) (Synth.sawAt 440.0<Hz> |> Synth.detune [] |> Sound.toPatch |> Result.map ignore)

/// <summary>
/// Checks that a detune after another stage is a fault.
/// </summary>
[<Fact>]
let ``a detune after another stage is a fault`` () =
    let sound = Synth.sawAt 440.0<Hz> |> Filter.lowPassAt 1000.0<Hz> (Q 0.7) |> Synth.detune [ 8.0<cent> ]
    same (Error [ SoundFault.DetuneAfterAnotherStage ]) (Sound.toPatch sound |> Result.map ignore)

/// <summary>
/// Checks that every fault found is reported, in the order of the stages.
/// </summary>
[<Fact>]
let ``every fault found is reported together in the order of the stages`` () =
    let sound =
        Synth.sawAt 440.0<Hz>
        |> Synth.detune []
        |> Filter.lowPassAt 1000.0<Hz> (Q 0.7)
        |> Synth.detune [ 8.0<cent> ]
        |> Filter.lowPass Port.cutoff (Q -1.0)

    let expected =
        [ SoundFault.DetuneEmpty
          SoundFault.DetuneAfterAnotherStage
          SoundFault.QualityNotPositive -1.0 ]

    same (Error expected) (Sound.toPatch sound |> Result.map ignore)
