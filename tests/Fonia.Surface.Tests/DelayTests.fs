module Fonia.Surface.Tests.DelayTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// The seconds of a length in beats at a tempo, in the one order the documentation states.
/// </summary>
/// <param name="beats">The beats.</param>
/// <param name="bpm">The beats a minute.</param>
/// <returns>The seconds: beats times sixty, over the tempo.</returns>
let private seconds beats bpm = (beats * 60.0) / bpm

/// <summary>
/// Checks that the conversion of beats to seconds is one float64 computation in a stated order, bit for bit.
/// </summary>
[<Fact>]
let ``beats become seconds as beats times sixty over the tempo, bit for bit`` () =
    for beats, bpm in [ 0.75, 124.0; 1.0, 120.0; 0.5, 97.0; 3.0, 71.5; 0.1, 133.0 ] do
        same
            (System.BitConverter.DoubleToInt64Bits(seconds beats bpm))
            (System.BitConverter.DoubleToInt64Bits(float (Sound.beatsToSeconds (beats * 1.0<beat>) (bpm * 1.0<bpm>))))

/// <summary>
/// Checks that an echo in seconds is the older echo, with no tempo.
/// </summary>
[<Fact>]
let ``an echo in seconds with the wet at one is the older echo and needs no tempo`` () =
    let expected = Fonia.Synth.Synth.sawAt pitch |> Fonia.Effects.Echo.echo 0.12 0.2
    sameCompiled expected (Synth.saw Port.pitch |> Delay.echo Delay.slapback |> Sound.toPatch)

/// <summary>
/// Checks that an echo in beats is the older echo at the seconds of the tempo.
/// </summary>
[<Fact>]
let ``an echo in beats is the older echo at the seconds of the tempo`` () =
    let expected = Fonia.Synth.Synth.sawAt pitch |> Fonia.Effects.Echo.echo (seconds 0.75 124.0) 0.4
    sameCompiled expected (Synth.saw Port.pitch |> Delay.echo Delay.dotted |> Sound.toPatchAt 124.0<bpm>)

/// <summary>
/// Checks that a copy with a changed feedback is carried.
/// </summary>
[<Fact>]
let ``a copy of an echo with a feedback changed is carried`` () =
    let expected = Fonia.Synth.Synth.sawAt pitch |> Fonia.Effects.Echo.echo (seconds 0.75 124.0) 0.45
    sameCompiled expected (Synth.saw Port.pitch |> Delay.echo { Delay.dotted with Feedback = 0.45 } |> Sound.toPatchAt 124.0<bpm>)

/// <summary>
/// Checks that a length in beats with no tempo is a typed fault gathered with the others, and that a sound with no beat needs none.
/// </summary>
[<Fact>]
let ``a length in beats with no tempo is a fault and a sound with no beat needs none`` () =
    let sound = Synth.saw Port.pitch |> Delay.echo Delay.dotted |> Delay.echo Delay.quarter
    same (Error [ SoundFault.TempoMissing ]) (Sound.toPatch sound |> Result.map ignore)
    same true (Synth.saw Port.pitch |> Delay.echo Delay.slapback |> Sound.toPatch |> Result.isOk)

/// <summary>
/// Checks that a tempo that is not positive and finite is a fault.
/// </summary>
[<Fact>]
let ``a tempo that is not positive and finite is a fault`` () =
    let sound = Synth.saw Port.pitch |> Delay.echo Delay.dotted

    for tempo in [ 0.0; -120.0; nan; infinity ] do
        match Sound.toPatchAt (tempo * 1.0<bpm>) sound with
        | Error [ SoundFault.TempoNotPositive _ ] -> ()
        | other -> Assert.Fail $"expected a fault of tempo for {tempo}, found %A{other}"

    same true (Synth.saw Port.pitch |> Delay.echo Delay.slapback |> Sound.toPatchAt 0.0<bpm> |> Result.isOk)

/// <summary>
/// Checks the examples of the delay functions.
/// </summary>
[<Fact>]
let ``the examples of the delay functions run`` () =
    let sound = Synth.saw Port.pitch |> Delay.echo { Delay.dotted with Feedback = 0.45 }
    let seconds = Sound.beatsToSeconds 0.75<beat> 124.0<bpm>
    let compiled = sound |> Sound.toPatchAt 124.0<bpm>
    same true (Result.isOk compiled)
    same 0.3629032258064516<s> seconds
