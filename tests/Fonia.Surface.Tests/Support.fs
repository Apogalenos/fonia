module Fonia.Surface.Tests.Support

open Xunit
open Fonia.Patch

/// <summary>
/// Fails the test unless two patches have the same canonical encoding.
/// </summary>
/// <param name="expected">The patch built by hand with the older functions.</param>
/// <param name="actual">The patch the surface compiled to.</param>
let samePatch expected actual =
    if PatchHash.encode expected <> PatchHash.encode actual then
        Assert.Fail $"tables differ:\n{Print.patch expected}\n{Print.patch actual}"

/// <summary>
/// Fails the test unless a compiled sound is the patch built by hand.
/// </summary>
/// <param name="expected">The patch built by hand with the older functions.</param>
/// <param name="compiled">The result of compiling the sound.</param>
let sameCompiled expected compiled =
    match compiled with
    | Ok actual -> samePatch expected actual
    | Error faults -> Assert.Fail $"refused: %A{faults}"

/// <summary>
/// Fails with both values when they differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value under test.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but found %A{actual}"

/// <summary>
/// The patch the documentation states for a wet and dry blend, built by hand: the dry sound times one less the wet, added to the effect times the wet.
/// </summary>
/// <param name="wet">The wet, from nothing to one, exclusive of one.</param>
/// <param name="effect">The effect as a patch with one input and one output.</param>
/// <param name="patch">The dry sound.</param>
/// <returns>The patch of the dry sound followed by the blend.</returns>
let blend wet effect patch =
    let dry = Fonia.Synth.Synth.gain (1.0 - wet) Patch.wire
    let wetted = effect |> Fonia.Synth.Synth.gain wet
    Operators.sequence patch (Operators.merge (Operators.split Patch.wire (Operators.alongside dry wetted)) Patch.wire)
