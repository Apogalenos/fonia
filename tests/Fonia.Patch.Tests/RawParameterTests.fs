module Fonia.Patch.Tests.RawParameterTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// The patch of a noise source written into a delay of the length asked for, carried as it was asked.
/// </summary>
/// <param name="seconds">The delay in seconds, whatever it is.</param>
/// <returns>The patch with the delay at index one.</returns>
let private delayedBy seconds =
    settled
        { Draft.Inputs = 0
          Outputs = [ 1 ]
          Nodes = [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []; node (Prim.Delay(key "d", real64 seconds)) [ 0 ] ] }

/// <summary>
/// The patch of a pulse of the step count asked for, carried as it was asked.
/// </summary>
/// <param name="steps">The steps at which the pulse falls, whatever they are.</param>
/// <returns>The patch with the pulse at index zero.</returns>
let private pulsedBy steps =
    settled
        { Draft.Inputs = 0
          Outputs = [ 0 ]
          Nodes = [ node (Prim.Pulse(key "p", steps, steady 110.0)) [] ] }

/// <summary>
/// The faults of compiling a patch, empty when it compiled.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The faults.</returns>
let private faultsOfCompiling patch =
    match compiled patch with
    | Ok _ -> []
    | Error faults -> faults

/// <summary>
/// A delay below one sample is carried by the patch and refused by compile with the node and the number asked for.
/// </summary>
[<Fact>]
let ``a delay below one sample is refused with its node and its number`` () =
    same [ DelayTooShort(1, 48000, 0.0) ] (faultsOfCompiling (delayedBy 0.0))

    for samples in [ -1; -480; Int32.MinValue ] do
        let seconds = float samples / 48000.0
        same [ DelayTimeRefused(1, TimeNegative seconds) ] (faultsOfCompiling (delayedBy seconds))

/// <summary>
/// The edges of a delay length: one sample and a long one pass.
/// </summary>
[<Fact>]
let ``a delay of one sample and a delay of many are accepted`` () =
    for samples in [ 1; 2; 9600 ] do
        same [] (faultsOfCompiling (delayedBy (float samples / 48000.0)))

/// <summary>
/// The patch holds the number asked for, and a valid number gives the plan a ring of that length.
/// </summary>
[<Fact>]
let ``the patch holds the delay as asked and the plan the checked length`` () =
    same [ node (Prim.Delay(key "d", real64 0.0)) [ 0 ] ] (Patch.nodes (delayedBy 0.0) |> List.tail)
    same [ 7 ] (compiled (delayedBy (7.0 / 48000.0)) |> planOf |> Plan.rings)

/// <summary>
/// A pulse of no steps is refused with its node; the least and the greatest step count pass.
/// </summary>
[<Fact>]
let ``a pulse of no steps is refused and the edges of its steps are accepted`` () =
    same [ DutyRefused(0, NotStrictlyBetweenZeroAndOne 0.0) ] (faultsOfCompiling (pulsedBy 0u))

    for steps in [ 1u; 0x80000000u; UInt32.MaxValue ] do
        same [] (faultsOfCompiling (pulsedBy steps))

/// <summary>
/// The pulse's builder takes a fraction, carries the steps it rounds to, and carries a fraction no duty has as no steps.
/// </summary>
[<Fact>]
let ``the pulse builder carries the steps of a fraction or none`` () =
    let steps patch =
        match Patch.nodes patch with
        | [ { Prim = Prim.Pulse(_, found, _) } ] -> found
        | other -> failwith $"a pulse patch holds %A{other}"

    same 0x80000000u (steps (Patch.pulse (key "p") 0.5 (steady 110.0)))
    same 0x40000000u (steps (Patch.pulse (key "p") 0.25 (steady 110.0)))
    same 1u (steps (Patch.pulse (key "p") (1.0 / 4294967296.0) (steady 110.0)))

    for fraction in [ 0.0; 1.0; -0.5; 1.5; Double.NaN; Double.PositiveInfinity; Double.NegativeInfinity ] do
        same 0u (steps (Patch.pulse (key "p") fraction (steady 110.0)))
        same [ DutyRefused(0, NotStrictlyBetweenZeroAndOne 0.0) ] (faultsOfCompiling (Patch.pulse (key "p") fraction (steady 110.0)))

/// <summary>
/// A bad delay, a bad pulse and a bad biquad are all reported by one compile, in the order of their nodes.
/// </summary>
[<Fact>]
let ``a bad delay and a bad duty are reported with every other fault`` () =
    let highest = BiquadCoefficients.highestCutOffFraction * 48000.0

    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2; 3 ]
              Nodes =
                [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
                  node (Prim.Delay(key "d", real64 0.0)) [ 0 ]
                  node (Prim.Biquad(key "q", BiquadResponse.ofKind (Lowpass(30000.0, 0.0)))) [ 1 ]
                  node (Prim.Pulse(key "p", 0u, steady 110.0)) [] ] }

    let faults = faultsOfCompiling patch

    Assert.Equal(3, List.length faults)
    Assert.Contains(DelayTooShort(2, 48000, 0.0), faults)
    Assert.Contains(DutyRefused(1, NotStrictlyBetweenZeroAndOne 0.0), faults)
    Assert.Contains(BiquadRefused(3, [ CutOffOutsideRange(30000.0, highest); QualityOutsideRange(0.0, 0.001, 1000.0) ]), faults)

/// <summary>
/// A delay carried unchecked is written as the eight bytes of its number, and two different numbers or step counts never share a hash.
/// </summary>
[<Fact>]
let ``an unchecked delay is written as its double and different numbers hash differently`` () =
    let differing first second =
        Array.zip (PatchHash.encode first) (PatchHash.encode second) |> Array.filter (fun (a, b) -> a <> b) |> Array.length

    same (Array.length (PatchHash.encode (delayedBy (1.0 / 48000.0)))) (Array.length (PatchHash.encode (delayedBy (-1.0 / 48000.0))))
    same 1 (differing (delayedBy (1.0 / 48000.0)) (delayedBy (-1.0 / 48000.0)))
    same 2 (differing (delayedBy (1.0 / 48000.0)) (delayedBy (2.0 / 48000.0)))
    Assert.NotEqual<string>(PatchHash.hash (delayedBy 0.0), PatchHash.hash (delayedBy (1.0 / 48000.0)))
    Assert.NotEqual<string>(PatchHash.hash (pulsedBy 0u), PatchHash.hash (pulsedBy 1u))
