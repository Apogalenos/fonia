module Fonia.Flow.Tests.PhaseTests

open System
open Xunit
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport

/// <summary>
/// The number of a float64 as the expression holds it, written out by hand.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

let private unit53 = Math.Pow(2.0, -53.0)

let private sweep = Move(n 200.0, n 2000.0, n 1.5, Linear)

let private steady = Constant(n 440.0)

let private vibrato = Add(steady, Scaled(Sine(Constant(n 5.0), n 1.0), n 60.0))

/// <summary>
/// The part of the phase of an exponential sweep that the kernel of two to a power carries: the size of the term whose
/// relative error is the kernel's.
/// </summary>
/// <param name="time">The seconds.</param>
/// <returns>The magnitude of the term, in turns.</returns>
let private exponentialTerm time =
    let span = 3000.0 - 100.0
    let position = 10.0 * Math.Min(time, 2.0) / 2.0
    span * 2.0 / (1023.0 * 10.0 * Math.Log 2.0) * Math.Pow(2.0, position)

/// <summary>
/// The forms with a table, by name: the expression, and the largest error the phase may have at a time against the
/// table, in turns.
/// </summary>
/// <returns>The name, the expression and the bound of each form.</returns>
/// <remarks>
/// Analysed, not measured. The float64 operations of a closed form round at most a handful of times: one for the
/// product of a steady frequency, 16 for the sums of a sweep with the hold and the join, each half a unit of 2 to the
/// -53 of the magnitude of the phase: 16 times 2 to the -53 times the phase. The exponential sweep adds the error of
/// two to a power: the fraction of the exponent is rounded to float32 (2 to the -24, which is 4.2e-8 of the power) and
/// the kernel is within 1.11 units in the last place (6.6e-8), so 2e-7 of the term; the integer part of the exponent is
/// exact. The vibrato adds the cosine of the phase kernel, within 2.4 units in the last place, 1.4e-7, and the step of
/// the phase, 2 to the -32 of a turn, 1.5e-9, so 1.6e-7 of the depth over two pi times the rate. All of them hold up to
/// the largest time of each table, where the phase is 2 to the 20 turns: there one unit of 2 to the -53 of the phase
/// is 2 to the -33 turns, below a step of the integer phase of the kernels.
/// </remarks>
let private forms () =
    [ "constant", steady, (fun _ turns -> 2.0 * unit53 * abs turns)
      "linear", sweep, (fun _ turns -> 16.0 * unit53 * abs turns)
      "exponential",
      Move(n 100.0, n 3000.0, n 2.0, Ease.exponentialIn),
      (fun time turns -> 2.0e-7 * exponentialTerm time + 16.0 * unit53 * abs turns)
      "vibrato", vibrato, (fun _ turns -> 60.0 / (2.0 * Math.PI * 5.0) * 1.6e-7 + 16.0 * unit53 * abs turns)
      "sequence",
      Sequence([ { StretchFlow = sweep; StretchDuration = n 1.0 } ], Constant(n 880.0)),
      (fun _ turns -> 24.0 * unit53 * abs turns) ]

/// <summary>
/// The greatest frequency of a form, in hertz: how far its phase moves in one step of the time.
/// </summary>
/// <param name="name">The form's name.</param>
/// <returns>The hertz.</returns>
/// <remarks>
/// The largest time of a table is the greatest double whose phase is below 2 to the 20 turns, so the phase there is
/// below that by less than the frequency times one step of the time (the gap to the next double); exact equality to
/// 2 to the 20 cannot hold, because a time is a double and a phase is not made of whole steps of it.
/// </remarks>
let private greatestFrequency name =
    match name with
    | "constant" -> 440.0
    | "linear" -> 2000.0
    | "exponential" -> 3000.0
    | "vibrato" -> 500.0
    | _ -> 880.0

/// <summary>
/// The phase of a frequency that is known to have one.
/// </summary>
/// <param name="frequency">The frequency expression.</param>
/// <returns>The phase.</returns>
let private phaseOf frequency =
    match Phase.ofFrequency frequency with
    | Ok phase -> phase
    | Error refusal -> failwith $"%A{refusal}"

/// <summary>
/// Each closed form has its phase within its analysed bound of the 50-digit integral at every stored time, the largest
/// time of the form included.
/// </summary>
[<Fact>]
let ``each closed form has its phase within its analysed bound of the integral`` () =
    for name, frequency, bound in forms () do
        let times = stored $"phase/{name}-times"
        let expected = stored $"phase/{name}-turns"
        let phase = phaseOf frequency
        same true (times.Length > 400)

        for index in 0 .. times.Length - 1 do
            let actual = Phase.turnsAt phase times[index]
            let error = abs (actual - expected[index])

            if not (error <= bound times[index] expected[index]) then
                Assert.Fail $"{name} at {times[index]}: {actual} against {expected[index]}, error {error}, bound {bound times[index] expected[index]}"

        let largest = times[times.Length - 1]
        let step = Math.BitIncrement largest - largest
        same true (abs (expected[expected.Length - 1] - 1048576.0) <= greatestFrequency name * step)

/// <summary>
/// A time before the start has no phase yet; a sequence's join is continuous to the bit: the phase at the cut is the
/// phase of the first flow at the cut.
/// </summary>
[<Fact>]
let ``the phase is zero before the start and continuous at a join`` () =
    let phase = phaseOf (steady)
    same 0.0 (Phase.turnsAt phase 0.0)
    same 0.0 (Phase.turnsAt phase -1.0)
    same 0.0 (Phase.turnsAt phase -0.0)
    let cut = phaseOf (Sequence([ { StretchFlow = sweep; StretchDuration = n 1.0 } ], Constant(n 880.0)))
    same (Phase.turnsAt (phaseOf sweep) 1.0) (Phase.turnsAt cut 1.0)

/// <summary>
/// A sine added to a constant is the same phase whichever side it is on, and with its amplitude scaled or in the sine.
/// </summary>
[<Fact>]
let ``a steady sine added to a constant gives one phase however it is written`` () =
    let scaled = vibrato
    let reversed = Add(Scaled(Sine(Constant(n 5.0), n 1.0), n 60.0), steady)
    let inside = Add(steady, Sine(Constant(n 5.0), n 60.0))

    for time in [ 0.0; 0.1; 0.3; 1.0; 2.5; 100.0 ] do
        let expected = BitConverter.DoubleToUInt64Bits(Phase.turnsAt (phaseOf scaled) time)
        same expected (BitConverter.DoubleToUInt64Bits(Phase.turnsAt (phaseOf reversed) time))
        same expected (BitConverter.DoubleToUInt64Bits(Phase.turnsAt (phaseOf inside) time))

/// <summary>
/// Every form with no exact phase is refused with the typed error that names it.
/// </summary>
[<Fact>]
let ``every other frequency is refused with the form named`` () =
    let refused expression =
        match Phase.ofFrequency expression with
        | Ok _ -> failwith $"accepted %A{expression}"
        | Error refusal -> refusal

    let wave = Sine(Constant(n 5.0), n 1.0)
    same FrequencyModulated (refused (Modulated(steady, steady)))
    same FrequencyMorphed (refused (Morph(steady, steady, steady)))
    same FrequencyClamped (refused (Clamp(n 0.0, n 1.0, steady)))
    same FrequencyFromNow (refused (FromNow(n 1.0, n 1.0, Linear)))
    same FrequencyScaled (refused (Scaled(steady, n 2.0)))
    same FrequencyIsSine (refused wave)
    same (FrequencyEaseNotClosed Smooth) (refused (Move(n 1.0, n 2.0, n 1.0, Smooth)))
    same (FrequencyEaseNotClosed Ease.exponentialOut) (refused (Move(n 1.0, n 2.0, n 1.0, Ease.exponentialOut)))
    same FrequencySumNotClosed (refused (Add(steady, steady)))
    same FrequencySumNotClosed (refused (Add(sweep, wave)))
    same FrequencySumNotClosed (refused (Add(wave, wave)))
    same FrequencyNestedSine (refused (Add(steady, Sine(sweep, n 60.0))))
    same FrequencyModulated (refused (Sequence([ { StretchFlow = Modulated(steady, steady); StretchDuration = n 1.0 } ], steady)))
    same FrequencyFromNow (refused (Sequence([ { StretchFlow = steady; StretchDuration = n 1.0 } ], FromNow(n 1.0, n 1.0, Linear))))
