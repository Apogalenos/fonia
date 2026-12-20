module Fonia.Primitives.Tests.PulseTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.ExactSupport
open Fonia.Primitives.Tests.ShapeSupport
open Fonia.Primitives.Tests.ShapeSpectra
open Fonia.Primitives.Tests.StepResidualTests

let private pulseBound = 18.0 * unitOfRounding

/// <summary>
/// The duty of a number of steps that must be valid.
/// </summary>
/// <param name="threshold">The steps, not zero.</param>
/// <returns>The duty.</returns>
let private dutyOf threshold =
    match Duty.ofThreshold threshold with
    | Ok duty -> duty
    | Error error -> failwith $"a duty of the test is refused: %A{error}"

let private thresholds = [ 0x80000000u; 0x40000000u; 429496730u; 1u; 5u; 0xFFFFFFFFu; 0xFFFFFF00u; 89872191u ]

/// <summary>
/// The pulse of a pitch in exact rationals: plus one below the threshold and minus one from it, plus the exact residual of
/// the phase, less the exact residual of the phase counted from the threshold; the increments that flank each sample are
/// those of the saw.
/// </summary>
/// <param name="threshold">The steps at which the pulse falls.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The exact value of each sample.</returns>
let private exactPulse threshold pitch start clock length =
    [| for steps, led, leaving in flanked pitch start clock length ->
           let naive = wholeOf (match steps < threshold with true -> 1 | false -> -1)
           let up = exactResidual (bigint steps) (bigint led) (bigint leaving)
           let down = exactResidual (bigint (steps - threshold)) (bigint led) (bigint leaving)
           minus (plus naive up) down |]

/// <summary>
/// The indices of the samples of a block that are further than the pulse bound from the exact pulse.
/// </summary>
/// <param name="threshold">The steps at which the pulse falls.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="block">The block under test.</param>
/// <returns>The indices of the samples that differ.</returns>
let private farFromExact threshold pitch start clock block =
    let exact = exactPulse threshold pitch start clock (Array.length block)
    [ for index in 0 .. Array.length block - 1 do
          if not (within (Array.item index exact) pulseBound (float (Array.item index block))) then
              yield index ]

/// <summary>
/// A block made by a variation of the kernel.
/// </summary>
/// <param name="make">The value of a sample from its steps and its two flanking increments.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private made make pitch start clock length =
    flanked pitch start clock length |> Array.map (fun (steps, led, leaving) -> make steps led leaving)

/// <summary>
/// Every duty, case and start gives, in both forms, the exact pulse to the analysed bound: the naive pulse plus the exact
/// residual of the step up at the wrap less that of the step down at the duty.
/// </summary>
/// <remarks>
/// The bound is 18 units of rounding, 18 * 2^-24, analysed before the kernel was run: each of the two residuals lies within
/// 8 units of its exact value (StepResidualTests), and each of the two additions and subtractions rounds a result of
/// magnitude below two, half a unit of the next binade, one unit at most. Away from the windows both residuals are zero and
/// the value is the exact plus or minus one.
/// </remarks>
[<Fact>]
let ``the pulse equals the exact pulse of the increments that flank each sample`` () =
    for threshold in thresholds do
        for name, pitch in cases do
            for start in starts do
                for form in [ ByNumbers; ByLanes ] do
                    let block, _ = blockOf (BandLimitedPulse(dutyOf threshold)) form pitch (Phase.ofSteps start) 13L 200
                    same (threshold, name, start, []) (threshold, name, start, farFromExact threshold pitch start 13L block)

/// <summary>
/// Planted wrong answers are refused by the check against the exact pulse: a residual of the wrong sign for the step down,
/// the duty's complement, the increment of the wrong sample, and a step down left out.
/// </summary>
[<Fact>]
let ``the check refuses a wrong sign, a duty complement, the wrong sample's increment and a missing step`` () =
    let mutants =
        [ "wrong sign of the step down", (fun threshold steps led leaving -> (PulseWave.naive threshold steps + StepResidual.number steps led leaving) + StepResidual.number (steps - threshold) led leaving)
          "duty complement", (fun threshold steps led leaving -> PulseWave.number (0u - threshold) steps led leaving)
          "increment of the wrong sample", (fun threshold steps led leaving -> PulseWave.number threshold steps leaving led)
          "no step down", (fun threshold steps led leaving -> PulseWave.naive threshold steps + StepResidual.number steps led leaving) ]

    for name, make in mutants do
        let refused =
            [ for threshold in thresholds do
                  for _, pitch in cases do
                      for start in starts do
                          yield not (farFromExact threshold pitch start 13L (made (make threshold) pitch start 13L 200)).IsEmpty ]

        if not (List.exists id refused) then
            Assert.Fail $"the planted answer '{name}' passes the check"

/// <summary>
/// Away from the four samples of the two steps the pulse is the naive pulse, plus or minus one, bit for bit.
/// </summary>
[<Fact>]
let ``away from its steps the pulse is plus or minus one exactly`` () =
    let increment = 89872191u
    let reach = StepResidual.reach increment

    for threshold in [ 429496730u; 0x80000000u ] do
        let block, _ = blockOf (BandLimitedPulse(dutyOf threshold)) ByLanes (heldSteps increment) (Phase.ofSteps 0x12345679u) 0L 4096

        let away =
            [ for index, (steps, _, _) in flanked (heldSteps increment) 0x12345679u 0L 4096 |> Array.indexed do
                  let nearWrap = steps < reach || 0u - steps < reach
                  let shifted = steps - threshold
                  let nearDuty = shifted < reach || 0u - shifted < reach

                  if not nearWrap && not nearDuty then
                      yield index, (match steps < threshold with true -> 1.0f | false -> -1.0f) ]

        same true (away.Length > 3000)

        for index, expected in away do
            same expected (Array.item index block)

/// <summary>
/// The samples on the two steps have the value of the midpoint of each jump: the wrap, zero; the duty, zero.
/// </summary>
[<Fact>]
let ``the sample on a step is the midpoint of the jump`` () =
    for threshold in [ 429496730u; 0x80000000u ] do
        let up, _ = blockOf (BandLimitedPulse(dutyOf threshold)) ByLanes (heldSteps 89872191u) Phase.zero 0L 1
        same 0 (BitConverter.SingleToInt32Bits(Array.item 0 up))

/// <summary>
/// The mean over whole periods at an exact divisor of the rate is 2d - 1, that of the reference, within the analysed bound,
/// from any start and for every duty: the factor of the sampled smoothing is zero at the zero harmonic's folds.
/// </summary>
/// <remarks>
/// Away from the windows every sample is exact; the four samples of the two windows in each period are each within 18 units
/// of the exact smoothed value (the sampled smoothing has the exact mean), so the mean is within 4 * 18 / N units, 2^-24 each.
/// </remarks>
[<Fact>]
let ``the mean over whole periods at an exact divisor is two d minus one`` () =
    for threshold in thresholds do
        for period in [ 16; 64; 1024 ] do
            for start in [ 0u; 0x01234567u; 0x9ABCDEF0u ] do
                let increment = uint32 (4294967296L / int64 period)
                let block, _ = blockOf (BandLimitedPulse(dutyOf threshold)) ByLanes (heldSteps increment) (Phase.ofSteps start) 0L (3 * period)
                let mean = (block |> Array.sumBy float) / float (3 * period)
                let level = (2.0 * float threshold - 4294967296.0) / 4294967296.0
                same true (abs (mean - level) <= 72.0 * unitOfRounding / float period + 1e-15)

/// <summary>
/// The violations of the spectrum check for one duty: the harmonics of whole periods, against the closed form of the sampled
/// smoothing, and the stored reference against the ideal series.
/// </summary>
/// <param name="name">The stored shape's name.</param>
/// <param name="threshold">The steps at which the pulse falls.</param>
/// <param name="make">The function that makes the samples from the increment, the start and the length.</param>
/// <returns>The period, the start and the harmonic of each violation.</returns>
/// <remarks>
/// The bound for a harmonic is 144 units over N plus 1e-12: the transform divides by the count of samples and multiplies by
/// two, only the four samples of the windows in each period carry an error, and each is within 18 units, one unit being 2^-24.
/// </remarks>
let private spectrumViolations name threshold make =
    [ for period in [ 64; 1024 ] do
          let stored = StoredVectors.rows 3 $"shapes/{name}/period-{period}"
          let reference = amplitudes (stored |> Array.map (fun row -> row[2]))
          let increment = uint32 (Array.item 1 (Array.item 0 stored))
          same (uint32 (4294967296L / int64 period)) increment

          for start in [ 0u; 0x01234567u; 0xC0DE1234u ] do
              let found = amplitudes (make increment start (2 * period))
              let bound = 144.0 * unitOfRounding / float period + 1e-12

              for harmonic in 1 .. period / 2 - 1 do
                  let expected = predicted (PulseWave threshold) period start harmonic

                  if start = 0u then
                      same true (Complex.Abs(Array.item (2 * harmonic) reference - ideal (PulseWave threshold) harmonic) < 1e-12)

                  if Complex.Abs(Array.item (2 * harmonic) found - expected) > bound then
                      yield period, start, harmonic ]

let private stored = [ "pulse-050", 0x80000000u; "pulse-025", 0x40000000u; "pulse-010", 429496730u ]

/// <summary>
/// At the stored exact-period pitches of the three stored duties and at three offset starts, every harmonic below half the
/// rate is the one the sampled smoothing predicts, in both forms.
/// </summary>
[<Fact>]
let ``the harmonics of the pulse are those of the smoothed series folded by the sampling`` () =
    for name, threshold in stored do
        for form in [ ByNumbers; ByLanes ] do
            let make increment start length =
                fst (blockOf (BandLimitedPulse(dutyOf threshold)) form (heldSteps increment) (Phase.ofSteps start) 0L length) |> Array.map float

            same (name, []) (name, spectrumViolations name threshold make |> List.truncate 5)

/// <summary>
/// Planted wrong answers for the spectrum: no residual at all, the residual of the step down left out, and the duty's
/// complement are each refused.
/// </summary>
[<Fact>]
let ``the check of the spectrum refuses no residual, no step down and a duty complement`` () =
    let mutants =
        [ "none", (fun threshold steps _ _ -> PulseWave.naive threshold steps)
          "no step down", (fun threshold steps led leaving -> PulseWave.naive threshold steps + StepResidual.number steps led leaving)
          "complement", (fun threshold steps led leaving -> PulseWave.number (0u - threshold) steps led leaving) ]

    for mutant, make in mutants do
        let refused =
            [ for name, threshold in stored do
                  let made increment start length = made (make threshold) (heldSteps increment) start 0L length |> Array.map float
                  yield not (spectrumViolations name threshold made).IsEmpty ]

        if not (List.exists id refused) then
            Assert.Fail $"the planted answer '{mutant}' passes the check of the spectrum"

/// <summary>
/// The vector form gives the bits of the scalar form and the same last phase, on every pinned length, at every case and duty.
/// </summary>
[<Fact>]
let ``the lanes of the pulse give the bits of its numbers`` () =
    for threshold in thresholds do
        for _, pitch in cases do
            for start in starts do
                formsAgree (BandLimitedPulse(dutyOf threshold)) pitch start

/// <summary>
/// Any cut of the same span into two blocks gives the same bits and the same last phase as the whole, whatever the pitch and
/// the duty, in both forms.
/// </summary>
[<Property(MaxTest = 400)>]
let ``a block of the pulse cut anywhere gives the same bits and the same final phase`` () =
    let cuts = Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip3 (Gen.zip pitches (Gen.elements thresholds)) cuts (Gen.zip (Gen.choose (0, Int32.MaxValue)) (Gen.choose (0, 150))))) (fun ((pitch, threshold), (length, cut), (start, clock)) ->
        cutAgrees (BandLimitedPulse(dutyOf threshold)) pitch length cut start clock)

/// <summary>
/// The blocks that the pinned lengths make, three in a row in every order, give the bits and the final phase of one block of
/// their sum, at held and gliding pitches, in both forms.
/// </summary>
[<Fact>]
let ``every run of three of the pinned block lengths of the pulse equals the whole`` () =
    everyRunOfThreeEqualsTheWhole (BandLimitedPulse(dutyOf 429496730u))

/// <summary>
/// The duty maker accepts a fraction strictly between nothing and one whose steps, to the nearest whole number with ties to
/// even, lie from 1 to 2^32 - 1, and refuses everything else, with the stored duties among the accepted.
/// </summary>
[<Fact>]
let ``the duty maker refuses nothing, one, what is not a number and the ties that round out of range`` () =
    let steps duty =
        match duty with
        | Ok(Duty.Duty threshold) -> Some threshold
        | Error _ -> None

    same (Some 0x80000000u) (steps (Duty.create 0.5))
    same (Some 0x40000000u) (steps (Duty.create 0.25))
    same (Some 429496730u) (steps (Duty.create 0.1))
    same (Some 1u) (steps (Duty.create (0.6 / 4294967296.0)))
    same (Some 4294967295u) (steps (Duty.create (1.0 - 1.0 / 4294967296.0)))

    for refused in [ 0.0; 1.0; -0.25; 1.5; Double.NaN; Double.PositiveInfinity; Double.NegativeInfinity; 0.5 / 4294967296.0; 1.0 - 0.5 / 4294967296.0; 1e-300 ] do
        same None (steps (Duty.create refused))

    same None (steps (Duty.ofThreshold 0u))
    same (Some 7u) (steps (Duty.ofThreshold 7u))

/// <summary>
/// For any fraction in the open unit interval the steps are the nearest whole number to the exact product, ties to even,
/// built by hand on unbounded integers, or the duty is refused when that number is 0 or 2^32.
/// </summary>
[<Property(MaxTest = 5000)>]
let ``a duty is the exact fraction rounded by hand`` () =
    let fractions = Gen.oneof [ Gen.map (fun word -> float word / 4294967296.0) (Gen.choose (0, Int32.MaxValue)); Gen.map (fun unit -> float unit / 8589934592.0) (Gen.choose (0, 20)); Gen.map (fun word -> 1.0 - float word / 8589934592.0) (Gen.choose (0, 20)); Gen.map (fun word -> float word / 1000.0) (Gen.choose (0, 1000)) ]

    Prop.forAll (Arb.fromGen fractions) (fun fraction ->
        let exact = fractionOf fraction
        let rounded = nearestEven (exact.Numerator * period) exact.Denominator

        match Duty.create fraction, rounded >= 1I && rounded <= period - 1I with
        | Ok(Duty.Duty threshold), true -> bigint threshold = rounded
        | Error _, false -> true
        | _ -> false)
