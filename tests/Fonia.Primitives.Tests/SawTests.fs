module Fonia.Primitives.Tests.SawTests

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

let private sawBound = 9.0 * unitOfRounding

let private halfPeriod = 2147483648L

/// <summary>
/// The saw of a pitch in exact rationals: the naive saw of the phase, (steps less half a period) over half a period, less
/// the exact residual, each sample with the increment that led to it for the step after and the one that leaves it for the
/// step before.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The exact value of each sample.</returns>
let private exactSaw pitch start clock length =
    [| for steps, led, leaving in flanked pitch start clock length ->
           let naive = { Numerator = bigint (int64 steps - halfPeriod); Denominator = bigint halfPeriod }
           minus naive (exactResidual (bigint steps) (bigint led) (bigint leaving)) |]

/// <summary>
/// The samples of a block that are further than the sawBound from the exact saw.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="block">The block under test.</param>
/// <returns>The indices of the samples that differ.</returns>
let private farFromExact pitch start clock block =
    let exact = exactSaw pitch start clock (Array.length block)
    [ for index in 0 .. Array.length block - 1 do
          if not (within (Array.item index exact) sawBound (float (Array.item index block))) then
              yield index ]

/// <summary>
/// A block made by a variation of the kernel: the naive saw less a different residual.
/// </summary>
/// <param name="residual">The residual of the steps, the increment that led and the increment that leaves.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private withResidual residual pitch start clock length =
    flanked pitch start clock length |> Array.map (fun (steps, led, leaving) -> SawWave.naive steps - residual steps led leaving)

/// <summary>
/// The saw of every case, in both forms and from every start, is the exact saw to the analysed bound: the naive saw of the
/// integer phase less the exact residual, the increment that led to the sample for the window after the step and the one
/// that leaves it for the window before.
/// </summary>
/// <remarks>
/// The bound is 9 units of rounding, 9 * 2^-24, analysed before the kernel was run: the residual lies within 8 units of its
/// exact value (StepResidualTests), the naive saw is rounded once (half a unit at most, its magnitude being at most one)
/// and the subtraction rounds a result of magnitude at most one (half a unit at most).
/// </remarks>
[<Fact>]
let ``the saw equals the exact saw of the increments that flank each sample`` () =
    for name, pitch in cases do
        for start in starts do
            for form in [ ByNumbers; ByLanes ] do
                let block, _ = blockOf BandLimitedSaw form pitch (Phase.ofSteps start) 13L 300
                same (name, start, []) (name, start, farFromExact pitch start 13L block)

/// <summary>
/// Planted wrong answers are each refused by the check against the exact saw: a residual of the wrong sign, the increment
/// of the wrong sample under a glide, a window one sample off, and a residual left out.
/// </summary>
[<Fact>]
let ``the check refuses a wrong sign, the wrong sample's increment, a window off by one and no residual`` () =
    let narrow steps led leaving =
        match steps = StepResidual.reach led - 1u with
        | true -> 0.0f
        | false -> StepResidual.number steps led leaving

    let wide steps led leaving =
        match StepResidual.number steps led leaving, steps = StepResidual.reach led with
        | 0.0f, true -> -0.25f
        | value, _ -> value

    let mutants =
        [ "wrong sign", (fun steps led leaving -> -(StepResidual.number steps led leaving))
          "increment of the wrong sample", (fun steps led leaving -> StepResidual.number steps leaving led)
          "window too narrow", narrow
          "window too wide", wide
          "no residual", (fun _ _ _ -> 0.0f) ]

    for name, residual in mutants do
        let refused =
            [ for _, pitch in cases do
                  for start in starts do
                      yield not (farFromExact pitch start 13L (withResidual residual pitch start 13L 300)).IsEmpty ]

        if not (List.exists id refused) then
            Assert.Fail $"the planted answer '{name}' passes the check"

    let first = withResidual (fun steps _ leaving -> StepResidual.number steps leaving leaving) (snd (List.item 9 cases)) 0u 13L 300
    same false (farFromExact (snd (List.item 9 cases)) 0u 13L first).IsEmpty

/// <summary>
/// Away from the two samples of a step the saw is the naive saw, bit for bit: the exact value (steps less half a period over
/// half a period, exact in a double) rounded once to float32.
/// </summary>
[<Fact>]
let ``away from a step the saw is the naive saw bit for bit`` () =
    let increment = 89872191u
    let reach = StepResidual.reach increment
    let block, _ = blockOf BandLimitedSaw ByLanes (heldSteps increment) (Phase.ofSteps 0x12345679u) 0L 4096
    let phases = flanked (heldSteps increment) 0x12345679u 0L 4096

    let awayFromSteps =
        [ for index in 0..4095 do
              let steps, _, _ = Array.item index phases

              if steps >= reach && 0u - steps >= reach then
                  yield index, steps ]

    same true (awayFromSteps.Length > 3500)

    for index, steps in awayFromSteps do
        let expected = float32 (float (int64 steps - halfPeriod) / float halfPeriod)
        same (BitConverter.SingleToUInt32Bits expected) (BitConverter.SingleToUInt32Bits(Array.item index block))

/// <summary>
/// The sample on the wrap, at a phase of zero, has the value of the midpoint of the step, zero, exactly, whatever the
/// increment; with an increment of zero there is no smoothing and it is the naive value, minus one.
/// </summary>
[<Fact>]
let ``the sample on the wrap is the midpoint of the step`` () =
    for increment in [ 1u; 8u; 89872191u; 0x7FFFFFFFu; 0x80000000u; 0xFFFFFFF0u ] do
        let block, _ = blockOf BandLimitedSaw ByLanes (heldSteps increment) Phase.zero 0L 1
        same 0 (BitConverter.SingleToInt32Bits(Array.item 0 block))

    let still, stillEnd = blockOf BandLimitedSaw ByLanes (heldSteps 0u) Phase.zero 0L 5
    same (Array.create 5 -1.0f) still
    same Phase.zero stillEnd

/// <summary>
/// The mean over a whole number of periods at an exact divisor of the rate is zero, within the analysed bound, from any
/// start: the sampled smoothing has no energy at the zero harmonic, because the factor of every harmonic that lands there is
/// the sinc at a whole number.
/// </summary>
/// <remarks>
/// The bound is the sum of the errors of every sample over their number: half a unit for each sample's two roundings and
/// 8 units more for the two samples of the windows in each period, that is 0.5 + 16/N units, where one unit is 2^-24.
/// </remarks>
[<Fact>]
let ``the mean over whole periods at an exact divisor is zero`` () =
    for period in [ 16; 64; 1024 ] do
        for start in [ 0u; 0x01234567u; 0x9ABCDEF0u ] do
            let increment = uint32 (4294967296L / int64 period)
            let block, _ = blockOf BandLimitedSaw ByLanes (heldSteps increment) (Phase.ofSteps start) 0L (3 * period)
            let mean = (block |> Array.sumBy float) / float (3 * period)
            same true (abs mean <= (0.5 + 16.0 / float period) * unitOfRounding)

/// <summary>
/// The harmonics of whole periods of the saw, from a start, in both forms, against the closed form of the sampled
/// smoothing of the ideal series, to the analysed bound; and the stored reference's harmonics against the ideal series, so
/// that the vectors are shown to be the ideal.
/// </summary>
/// <param name="make">The function that makes the samples from the increment, the start and the length.</param>
/// <returns>The period, the start and the harmonic of each violation.</returns>
/// <remarks>
/// The bound for a harmonic is one unit plus 32/N units (one unit is 2^-24): the transform divides the sum of the sample
/// errors by the count of samples and multiplies by two; half a unit of rounding for every sample, and 8 units for the two
/// samples of the windows in each of the periods. The closed form is summed to 1e-13. The droop that the method brings
/// towards half the rate is not a tolerance: it is the prediction, and it is large (at N = 64 the top harmonic of the saw
/// keeps 43 per cent of the ideal one), so a kernel without its residual, or with one of the wrong scale, is far outside the
/// bound.
/// </remarks>
let private spectrumViolations make =
    [ for period in [ 64; 1024 ] do
          let stored = StoredVectors.rows 3 $"shapes/saw/period-{period}"
          let reference = amplitudes (stored |> Array.map (fun row -> row[2]))
          let phases = stored |> Array.map (fun row -> uint32 row[0])
          let increment = uint32 (Array.item 1 (Array.item 0 stored))
          same 0u (Array.item 0 phases)
          same (uint32 (4294967296L / int64 period)) increment

          for start in [ 0u; 0x01234567u; 0xC0DE1234u ] do
              let values = make increment start (2 * period)
              let found = amplitudes values
              let bound = unitOfRounding * (1.0 + 32.0 / float period) + 1e-12

              for harmonic in 1 .. period / 2 - 1 do
                  let expected = predicted SawWave period start harmonic
                  let ideal = ideal SawWave harmonic

                  if start = 0u then
                      same true (Complex.Abs(Array.item (2 * harmonic) reference - ideal) < 1e-12)

                  if Complex.Abs(Array.item (2 * harmonic) found - expected) > bound then
                      yield period, start, harmonic ]

/// <summary>
/// At the stored exact-period pitches and at three offset starts, every harmonic below half the rate is the one the sampled
/// smoothing predicts, in both forms.
/// </summary>
[<Fact>]
let ``the harmonics of the saw are those of the smoothed series folded by the sampling`` () =
    for form in [ ByNumbers; ByLanes ] do
        let make increment start length = fst (blockOf BandLimitedSaw form (heldSteps increment) (Phase.ofSteps start) 0L length) |> Array.map float
        same [] (spectrumViolations make |> List.truncate 5)

/// <summary>
/// Planted wrong answers for the spectrum: a residual left out (the naive saw), one of twice the scale, and one of the wrong
/// sign are each refused.
/// </summary>
[<Fact>]
let ``the check of the spectrum refuses no residual, twice the residual and the wrong sign`` () =
    let made scale increment start length =
        withResidual (fun steps led leaving -> scale * StepResidual.number steps led leaving) (heldSteps increment) start 0L length |> Array.map float

    for name, scale in [ "none", 0.0f; "twice", 2.0f; "wrong sign", -1.0f ] do
        if (spectrumViolations (fun increment start length -> made scale increment start length)).IsEmpty then
            Assert.Fail $"the planted residual '{name}' passes the check of the spectrum"

/// <summary>
/// The vector form gives the bits of the scalar form and the same last phase, on every pinned length, at every case.
/// </summary>
[<Fact>]
let ``the lanes of the saw give the bits of its numbers`` () =
    for _, pitch in cases do
        for start in starts do
            formsAgree BandLimitedSaw pitch start

/// <summary>
/// The phase returned is the start plus the sum of the increments, exactly, and an empty block returns the phase it was
/// given.
/// </summary>
[<Fact>]
let ``the phase returned is the start plus the exact sum of the increments`` () =
    for _, pitch in cases do
        for form in [ ByNumbers; ByLanes ] do
            let _, next = blockOf BandLimitedSaw form pitch (Phase.ofSteps 0xABCDEF01u) 3L 77
            let (Phase.Phase steps) = next
            let sum = Array.init 77 (incrementOf pitch 3L) |> Array.fold (+) 0xABCDEF01u
            same sum steps

            let _, same' = blockOf BandLimitedSaw form pitch (Phase.ofSteps 5u) 3L 0
            same (Phase.ofSteps 5u) same'

/// <summary>
/// Any cut of the same span of samples into two blocks, the second begun from the first's returned phase on the clock where
/// it stopped, gives the same bits and the same last phase as the whole, whatever the pitch, in both forms: the first
/// sample of the second block reads the increment that led to it from the clock.
/// </summary>
[<Property(MaxTest = 400)>]
let ``a block of the saw cut anywhere gives the same bits and the same final phase`` () =
    let cuts = Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip3 pitches cuts (Gen.zip (Gen.choose (0, Int32.MaxValue)) (Gen.choose (0, 150))))) (fun (pitch, (length, cut), (start, clock)) ->
        cutAgrees BandLimitedSaw pitch length cut start clock)

/// <summary>
/// The blocks that the pinned lengths make, three in a row in every order, give the bits and the final phase of one block of
/// their sum, at held and gliding pitches, in both forms.
/// </summary>
[<Fact>]
let ``every run of three of the pinned block lengths of the saw equals the whole`` () = everyRunOfThreeEqualsTheWhole BandLimitedSaw

/// <summary>
/// A planted wrong answer for block-length independence: a block that begins each cut with no increment that led to its
/// first sample is refused by the cut check.
/// </summary>
[<Fact>]
let ``the cut check refuses a block that forgets the increment that led to its first sample`` () =
    let pitch = Pitch.gliding rate (rampOf 0L 1500.0 400L 21000.0)

    let forgetful clock length cut =
        let phase = Phase.ofSteps 0x1000u
        let whole = withResidual StepResidual.number pitch 0x1000u clock length
        let second = withResidual (fun steps _ leaving -> StepResidual.number steps leaving leaving) pitch (let (Phase.Phase steps) = snd (blockOf BandLimitedSaw ByNumbers pitch phase clock cut) in steps) (clock + int64 cut) (length - cut)
        let first = withResidual StepResidual.number pitch 0x1000u clock cut
        patternsOf whole = patternsOf (Array.append first second)

    same false (List.forall id [ for cut in 1..60 -> forgetful 0L 100 cut ])
