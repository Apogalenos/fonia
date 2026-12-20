module Fonia.Primitives.Tests.TriangleTests

open System
open System.Numerics
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.ExactSupport
open Fonia.Primitives.Tests.ShapeSupport
open Fonia.Primitives.Tests.ShapeSpectra
open Fonia.Primitives.Tests.StepResidualTests

let private triangleBound = 22.0 * unitOfRounding

let private quarter = 0x40000000u

let private threeQuarters = 0xC0000000u

let private startsAtCorners = starts @ [ 0x3FFFFF00u; 0x3FFFFF07u; 0xBFFFFF03u; 0xBFFFFF07u ]

/// <summary>
/// The correction of a corner in exact rationals: 8 dt (1 - distance / reach)^3 / 6 inside the window, dt being the reach
/// over 2^32, zero outside it; the window after the corner uses the reach of the increment that led to the sample, the
/// window before it the reach of the one that leaves it.
/// </summary>
/// <param name="steps">The steps of the phase counted from the corner, from 0 to 2^32 - 1.</param>
/// <param name="led">The increment that led to the sample.</param>
/// <param name="leaving">The increment that leaves the sample.</param>
/// <returns>The exact correction.</returns>
let exactCorner steps led leaving =
    let ahead = reachOf led
    let toCome = reachOf leaving
    let behind = (period - steps) % period

    let size distance reach =
        { Numerator = reach * BigInteger.Pow(reach - distance, 3)
          Denominator = BigInteger.Pow(2I, 29) * BigInteger.Pow(reach, 3) * 6I }

    match steps < ahead, behind <> 0I && behind < toCome with
    | true, _ -> size steps ahead
    | false, true -> size behind toCome
    | false, false -> wholeOf 0

/// <summary>
/// The naive triangle in exact rationals: the distance of the phase a quarter on from zero, less a quarter of the period,
/// over a quarter of the period.
/// </summary>
/// <param name="steps">The steps of the phase.</param>
/// <returns>The exact value.</returns>
let private exactNaive steps =
    let signed = (int64 steps + 1073741824L + 2147483648L) % 4294967296L - 2147483648L
    { Numerator = bigint (abs signed) - 1073741824I; Denominator = 1073741824I }

/// <summary>
/// The triangle of a pitch in exact rationals: the naive triangle less the correction at the peak, plus the correction at
/// the trough.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The exact value of each sample.</returns>
let private exactTriangle pitch start clock length =
    [| for steps, led, leaving in flanked pitch start clock length ->
           let peak = exactCorner (bigint (steps - quarter)) (bigint led) (bigint leaving)
           let trough = exactCorner (bigint (steps - threeQuarters)) (bigint led) (bigint leaving)
           plus (minus (exactNaive steps) peak) trough |]

/// <summary>
/// The samples of a block that are further than the triangle bound from the exact triangle.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="block">The block under test.</param>
/// <returns>The indices of the samples that differ.</returns>
let private farFromExact pitch start clock block =
    let exact = exactTriangle pitch start clock (Array.length block)
    [ for index in 0 .. Array.length block - 1 do
          if not (within (Array.item index exact) triangleBound (float (Array.item index block))) then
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
/// The corner's correction is the exact rational to the analysed bound at the edges of both windows and at a spread of
/// phases, for increments from zero to the largest, in both forms; it is zero outside its window, finite and positive.
/// </summary>
/// <remarks>
/// The bound is 10 units of rounding, 10 * 2^-24, analysed before the kernel was run. With u = 2^-24, the two conversions and
/// the quotient give y a relative error of 3u, the cube of y with its two products 11u, the division by six 12u, so the cubic
/// lies within 12u of its value of at most 1/6 (2u absolute); the scale, the reach converted and multiplied by a power of two,
/// has a relative error of u, and the product with the cubic adds u: 14u relative to a size of at most 8 dt / 6, at most 2/3
/// since the reach is below 2^31, so 9.4u.
/// </remarks>
[<Fact>]
let ``the corner correction is the exact rational at and outside its window for every increment`` () =
    let incrementsOfInterest = [ 0u; 1u; 2u; 3u; 8u; 1048576u; 89872191u; 0x10000000u; 0x3FFFFFFFu; 0x7FFFFFFEu; 0x7FFFFFFFu; 0x80000000u; 0x80000001u; 0xFFF00000u; 0xFFFFFFFEu; 0xFFFFFFFFu ]

    let edges increment =
        let reach = StepResidual.reach increment
        [ for steps in [ 0u; 1u; 2u; reach - 1u; reach; reach + 1u; 0x7FFFFFFFu; 0x80000000u ] -> steps
          for steps in [ 0u - 1u; 0u - 2u; 0u - reach + 1u; 0u - reach; 0u - reach - 1u ] -> steps
          for steps in 1u .. 4000037u .. 4294000000u -> steps ]

    let violations =
        [ for led in incrementsOfInterest do
              for leaving in [ led; 8u; 0u ] do
                  for steps in edges led @ edges leaving do
                      let exact = exactCorner (bigint steps) (bigint led) (bigint leaving)
                      let value = CornerResidual.number steps led leaving
                      let lanes = CornerResidual.lanes (Vector128.Create(0u, 7u, steps, 0xFFFFFFFFu)) (Vector128.Create(3u, 0u, led, 5u)) (Vector128.Create(3u, 9u, leaving, 5u))

                      if not (within exact (10.0 * unitOfRounding) (float value))
                         || BitConverter.SingleToUInt32Bits value <> BitConverter.SingleToUInt32Bits(lanes.GetElement 2)
                         || Single.IsNaN value
                         || value < 0.0f then
                          yield steps, led, leaving, value ]

    same [] (violations |> List.truncate 5)

/// <summary>
/// The triangle of every case, in both forms and from every start, is the exact triangle of the increments that flank each
/// sample to the analysed bound.
/// </summary>
/// <remarks>
/// The bound is 22 units of rounding, 22 * 2^-24: the two corners may both be in the window (an increment above a quarter
/// of a period), each within 9.4 units; the naive triangle is rounded once (one unit at most, being the integer distance
/// converted and scaled by a power of two); the addition and the subtraction round a result of magnitude at most 1.25 (one
/// unit each).
/// </remarks>
[<Fact>]
let ``the triangle equals the exact triangle of the increments that flank each sample`` () =
    for name, pitch in cases do
        for start in startsAtCorners do
            for form in [ ByNumbers; ByLanes ] do
                let block, _ = blockOf BandLimitedTriangle form pitch (Phase.ofSteps start) 13L 300
                same (name, start, []) (name, start, farFromExact pitch start 13L block)

/// <summary>
/// Planted wrong answers are each refused by the check against the exact triangle: a correction of the wrong sign, one of
/// twice the scale, the peak and the trough exchanged, a square in place of a cube, the increment of the wrong sample, a
/// window one sample late and one that reaches one step too far. (A window one step too narrow is not a fault the triangle can
/// show: the correction at its edge is of the order of the reach to the power minus two, below the rounding of float32.)
/// </summary>
[<Fact>]
let ``the check refuses a wrong sign, a wrong scale, exchanged corners, a square, the wrong increment and a wrong window`` () =
    let triangle correction steps led leaving =
        (TriangleWave.naive steps - correction (steps - quarter) led leaving) + correction (steps - threeQuarters) led leaving

    let shifted steps led leaving = CornerResidual.number (steps - StepResidual.reach led) led leaving

    let wide steps led leaving =
        match CornerResidual.number steps led leaving, steps = StepResidual.reach led with
        | 0.0f, true -> 0.01f
        | value, _ -> value

    let square steps led _ =
        let reach = StepResidual.reach led
        let y = match steps < reach with true -> float32 (int (reach - steps)) / float32 (int reach) | false -> 0.0f
        (float32 (int reach) * BitConverter.UInt32BitsToSingle 0x31000000u) * (y * y / 6.0f)

    let mutants =
        [ "wrong sign", (fun steps led leaving -> (TriangleWave.naive steps + CornerResidual.number (steps - quarter) led leaving) - CornerResidual.number (steps - threeQuarters) led leaving)
          "twice the scale", triangle (fun steps led leaving -> 2.0f * CornerResidual.number steps led leaving)
          "exchanged corners", (fun steps led leaving -> (TriangleWave.naive steps - CornerResidual.number (steps - threeQuarters) led leaving) + CornerResidual.number (steps - quarter) led leaving)
          "a square", triangle square
          "increment of the wrong sample", (fun steps led leaving -> TriangleWave.number steps leaving led)
          "window one sample late", triangle shifted
          "window too wide", triangle wide
          "no correction", (fun steps _ _ -> TriangleWave.naive steps) ]

    for name, make in mutants do
        let refused =
            [ for _, pitch in cases do
                  for start in startsAtCorners do
                      yield not (farFromExact pitch start 13L (made make pitch start 13L 300)).IsEmpty ]

        if not (List.exists id refused) then
            Assert.Fail $"the planted answer '{name}' passes the check"

/// <summary>
/// Away from the two corners the triangle is the naive triangle bit for bit: the exact value, the distance less a quarter of
/// a period over a quarter of a period, in a double, rounded once to float32.
/// </summary>
[<Fact>]
let ``away from its corners the triangle is the naive triangle bit for bit`` () =
    let increment = 89872191u
    let reach = StepResidual.reach increment
    let block, _ = blockOf BandLimitedTriangle ByLanes (heldSteps increment) (Phase.ofSteps 0x12345679u) 0L 4096

    let away =
        [ for index, (steps, _, _) in flanked (heldSteps increment) 0x12345679u 0L 4096 |> Array.indexed do
              let nearPeak = steps - quarter < reach || 0u - (steps - quarter) < reach
              let nearTrough = steps - threeQuarters < reach || 0u - (steps - threeQuarters) < reach

              if not nearPeak && not nearTrough then
                  yield index, steps ]

    same true (away.Length > 3500)

    for index, steps in away do
        let signed = int64 (int (steps + quarter))
        let expected = float32 (float (abs signed - 1073741824L) / 1073741824.0)
        same (BitConverter.SingleToUInt32Bits expected) (BitConverter.SingleToUInt32Bits(Array.item index block))

/// <summary>
/// The extremes are exact: zero at the start of the period, and the smoothed peak and trough at an exact period are
/// the closed values the corner's size gives (the peak of an exact period N is 1 less 8 dt / 6 = 1 - 4 / (3N)).
/// </summary>
[<Fact>]
let ``the sample on a corner is the peak less the corner's centre value`` () =
    for period in [ 8; 64; 1024 ] do
        let increment = uint32 (4294967296L / int64 period)
        let block, _ = blockOf BandLimitedTriangle ByLanes (heldSteps increment) Phase.zero 0L (period)
        same 0 (BitConverter.SingleToInt32Bits(Array.item 0 block))
        let peak = float (Array.item (period / 4) block)
        let trough = float (Array.item (3 * period / 4) block)
        let expected = 1.0 - 4.0 / (3.0 * float period)
        same true (abs (peak - expected) <= 4.0 * unitOfRounding)
        same true (abs (trough + expected) <= 4.0 * unitOfRounding)

/// <summary>
/// The mean over whole periods at an exact divisor is zero, from any start, within the analysed bound.
/// </summary>
/// <remarks>
/// Half a unit per sample for the naive rounding, and 11.4 units for each of the four samples of the windows in a period
/// (9.4 for the correction, two for the two roundings), over N: u (0.5 + 46 / N).
/// </remarks>
[<Fact>]
let ``the mean of the triangle over whole periods at an exact divisor is zero`` () =
    for period in [ 16; 64; 1024 ] do
        for start in [ 0u; 0x01234567u; 0x9ABCDEF0u ] do
            let increment = uint32 (4294967296L / int64 period)
            let block, _ = blockOf BandLimitedTriangle ByLanes (heldSteps increment) (Phase.ofSteps start) 0L (3 * period)
            let mean = (block |> Array.sumBy float) / float (3 * period)
            same true (abs mean <= (0.5 + 46.0 / float period) * unitOfRounding)

/// <summary>
/// The harmonics of whole periods of a triangle made by a function, from each start, against the closed form of the sampled
/// smoothing of the ideal series, and the stored reference against the ideal series.
/// </summary>
/// <param name="make">The function that makes the samples from the increment, the start and the length.</param>
/// <returns>The period, the start and the harmonic of each violation.</returns>
/// <remarks>
/// The bound for a harmonic is u (1 + 92 / N) plus 1e-12: the transform divides the sum of the sample errors by their count
/// and multiplies by two, half a unit for each naive rounding, and 11.4 units for each of the four window samples in a
/// period. The droop is the prediction: at N = 64 the highest odd harmonic keeps 57 per cent less than the ideal one.
/// </remarks>
let private spectrumViolations make =
    [ for period in [ 64; 1024 ] do
          let stored = StoredVectors.rows 3 $"shapes/triangle/period-{period}"
          let reference = amplitudes (stored |> Array.map (fun row -> row[2]))
          let increment = uint32 (Array.item 1 (Array.item 0 stored))
          same (uint32 (4294967296L / int64 period)) increment

          for start in [ 0u; 0x01234567u; 0xC0DE1234u ] do
              let found = amplitudes (make increment start (2 * period))
              let bound = unitOfRounding * (1.0 + 92.0 / float period) + 1e-12

              for harmonic in 1 .. period / 2 - 1 do
                  let expected = predicted TriangleWave period start harmonic

                  if start = 0u then
                      same true (Complex.Abs(Array.item (2 * harmonic) reference - ideal TriangleWave harmonic) < 1e-12)

                  if Complex.Abs(Array.item (2 * harmonic) found - expected) > bound then
                      yield period, start, harmonic ]

/// <summary>
/// At the stored exact-period pitches and at three offset starts, every harmonic below half the rate is the one the sampled
/// smoothing predicts, in both forms.
/// </summary>
[<Fact>]
let ``the harmonics of the triangle are those of the smoothed series folded by the sampling`` () =
    for form in [ ByNumbers; ByLanes ] do
        let make increment start length = fst (blockOf BandLimitedTriangle form (heldSteps increment) (Phase.ofSteps start) 0L length) |> Array.map float
        same [] (spectrumViolations make |> List.truncate 5)

/// <summary>
/// Planted wrong answers for the spectrum: no correction, a correction of twice the scale, and one of the wrong sign are
/// each refused.
/// </summary>
[<Fact>]
let ``the check of the spectrum refuses no correction, twice the correction and the wrong sign`` () =
    let triangle scale steps led leaving =
        (TriangleWave.naive steps - scale * CornerResidual.number (steps - quarter) led leaving) + scale * CornerResidual.number (steps - threeQuarters) led leaving

    for name, scale in [ "none", 0.0f; "twice", 2.0f; "wrong sign", -1.0f ] do
        let make increment start length = made (triangle scale) (heldSteps increment) start 0L length |> Array.map float

        if (spectrumViolations make).IsEmpty then
            Assert.Fail $"the planted correction '{name}' passes the check of the spectrum"

/// <summary>
/// The vector form gives the bits of the scalar form and the same last phase, on every pinned length, at every case.
/// </summary>
[<Fact>]
let ``the lanes of the triangle give the bits of its numbers`` () =
    for _, pitch in cases do
        for start in startsAtCorners do
            formsAgree BandLimitedTriangle pitch start

/// <summary>
/// Any cut of the same span into two blocks gives the same bits and the same last phase as the whole, whatever the pitch,
/// in both forms.
/// </summary>
[<Property(MaxTest = 400)>]
let ``a block of the triangle cut anywhere gives the same bits and the same final phase`` () =
    let cuts = Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip3 pitches cuts (Gen.zip (Gen.choose (0, Int32.MaxValue)) (Gen.choose (0, 150))))) (fun (pitch, (length, cut), (start, clock)) ->
        cutAgrees BandLimitedTriangle pitch length cut start clock)

/// <summary>
/// The blocks that the pinned lengths make, three in a row in every order, give the bits and the final phase of one block of
/// their sum, at held and gliding pitches, in both forms.
/// </summary>
[<Fact>]
let ``every run of three of the pinned block lengths of the triangle equals the whole`` () = everyRunOfThreeEqualsTheWhole BandLimitedTriangle

/// <summary>
/// The naive triangle at the phases of the four quarters and at the edges of its integer arithmetic: zero at the start,
/// plus one a quarter on (the magnitude of the most negative integer is taken as the largest), zero half way, minus one
/// three quarters on, and one step either side of a quarter.
/// </summary>
[<Fact>]
let ``the naive triangle holds its values at the quarters and their edges`` () =
    same 0.0f (TriangleWave.naive 0u)
    same 1.0f (TriangleWave.naive quarter)
    same 0.0f (TriangleWave.naive 0x80000000u)
    same -1.0f (TriangleWave.naive threeQuarters)
    same (1.0f - BitConverter.UInt32BitsToSingle 0x34800000u) (TriangleWave.naive (quarter + 0x100u))
    same (BitConverter.SingleToUInt32Bits(TriangleWave.naive (quarter - 1u))) (BitConverter.SingleToUInt32Bits(TriangleWave.naive (quarter + 1u)))
    let lanes = TriangleWave.naiveOfLanes (Vector128.Create(0u, quarter, 0x80000000u, threeQuarters))
    same [ 0.0f; 1.0f; 0.0f; -1.0f ] [ lanes.GetElement 0; lanes.GetElement 1; lanes.GetElement 2; lanes.GetElement 3 ]
