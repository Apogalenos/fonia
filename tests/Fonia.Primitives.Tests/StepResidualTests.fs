module Fonia.Primitives.Tests.StepResidualTests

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

let residualBound = Math.Pow(2.0, -21.0)

/// <summary>
/// The reach of an increment by hand, on unbounded integers: the smaller of the increment and its complement to a period,
/// at most 2^31 - 1.
/// </summary>
/// <param name="increment">The increment, from 0 to 2^32 - 1.</param>
/// <returns>The reach.</returns>
let reachOf increment =
    BigInteger.Min(BigInteger.Min(increment, (period - increment) % period), (bigint 0x7FFFFFFF))

/// <summary>
/// The residual of the step at the wrap in exact rationals, by the research note's forms: 2x - x^2 - 1 with x the steps
/// over the reach in the sample after a step, x^2 + 2x + 1 with x minus the steps to the wrap over the reach in the sample
/// before it, and zero elsewhere.
/// </summary>
/// <param name="steps">The steps of the phase, from 0 to 2^32 - 1.</param>
/// <param name="led">The increment that led to the sample.</param>
/// <param name="leaving">The increment that leaves the sample.</param>
/// <returns>The exact residual.</returns>
let exactResidual steps led leaving =
    let ahead = reachOf led
    let toCome = reachOf leaving
    let behind = (period - steps) % period
    let one = wholeOf 1
    let two = wholeOf 2

    match steps < ahead, behind <> 0I && behind < toCome with
    | true, _ ->
        let x = over (wholeOf steps) (wholeOf ahead)
        minus (minus (times two x) (times x x)) one
    | false, true ->
        let x = over (wholeOf (-behind)) (wholeOf toCome)
        plus (plus (times x x) (times two x)) one
    | false, false -> wholeOf 0

/// <summary>
/// The residual of one sample by the scalar form, as a double.
/// </summary>
/// <param name="steps">The steps.</param>
/// <param name="led">The increment that led to the sample.</param>
/// <param name="leaving">The increment that leaves it.</param>
/// <returns>The residual.</returns>
let private byNumber steps led leaving = float (StepResidual.number steps led leaving)

/// <summary>
/// The residual of one sample by the vector form, read from lane 2 of a vector whose other lanes hold other samples.
/// </summary>
/// <param name="steps">The steps.</param>
/// <param name="led">The increment that led to the sample.</param>
/// <param name="leaving">The increment that leaves it.</param>
/// <returns>The residual.</returns>
let private byLanes steps led leaving =
    let lanes = StepResidual.lanes (Vector128.Create(1u, 0u, steps, 0xFFFFFFFFu)) (Vector128.Create(5u, 0u, led, 7u)) (Vector128.Create(5u, 3u, leaving, 7u))
    float (lanes.GetElement 2)

let private byHand =
    [ 0u, 1048576u, 1048576u, (-1I, 1I)
      524288u, 1048576u, 1048576u, (-1I, 4I)
      262144u, 1048576u, 1048576u, (-9I, 16I)
      786432u, 1048576u, 1048576u, (-1I, 16I)
      1048575u, 1048576u, 1048576u, (-1I, 1099511627776I)
      1048576u, 1048576u, 1048576u, (0I, 1I)
      0xFFF80000u, 1048576u, 1048576u, (1I, 4I)
      0xFFFFFFFFu, 1048576u, 1048576u, (1099509530625I, 1099511627776I)
      0xFFF00000u, 1048576u, 1048576u, (0I, 1I)
      0xFFF00001u, 1048576u, 1048576u, (1I, 1099511627776I)
      4u, 8u, 8u, (-1I, 4I)
      3u, 4u, 4u, (-1I, 16I)
      100u, 0u, 0u, (0I, 1I)
      0u, 0u, 0u, (0I, 1I)
      0u, 0u, 8u, (0I, 1I)
      0xFFFFFFFFu, 8u, 0u, (0I, 1I) ]

/// <summary>
/// Every hand-built case is the exact rational to the float32 bound, and the cases whose arithmetic is dyadic are exact.
/// </summary>
[<Fact>]
let ``the residual equals the rationals built by hand`` () =
    for steps, led, leaving, (numerator, denominator) in byHand do
        let exact = { Numerator = numerator; Denominator = denominator }
        let built = exactResidual (bigint steps) (bigint led) (bigint leaving)
        same (exact.Numerator * built.Denominator) (built.Numerator * exact.Denominator)
        let value = byNumber steps led leaving
        same true (within exact residualBound value)
        same (byNumber steps led leaving) (byLanes steps led leaving)

    for steps, led, leaving in [ 0u, 1048576u, 1048576u; 524288u, 1048576u, 1048576u; 262144u, 1048576u, 1048576u; 0xFFF80000u, 1048576u, 1048576u; 4u, 8u, 8u ] do
        let exact = exactResidual (bigint steps) (bigint led) (bigint leaving)
        same true (within exact 0.0 (byNumber steps led leaving))

/// <summary>
/// The samples at, inside and outside the two windows, for several increments, forward and backward, at the edges and
/// at a spread of other phases.
/// </summary>
/// <param name="increment">The increment whose windows are sampled.</param>
/// <returns>The steps of the phases.</returns>
let private phasesAround increment =
    let reach = StepResidual.reach increment

    [ for steps in [ 0u; 1u; 2u; reach - 1u; reach; reach + 1u; 2u * reach; 0x7FFFFFFFu; 0x80000000u; 0x80000001u ] -> steps
      for steps in [ 0u - 1u; 0u - 2u; 0u - reach + 1u; 0u - reach; 0u - reach - 1u; 0u - 2u * reach ] -> steps
      for steps in 1u .. 2000003u .. 4294000000u -> steps ]

let private increments =
    [ 0u; 1u; 2u; 3u; 8u; 1048576u; 89872191u; 0x10000000u; 0x3FFFFFFFu; 0x7FFFFFFEu; 0x7FFFFFFFu; 0x80000000u; 0x80000001u; 0x80000002u; 0xFFF00000u; 0xFFFFFFFEu; 0xFFFFFFFFu ]

/// <summary>
/// The violations of the stated properties of a residual function over the increments and phases above: equal to the
/// exact rational within the bound, a finite number of magnitude at most 1.
/// </summary>
/// <param name="residual">The function of the steps, the increment that led and the increment that leaves.</param>
/// <returns>The cases that fail.</returns>
let private violations residual =
    [ for led in increments do
          for leaving in [ led; 8u; 0u; 0x80000000u ] do
              for steps in phasesAround led @ phasesAround leaving do
                  let value = residual steps led leaving
                  let exact = exactResidual (bigint steps) (bigint led) (bigint leaving)

                  if not (within exact residualBound value) || Double.IsNaN value || abs value > 1.0 then
                      yield steps, led, leaving, value ]

/// <summary>
/// At the edges of both windows and at a spread of phases, for increments from zero to the largest, the residual is the
/// exact rational within the float32 bound of 2^-21, finite and at most one in magnitude, in both forms.
/// </summary>
/// <remarks>
/// The bound of 2^-21 was analysed before the kernel was run. With u = 2^-24, the conversions of the steps and of the reach to float32 each
/// carry a relative error of at most u and the quotient one more, so x = steps/reach has a relative error of at most
/// 3u (first order) and x lies in [0, 1]; the polynomial has a slope of at most 2, so this moves the residual by at
/// most 6u; the product x*x adds at most u; the two subtractions give results of magnitude at most 1 and add at most u/2
/// each. The total is 8u, which is 2^-21; for steps and reach below 2^24 the conversions are exact and the total is
/// smaller still.
/// </remarks>
[<Fact>]
let ``the residual is the exact rational at and outside its two samples, for every increment`` () =
    same [] (violations byNumber |> List.truncate 5)
    same [] (violations byLanes |> List.truncate 5)

/// <summary>
/// A planted wrong sign is refused.
/// </summary>
[<Fact>]
let ``the check refuses a residual of the wrong sign`` () =
    same false ((violations (fun steps led leaving -> -(byNumber steps led leaving))).IsEmpty)

/// <summary>
/// A planted window that is one sample too narrow is refused.
/// </summary>
[<Fact>]
let ``the check refuses a window one sample too narrow`` () =
    let narrow steps led leaving =
        match steps = (StepResidual.reach led - 1u) with
        | true -> 0.0
        | false -> byNumber steps led leaving

    same false ((violations narrow).IsEmpty)

/// <summary>
/// A planted window that is one sample too wide is refused.
/// </summary>
[<Fact>]
let ``the check refuses a window one sample too wide`` () =
    let wide steps led leaving =
        match byNumber steps led leaving, steps = StepResidual.reach led with
        | 0.0, true -> -0.25
        | value, _ -> value

    same false ((violations wide).IsEmpty)

/// <summary>
/// A planted increment of the wrong sample under a glide, the window after the step read with the increment that leaves
/// the sample, is refused.
/// </summary>
[<Fact>]
let ``the check refuses the increment of the wrong sample`` () =
    same false ((violations (fun steps led leaving -> byNumber steps leaving led)).IsEmpty)

/// <summary>
/// A planted swap of the two polynomials is refused.
/// </summary>
[<Fact>]
let ``the check refuses the two polynomials swapped`` () =
    let swapped steps led leaving = -(byNumber (0u - steps) leaving led)
    same false ((violations swapped).IsEmpty)

/// <summary>
/// The residual of an increment and of its complement to a period is the same at every phase: the smoothing does not
/// depend on the direction of travel, so a backward phase has no overlapping windows and no division by zero.
/// </summary>
[<Fact>]
let ``a backward increment gives the residual of its complement`` () =
    for increment in increments do
        for steps in phasesAround increment do
            same (StepResidual.number steps increment increment |> BitConverter.SingleToUInt32Bits) (StepResidual.number steps (0u - increment) (0u - increment) |> BitConverter.SingleToUInt32Bits)

/// <summary>
/// An increment of zero has no window: the residual is zero at every phase, and nothing is divided by zero.
/// </summary>
[<Fact>]
let ``an increment of zero gives a residual of zero at every phase`` () =
    for steps in phasesAround 8u do
        same 0 (BitConverter.SingleToInt32Bits(StepResidual.number steps 0u 0u))
        let lanes = StepResidual.lanes (Vector128.Create steps) (Vector128.Create 0u) (Vector128.Create 0u)
        same 0 (BitConverter.SingleToInt32Bits(lanes.GetElement 3))

/// <summary>
/// The two windows never overlap: no phase is in both, whatever the increment, so the ordered choice between them is not
/// a choice that matters.
/// </summary>
[<Fact>]
let ``the two windows never overlap`` () =
    for increment in increments do
        let reach = uint32 (reachOf (bigint (uint64 (increment + 0u))))

        for steps in phasesAround increment do
            let isAfter = steps < reach
            let behind = 0u - steps
            let isBefore = behind <> 0u && behind < reach
            same false (isAfter && isBefore)

/// <summary>
/// The vector form gives the scalar form's bits at any phase and any pair of increments.
/// </summary>
[<Property(MaxTest = 20000)>]
let ``the lanes give the bits of the numbers`` () =
    let words = Gen.oneof [ Gen.map uint32 (Gen.choose (0, Int32.MaxValue)); Gen.map (fun word -> 0u - uint32 word) (Gen.choose (0, 5000)); Gen.map uint32 (Gen.choose (0, 5000)); Gen.elements increments ]

    Prop.forAll (Arb.fromGen (Gen.zip3 words words words)) (fun (steps, led, leaving) ->
        BitConverter.SingleToUInt32Bits(StepResidual.number steps led leaving) = BitConverter.SingleToUInt32Bits(float32 (byLanes steps led leaving)))

/// <summary>
/// The residual of four phases by the form that was in place before the skip: both polynomials taken in every lane and
/// the ordered selection after, kept here as an oracle for the form that skips.
/// </summary>
/// <param name="steps">The steps of four phases.</param>
/// <param name="led">The increments that led to the four samples.</param>
/// <param name="leaving">The increments that leave the four samples.</param>
/// <returns>The four residuals.</returns>
let private formInPlace steps led leaving =
    let ahead = StepResidual.reachOfLanes led
    let toCome = StepResidual.reachOfLanes leaving
    let behind = Vector128<uint32>.Zero - steps
    let afterStep = Vector128.ConvertToSingle(steps.AsInt32()) / Vector128.ConvertToSingle(ahead.AsInt32())
    let two = Vector128.Create 2.0f
    let one = Vector128.Create 1.0f
    let after = ((two * afterStep) - (afterStep * afterStep)) - one
    let beforeStep = -(Vector128.ConvertToSingle(behind.AsInt32()) / Vector128.ConvertToSingle(toCome.AsInt32()))
    let before = ((beforeStep * beforeStep) + (two * beforeStep)) + one
    let isAfter = Vector128.LessThan(steps, ahead)
    let isBefore = Vector128.GreaterThan(behind, Vector128<uint32>.Zero) &&& Vector128.LessThan(behind, toCome)

    Vector128.ConditionalSelect(isAfter.AsSingle(), after, Vector128.ConditionalSelect(isBefore.AsSingle(), before, Vector128<float32>.Zero))

/// <summary>
/// The bit patterns of the four lanes of a vector.
/// </summary>
/// <param name="lanes">The vector.</param>
/// <returns>The four patterns.</returns>
let private patternsOfLanes lanes =
    [ for index in 0..3 -> BitConverter.SingleToUInt32Bits(Vector128.GetElement(lanes, index)) ]

let private quadruplesByWindows =
    let increment = 1048576u
    let inside = [ 0u; 1u; increment - 1u; 0u - 1u; 0u - increment + 1u ]
    let outside = [ increment; increment + 1u; 0x40000000u; 0x80000000u; 0u - increment ]

    [ for inCount in 0..4 do
          for rotation in 0..3 do
              let pick index =
                  match (index + rotation) % 4 < inCount with
                  | true -> inside[(index * 2 + inCount) % inside.Length]
                  | false -> outside[(index * 3 + inCount) % outside.Length]

              yield inCount, Vector128.Create(pick 0, pick 1, pick 2, pick 3) ]

/// <summary>
/// The residual of four phases equals, bit for bit, the form in place before the skip and the scalar form at each lane, on
/// quadruples with no lane in a window, one, two, three and all four, at several increments, and on the extreme words.
/// </summary>
[<Fact>]
let ``the lanes equal the form in place and the numbers bit for bit whatever number of lanes is in a window`` () =
    let increments = Vector128.Create(1048576u, 1048576u, 1048576u, 1048576u)

    for _, steps in quadruplesByWindows do
        for led in [ increments; Vector128.Create(1048576u, 8u, 0u, 0x80000000u); Vector128.Create 0u; Vector128.Create 0x7FFFFFFFu; Vector128.Create 0xFFFFFFFFu ] do
            for leaving in [ increments; Vector128.Create(0u, 1u, 0xFFFFFFFFu, 0x7FFFFFFFu) ] do
                let skipping = StepResidual.lanes steps led leaving
                let skipped = patternsOfLanes skipping
                same (patternsOfLanes (formInPlace steps led leaving)) skipped

                for lane in 0..3 do
                    same (BitConverter.SingleToUInt32Bits(StepResidual.number (steps.GetElement lane) (led.GetElement lane) (leaving.GetElement lane))) skipped[lane]


/// <summary>
/// A quadruple wholly outside the windows is the four zeros, and a quadruple with only a window before a step still gives
/// the polynomial of that window: the skip is taken for the empty case only.
/// </summary>
[<Fact>]
let ``a quadruple outside both windows is zero and one in the window before a step is not`` () =
    let led = Vector128.Create 1048576u

    same [ 0u; 0u; 0u; 0u ] (patternsOfLanes (StepResidual.lanes (Vector128.Create(0x40000000u, 0x50000000u, 0x80000000u, 0xC0000000u)) led led))

    let beforeOnly = StepResidual.lanes (Vector128.Create(0u - 524288u, 0x40000000u, 0x40000000u, 0x40000000u)) led led
    same 0.25f (beforeOnly.GetElement 0)
    same 0.0f (beforeOnly.GetElement 1)

    let afterOnly = StepResidual.lanes (Vector128.Create(524288u, 0x40000000u, 0x40000000u, 0x40000000u)) led led
    same -0.25f (afterOnly.GetElement 0)

/// <summary>
/// A duty at a threshold that must be valid.
/// </summary>
/// <param name="threshold">The threshold in steps.</param>
/// <returns>The duty.</returns>
let private dutyAt threshold =
    match Duty.ofThreshold threshold with
    | Ok duty -> duty
    | Error error -> failwith $"a duty of the test is refused: %A{error}"

let private windowPitches =
    [ "windows in none", heldSteps 0x00010000u, [ 0x40000000u; 0x80000000u; 0x12345678u ]
      "windows in some", heldSteps 0x00400000u, [ 0xFFFFF000u; 0xFFFFFF00u; 0u ]
      "windows in all", heldSteps 0x7FFFFFFFu, [ 0u; 0x80000000u; 0xFFFFFFFFu ]
      "reach saturated", heldSteps 0x80000000u, [ 0u; 1u; 0x80000000u ]
      "a backward increment", heldSteps 0xFFFFFF00u, [ 0u; 0xFFFFFF00u; 0x80000000u ]
      "zero", heldSteps 0u, [ 0u; 0x7FFFFFFFu ] ]

/// <summary>
/// The saw and the pulse filled by lanes give, bit for bit, the scalar form and the same last phase, on every pinned block
/// length and on the lengths one either side of each vector width, for pitches whose windows fall in none, some and all lanes.
/// </summary>
[<Fact>]
let ``the saw and the pulse by lanes equal the numbers on windows in none, some and all lanes`` () =
    for _, pitch, starts in windowPitches do
        for start in starts do
            for shape in [ BandLimitedSaw; BandLimitedPulse(dutyAt 429496730u); BandLimitedPulse(dutyAt 2147483648u) ] do
                formsAgree shape pitch start

/// <summary>
/// The saw by lanes is, bit for bit, the naive saw less the scalar residual taken at each sample from its own increments.
/// </summary>
[<Fact>]
let ``the saw by lanes equals the scalar saw built sample by sample from the flanking increments`` () =
    for _, pitch, starts in windowPitches do
        for start in starts do
            for length in lengths @ [ 64; 100; 257 ] do
                let block, _ = blockOf BandLimitedSaw ByLanes pitch (Phase.ofSteps start) 3L length

                let expected =
                    flanked pitch start 3L length
                    |> Array.map (fun (steps, led, leaving) -> SawWave.number steps led leaving)

                same (patternsOf expected) (patternsOf block)

/// <summary>
/// The triangle, whose lanes take their own corner function and not this one, still gives the bits of its numbers at the
/// same windows: nothing the skip does reaches it.
/// </summary>
[<Fact>]
let ``the triangle by lanes equals its numbers on windows in none, some and all lanes`` () =
    for _, pitch, starts in windowPitches do
        for start in starts do
            formsAgree BandLimitedTriangle pitch start
