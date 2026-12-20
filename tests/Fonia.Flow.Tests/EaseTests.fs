module Fonia.Flow.Tests.EaseTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Flow
open Fonia.Kernels
open Fonia.Flow.Tests.EaseSupport

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private unit24 = 1.0 / 16777216.0

/// <summary>
/// A float32 number from its bit pattern, so that a generator reaches every number, not a number and infinity included.
/// </summary>
/// <param name="pattern">The bits.</param>
/// <returns>The number.</returns>
let private ofPattern pattern = BitConverter.UInt32BitsToSingle pattern

let private anyNumber =
    Gen.map2 (fun high sign -> ofPattern (uint32 high ||| (if sign then 0x80000000u else 0u))) (Gen.choose (0, Int32.MaxValue)) (Gen.elements [ true; false ])

/// <summary>
/// Every ease at every number of a block by the scalar form.
/// </summary>
/// <param name="ease">The ease.</param>
/// <param name="block">The positions.</param>
/// <returns>The values.</returns>
let private byNumbers ease block = Array.map (Ease.number ease) block

/// <summary>
/// Every ease at every number of a block by the vector form, applied by the block function of the kernels.
/// </summary>
/// <param name="ease">The ease.</param>
/// <param name="block">The positions.</param>
/// <returns>The values.</returns>
let private byLanes ease block =
    let target = Array.zeroCreate (Array.length block)
    BlockApplication.mapLanes (Ease.body ease) (ReadOnlySpan<float32> block) (Span<float32> target)
    target

let private stressed =
    Array.append
        inputs
        [| -0.0f; -1.0f; -1.0e-30f; 1.0000001f; 2.0f; 1.0e30f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN |]

/// <summary>
/// Each smooth ease is within its analysed bound of the closed form, in 50-digit arithmetic, at every stored input.
/// </summary>
/// <remarks>
/// The bound of each ease is in EaseSupport, with its analysis: a count of roundings, none of it measured on the code.
/// </remarks>
[<Fact>]
let ``each smooth ease is within its analysed bound of the closed form at every stored input`` () =
    same (stored "eases/input-count" |> Array.head |> int) inputs.Length

    for name, ease, bound in smoothEases do
        let expected = stored $"eases/{name}"
        same inputs.Length expected.Length

        for index in 0 .. inputs.Length - 1 do
            let actual = float (Ease.number ease inputs[index])
            let error = abs (actual - expected[index])

            if not (error <= bound * unit24) then
                Assert.Fail $"{name} at {inputs[index]}: {actual} against {expected[index]}, error {error / unit24} units, bound {bound}"

/// <summary>
/// Each step ease equals the stored table bit for bit: its value is one rounded product, a whole number and one quotient.
/// </summary>
[<Fact>]
let ``each step ease equals the stored table bit for bit at every stored input`` () =
    for count in stepCounts do
        let expected = stored $"eases/steps-{count}" |> Array.map float32
        same (patternsOf expected) (patternsOf (byNumbers (stepsOf count) inputs))

/// <summary>
/// The two ends are exact for every ease: positive zero at zero and one at one, by the scalar and the vector form.
/// </summary>
[<Fact>]
let ``both ends of every ease are exact`` () =
    for name, ease in allEases do
        same (0u, name) (BitConverter.SingleToUInt32Bits(Ease.number ease 0.0f), name)
        same (BitConverter.SingleToUInt32Bits 1.0f, name) (BitConverter.SingleToUInt32Bits(Ease.number ease 1.0f), name)
        let ends = byLanes ease [| 0.0f; 1.0f; 0.0f; 1.0f; 1.0f; 0.0f |]
        same ([| 0u; 1065353216u; 0u; 1065353216u; 1065353216u; 0u |], name) (patternsOf ends, name)

/// <summary>
/// A position below zero, minus zero or not a number gives the start; above one, infinity included, the end.
/// </summary>
[<Fact>]
let ``positions outside the interval give the ends and not a number gives the start`` () =
    let below = [| -0.0f; -1.0e-30f; -1.0f; -1.0e30f; Single.NegativeInfinity; Single.NaN |]
    let above = [| 1.0000001f; 2.0f; 1.0e30f; Single.PositiveInfinity |]

    for name, ease in allEases do
        same (Array.create below.Length 0u, name) (patternsOf (byNumbers ease below), name)
        same (Array.create below.Length 0u, name) (patternsOf (byLanes ease below), name)
        same (Array.create above.Length 1065353216u, name) (patternsOf (byNumbers ease above), name)
        same (Array.create above.Length 1065353216u, name) (patternsOf (byLanes ease above), name)

/// <summary>
/// The vector form equals the scalar form bit for bit on every block length that exercises every path, over the
/// stressed numbers.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form bit for bit on every block length`` () =
    for name, ease in allEases do
        for length in lengths do
            let block = Array.init length (fun index -> stressed[(index * 7 + length) % stressed.Length])
            same (patternsOf (byNumbers ease block), name, length) (patternsOf (byLanes ease block), name, length)

        same (patternsOf (byNumbers ease stressed), name) (patternsOf (byLanes ease stressed), name)

/// <summary>
/// The scalar and the vector form agree bit for bit on any float32 number, whatever its bits.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on any number`` () =
    Prop.forAll (Arb.fromGen (anyNumber)) (fun x ->
        allEases
        |> List.forall (fun (_, ease) -> patternsOf (byNumbers ease [| x; x; x; x; x |]) = patternsOf (byLanes ease [| x; x; x; x; x |])))

/// <summary>
/// Every ease stays within zero and one for any number of any bits: a flow between two values never overshoots them.
/// </summary>
[<Property>]
let ``every ease stays within the unit interval for any number`` () =
    Prop.forAll (Arb.fromGen (anyNumber)) (fun x ->
        allEases |> List.forall (fun (_, ease) -> let value = Ease.number ease x in value >= 0.0f && value <= 1.0f))

/// <summary>
/// The linear ease is the identity on the interval, and the steps of one are zero until the end.
/// </summary>
[<Fact>]
let ``linear is the identity and one step stays at zero until the end`` () =
    same (patternsOf inputs) (patternsOf (byNumbers Ease.linear inputs))
    let one = byNumbers (stepsOf 1) inputs
    same true (Array.forall2 (fun x value -> if x < 1.0f then value = 0.0f else value = 1.0f) inputs one)

/// <summary>
/// No ease runs backwards: where the ease is built of monotone operations the computed values do not decrease along
/// the stored inputs, and where it is not (the smooth step and the kernels of the exponential and the sine) they do not
/// decrease by more than the ease's bound.
/// </summary>
[<Fact>]
let ``no ease runs backwards along the stored inputs`` () =
    let exact = [ "linear"; "quadratic-in"; "quadratic-out"; "quadratic-both"; "cubic-in"; "cubic-out"; "cubic-both"; "quintic-in"; "quintic-out"; "quintic-both" ]

    for name, ease in allEases do
        let bound = smoothEases |> List.tryPick (fun (other, _, bound) -> if other = name then Some bound else None)
        let values = byNumbers ease inputs |> Array.map float
        let slack = if List.contains name exact || bound.IsNone then 0.0 else bound.Value * unit24

        for index in 1 .. values.Length - 1 do
            if values[index] < values[index - 1] - slack then
                Assert.Fail $"{name} runs backwards at {inputs[index]}: {values[index - 1]} then {values[index]}"

/// <summary>
/// An out form is the in form turned round, to the bit: out of x is one less in of one less x, for the powers and the
/// exponential; for the sinusoidal the in form is one less the out form of one less x.
/// </summary>
[<Fact>]
let ``an out form is the in form turned round to the bit`` () =
    let turned inEase x = 1.0f - Ease.number inEase (1.0f - x)

    for out, inward in [ Ease.quadraticOut, Ease.quadraticIn; Ease.cubicOut, Ease.cubicIn; Ease.quinticOut, Ease.quinticIn; Ease.exponentialOut, Ease.exponentialIn ] do
        same (patternsOf (Array.map (turned inward) inputs)) (patternsOf (byNumbers out inputs))

    same (patternsOf (Array.map (turned Ease.sinusoidalOut) inputs)) (patternsOf (byNumbers Ease.sinusoidalIn inputs))

/// <summary>
/// The in-out form of a power or the exponential is half the in form of twice the position on the first half, and one
/// less half the in form of twice the complement on the second, to the bit, so the halves join at a half exactly.
/// </summary>
/// <remarks>
/// On the first half the kernel computes P(x) times 2 to the degree less one, and this test computes P(2x) times a half.
/// Doubling is exact, so the two agree to the bit while no product on the way rounds into the subnormal range; the least
/// product of P is the last one, x to the degree, and for the highest degree, five, it is normal (at least 2 to the -126)
/// when x is at least 2 to the -25.2. The bound is 2 to the -25, where x to the fifth is 2 to the -125, a factor two to
/// spare, and the lower degrees, whose products are larger, are normal too. The exponential has no such product. Below the
/// bound the relation is not claimed; the fixed cases of the next test pin the values there.
/// </remarks>
[<Fact>]
let ``an in-out form is two halves of the in form and they join at a half`` () =
    let scales = [ Ease.quadraticInOut, Ease.quadraticIn; Ease.cubicInOut, Ease.cubicIn; Ease.quinticInOut, Ease.quinticIn; Ease.exponentialInOut, Ease.exponentialIn ]
    let bound = BitConverter.Int32BitsToSingle 0x33000000

    for both, inward in scales do
        for x in inputs |> Array.filter (fun x -> x >= bound || x >= 0.5f) do
            let expected =
                if x < 0.5f then Ease.number inward (x * 2.0f) * 0.5f
                else 1.0f - Ease.number inward ((1.0f - x) * 2.0f) * 0.5f

            same (BitConverter.SingleToUInt32Bits expected) (BitConverter.SingleToUInt32Bits(Ease.number both x))

        same 0.5f (Ease.number both 0.5f)

/// <summary>
/// Below the bound of the relation, the first half of the in-out powers is pinned by fixed cases: zero, the smallest
/// positive float32, the input that once failed (2.6e-23), powers of two from 2 to the -26 down, and the largest inputs
/// whose result is subnormal with their neighbours.
/// </summary>
/// <remarks>
/// The expected values are from the oracle's tables, each product of the form P(x) times 2 to the degree less one made
/// exactly in 50-digit arithmetic and rounded once to float32 at each step, subnormals included.
/// </remarks>
[<Fact>]
let ``the first half of the in-out powers is pinned below the bound by fixed cases`` () =
    let small = stored "eases/subnormal-inputs" |> Array.map float32
    same true (small.Length > 50 && small[0] = 0.0f && small[1] = BitConverter.Int32BitsToSingle 1)

    for name, ease in [ "quadratic", Ease.quadraticInOut; "cubic", Ease.cubicInOut; "quintic", Ease.quinticInOut ] do
        let expected = stored $"eases/subnormal-{name}-both" |> Array.map float32
        same (patternsOf expected) (patternsOf (byNumbers ease small))
        same (patternsOf expected) (patternsOf (byLanes ease small))

/// <summary>
/// Hand-built values: the smooth step at a quarter, a half and three quarters; the powers at a half and at a quarter.
/// </summary>
[<Fact>]
let ``values built by hand at a quarter, a half and three quarters`` () =
    same 0.15625f (Ease.number Ease.smooth 0.25f)
    same 0.5f (Ease.number Ease.smooth 0.5f)
    same 0.84375f (Ease.number Ease.smooth 0.75f)
    same 0.0625f (Ease.number Ease.quadraticIn 0.25f)
    same 0.4375f (Ease.number Ease.quadraticOut 0.25f)
    same 0.125f (Ease.number Ease.quadraticInOut 0.25f)
    same 0.015625f (Ease.number Ease.cubicIn 0.25f)
    same 0.578125f (Ease.number Ease.cubicOut 0.25f)
    same 0.0625f (Ease.number Ease.cubicInOut 0.25f)
    same 0.0009765625f (Ease.number Ease.quinticIn 0.25f)
    same 0.7626953125f (Ease.number Ease.quinticOut 0.25f)
    same 0.015625f (Ease.number Ease.quinticInOut 0.25f)

/// <summary>
/// The steps of a count are the whole multiples of one over the count, held until the next whole position: three steps
/// give a third from a third to just before two thirds.
/// </summary>
[<Fact>]
let ``three steps hold zero, a third, two thirds and then one`` () =
    let three = stepsOf 3
    same 0.0f (Ease.number three 0.0f)
    same 0.0f (Ease.number three 0.25f)
    same (1.0f / 3.0f) (Ease.number three 0.5f)
    same (2.0f / 3.0f) (Ease.number three 0.75f)
    same 1.0f (Ease.number three 1.0f)

/// <summary>
/// A count of steps of zero, a negative one and one above the limit are refused, with the number found; one and the
/// limit are accepted.
/// </summary>
[<Fact>]
let ``a count of steps is checked once at its maker`` () =
    same (Error(StepCountBelowOne 0)) (StepCount.create 0 |> Result.map (fun (StepCount.StepCount count) -> count))
    same (Error(StepCountBelowOne -5)) (StepCount.create -5 |> Result.map (fun (StepCount.StepCount count) -> count))
    same (Error(StepCountBeyondLimit 65537)) (StepCount.create 65537 |> Result.map (fun (StepCount.StepCount count) -> count))
    same (Ok 1) (StepCount.create 1 |> Result.map (fun (StepCount.StepCount count) -> count))
    same (Ok 65536) (StepCount.create StepCount.limit |> Result.map (fun (StepCount.StepCount count) -> count))
    same true (Ease.steps 0 = Error(StepCountBelowOne 0))

/// <summary>
/// The hash of each ease with an exact order of float32 operations equals the one a numpy evaluation stored: the
/// operations are written out in tools/hashes/flow_hashes.py, which shares no code with the kernel.
/// </summary>
[<Fact>]
let ``the hash of each ease of exact operations equals the stored hash`` () =
    let named =
        [ "linear", Ease.linear
          "smooth", Ease.smooth
          "quadratic-in", Ease.quadraticIn
          "quadratic-out", Ease.quadraticOut
          "quadratic-both", Ease.quadraticInOut
          "cubic-in", Ease.cubicIn
          "cubic-out", Ease.cubicOut
          "cubic-both", Ease.cubicInOut
          "quintic-in", Ease.quinticIn
          "quintic-out", Ease.quinticOut
          "quintic-both", Ease.quinticInOut ]
        @ (stepCounts |> List.map (fun count -> $"steps-{count}", stepsOf count))

    for name, ease in named do
        let positions = storedInput $"flow-ease-{name}" |> Array.map ofPattern
        same true (positions.Length > 100)
        same (storedHash $"flow-ease-{name}") (hashOf (byNumbers ease positions))
