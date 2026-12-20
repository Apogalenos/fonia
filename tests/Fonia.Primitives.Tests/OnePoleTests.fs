module Fonia.Primitives.Tests.OnePoleTests

open System
open FsCheck.Xunit
open Xunit
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A coefficient that must be valid.
/// </summary>
/// <param name="pole">The pole.</param>
/// <returns>The coefficient.</returns>
let private coefficientOf pole =
    match OnePole.create pole with
    | Ok coefficient -> coefficient
    | Error fault -> failwith $"a coefficient of the test is refused: %A{fault}"

/// <summary>
/// The bit patterns of a block, so that comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private bitsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// Filters a block from a state in one application.
/// </summary>
/// <param name="pole">The pole.</param>
/// <param name="state">The state before the block.</param>
/// <param name="source">The input.</param>
/// <returns>The output and the state after.</returns>
let private filtered pole state source =
    let target = Array.create (Array.length source) -99.0f
    let after = OnePole.apply (coefficientOf pole) state (ReadOnlySpan<float32>(source)) (Span<float32>(target))
    target, after

/// <summary>
/// The textbook one-pole: a fold over the input with the written operations in the written order, the cut-off at each write.
/// </summary>
/// <param name="pole">The pole.</param>
/// <param name="state">The state before.</param>
/// <param name="source">The input.</param>
/// <returns>The output.</returns>
let private textbook pole state source =
    let gain = 1.0f - pole
    let limit = BitConverter.UInt32BitsToSingle 0x0D800000u

    source
    |> Array.scan
        (fun previous sample ->
            let fromInput = gain * sample
            let fromState = pole * previous
            let sum = fromInput + fromState

            match abs sum < limit with
            | true -> 0.0f
            | false -> sum)
        state
    |> Array.skip 1

/// <summary>
/// A pole of zero up to the largest float32 below one is made, and one, below zero, infinite or not a number is refused with it.
/// </summary>
[<Fact>]
let ``A pole from zero to the largest number below one is made and any other is refused`` () =
    let largest = BitConverter.UInt32BitsToSingle 0x3F7FFFFFu

    for pole in [ 0.0f; 0.25f; 0.5f; 0.999f; largest ] do
        same true (Result.isOk (OnePole.create pole))

    for pole in [ 1.0f; 1.5f; -0.25f; Single.PositiveInfinity; Single.NegativeInfinity ] do
        same (Error(PoleOutsideRange pole)) (OnePole.create pole |> Result.map ignore)

    match OnePole.create Single.NaN with
    | Error(PoleOutsideRange pole) -> same true (Single.IsNaN pole)
    | other -> Assert.Fail $"not a number was not refused: %A{other}"

/// <summary>
/// The impulse response is the gain times the pole to the n, within n units in the last place of relative error.
/// </summary>
/// <remarks>
/// The bound is analysed before the run. The response is g, then each sample is the product of the pole and the one before, the
/// input being zero (the sum adds an exact zero): n products of float32, each with relative error at most u = 2^-24, and g is
/// the float32 the engine holds (the closed form uses that same g, so the rounding of 1 - d is not part of the bound). The
/// relative error after n steps is at most (1 + u)^n - 1, which is below n u (1 + 2 n u) and so below 1.001 n u for n up to 700.
/// The check is from n = 1 to 600 while the closed form is at least 2^-99, twice the cut-off 2^-100 (below it the state is
/// written as zero, which the first-zero test pins; the poles 0.5 and 0.75 reach it at n 98 and about 240), and the sample 0 is
/// exactly g.
/// </remarks>
[<Fact>]
let ``The impulse response is the gain times the pole to the power n within the rounding of n products`` () =
    let unit = 2.0 ** -24.0

    for pole in [ 0.9f; 0.5f; 0.75f; 0.99f ] do
        let output, _ = filtered pole 0.0f (Array.init 601 (fun index -> match index with 0 -> 1.0f | _ -> 0.0f))
        let gain = float (1.0f - pole)
        same (1.0f - pole) output[0]

        for n in 1..600 do
            let exact = gain * (float pole ** float n)
            let error = abs (float output[n] - exact)

            if exact >= 2.0 ** -99.0 && error > 1.001 * float n * unit * exact then
                Assert.Fail $"pole {pole} n {n}: error {error} exceeds {1.001 * float n * unit * exact}"

/// <summary>
/// The step response is one minus the pole to the n plus one, within two units in the last place divided by one minus the pole.
/// </summary>
/// <remarks>
/// The bound is analysed before the run, for poles of at least one half, where 1 - d is exact (Sterbenz) so the closed form
/// has no error of its own. The response y satisfies y[n] = fl(g + fl(d y[n-1])) with g exact; the error e[n] obeys
/// |e[n]| <= d |e[n-1]| + u (d y[n-1] + y[n]) <= d |e[n-1]| + 2 u since the response stays below one, so |e[n]| <= 2 u / (1 - d)
/// for every n.
/// </remarks>
[<Fact>]
let ``The step response is one minus the pole to the power n plus one within the rounding of the recursion`` () =
    let unit = 2.0 ** -24.0

    for pole in [ 0.5f; 0.75f; 0.9f; 0.99f ] do
        let output, _ = filtered pole 0.0f (Array.create 1000 1.0f)
        let bound = 2.0 * unit / (1.0 - float pole)

        for n in 0..999 do
            let exact = 1.0 - float pole ** float (n + 1)
            let error = abs (float output[n] - exact)

            if error > bound then
                Assert.Fail $"pole {pole} n {n}: error {error} exceeds {bound}"

/// <summary>
/// With a pole of one half the impulse response is exact powers of two, and the first exact zero is at index 100.
/// </summary>
/// <remarks>
/// y[n] = 2^-(n+1) exactly, and the cut-off turns a magnitude below 2^-100 into zero: 2^-100 itself is kept (index 99) and
/// 2^-101 (index 100) is zero. The pole of 0.9 has its first exact zero at 637, from the oracle's Python in float32
/// (`tools/hashes/one_pole_hashes.py`; the stored float64 reference of another form gives 658).
/// </remarks>
[<Fact>]
let ``The first exact zero of the impulse response is at the index the cut-off decides`` () =
    let impulse = Array.init 1024 (fun index -> match index with 0 -> 1.0f | _ -> 0.0f)
    let half, _ = filtered 0.5f 0.0f impulse
    same 0.5f half[0]
    same (BitConverter.UInt32BitsToSingle 0x0D800000u) half[99]
    same 0u (BitConverter.SingleToUInt32Bits half[100])
    same true (half |> Array.skip 100 |> Array.forall (fun value -> BitConverter.SingleToUInt32Bits value = 0u))
    let nine, _ = filtered 0.9f 0.0f impulse
    same false (BitConverter.SingleToUInt32Bits nine[636] = 0u)
    same 0u (BitConverter.SingleToUInt32Bits nine[637])
    same true (nine |> Array.skip 637 |> Array.forall (fun value -> BitConverter.SingleToUInt32Bits value = 0u))

/// <summary>
/// From a state of eight and silence, a pole of one half halves the state at each sample, exactly.
/// </summary>
[<Fact>]
let ``From a state and silence the output halves at each sample for a pole of one half`` () =
    let output, state = filtered 0.5f 8.0f (Array.zeroCreate 4)
    same [| 4.0f; 2.0f; 1.0f; 0.5f |] output
    same 0.5f state

/// <summary>
/// A pole of zero copies the input, and a magnitude below the cut-off is written as positive zero, and so is a negative zero.
/// </summary>
[<Fact>]
let ``A pole of zero copies the input and the cut-off writes positive zero`` () =
    let small = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let limit = BitConverter.UInt32BitsToSingle 0x0D800000u
    let output, state = filtered 0.0f 0.0f [| 0.25f; -3.5f; small; -small; limit; -limit; -0.0f; 0.0f |]
    same (bitsOf [| 0.25f; -3.5f; 0.0f; 0.0f; limit; -limit; 0.0f; 0.0f |]) (bitsOf output)
    same 0.0f state

/// <summary>
/// A state at the cut-off is kept and one below it after a product is written as zero.
/// </summary>
[<Fact>]
let ``A state that falls below the cut-off is written as zero and stays zero`` () =
    let limit = BitConverter.UInt32BitsToSingle 0x0D800000u
    let output, state = filtered 0.5f limit (Array.zeroCreate 3)
    same (bitsOf [| 0.0f; 0.0f; 0.0f |]) (bitsOf output)
    same 0u (BitConverter.SingleToUInt32Bits state)

/// <summary>
/// An empty block gives back the state it was given and writes nothing.
/// </summary>
[<Fact>]
let ``An empty block leaves the state as it was`` () =
    let output, state = filtered 0.9f 1.25f Array.empty
    same 0 (Array.length output)
    same 1.25f state

/// <summary>
/// A not-a-number input makes the state not a number from then on, as the arithmetic gives it.
/// </summary>
[<Fact>]
let ``A not a number input poisons the state`` () =
    let output, state = filtered 0.5f 0.0f [| 1.0f; Single.NaN; 1.0f |]
    same 0.5f output[0]
    same true (Single.IsNaN output[1] && Single.IsNaN output[2] && Single.IsNaN state)

/// <summary>
/// The block agrees bit for bit with the textbook fold for every length from none to 33 and for poles that round.
/// </summary>
[<Fact>]
let ``The filter agrees with the textbook fold at every block length`` () =
    let source = Array.init 40 (fun index -> float32 ((index * 37 + 11) % 101) * 0.1234567f - 3.0f)

    for pole in [ 0.0f; 0.3f; 0.7f; 0.9f; 0.999f ] do
        for length in 0..33 do
            let part = Array.sub source 0 length
            let output, state = filtered pole 0.375f part
            same (bitsOf (textbook pole 0.375f part)) (bitsOf output)
            same (BitConverter.SingleToUInt32Bits (Array.fold (fun _ value -> value) 0.375f output)) (BitConverter.SingleToUInt32Bits state)

/// <summary>
/// Any cut of a block into blocks, the state carried from one to the next, gives the output and the state of the whole.
/// </summary>
/// <param name="first">A number that picks the first cut.</param>
/// <param name="second">A number that picks the second cut.</param>
[<Property>]
let ``Any cut of the input into blocks gives the same output and state`` first second =
    let source = Array.init 64 (fun index -> float32 ((index * 53 + 7) % 89) * 0.0771f - 3.0f)
    let pick number = ((number % 9) + 9) % 9 + 1
    let whole, wholeState = filtered 0.8f 0.0f source

    let rec go state start lengths pieces =
        match start < Array.length source with
        | false -> Array.concat (List.rev pieces), state
        | true ->
            let length = min (List.head lengths) (Array.length source - start)
            let piece, next = filtered 0.8f state (Array.sub source start length)
            go next (start + length) (List.tail lengths @ [ List.head lengths ]) (piece :: pieces)

    let cut, cutState = go 0.0f 0 [ pick first; pick second ] []
    bitsOf whole = bitsOf cut && BitConverter.SingleToUInt32Bits wholeState = BitConverter.SingleToUInt32Bits cutState
