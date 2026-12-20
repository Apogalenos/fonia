module Fonia.Primitives.Tests.QuantiserTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.EffectSupport
open Fonia.Vectors

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private hashedDepths = [ 1; 2; 4; 8; 16; 24 ]

/// <summary>
/// The quantiser of a number of bits that must be valid.
/// </summary>
/// <param name="count">The number of bits.</param>
/// <returns>The quantiser.</returns>
let private quantiserOf count =
    match BitDepth.create count with
    | Ok depth -> Quantiser.ofBitDepth depth
    | Error error -> failwith $"a depth of the tests is refused: %A{error}"

/// <summary>
/// A quantiser applied to a block by the vector form.
/// </summary>
/// <param name="quantiser">The quantiser.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byLanes quantiser source =
    let target = Array.zeroCreate (Array.length source)
    Quantiser.apply quantiser (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// A quantiser applied to a block by the scalar form.
/// </summary>
/// <param name="quantiser">The quantiser.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byNumbers quantiser source =
    let target = Array.zeroCreate (Array.length source)
    Quantiser.applyNumbers quantiser (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The number of bits is checked once, by its maker: from one to 24 is a depth, anything else is a typed error that
/// carries the number.
/// </summary>
[<Fact>]
let ``a bit depth is made from one to twenty four bits and refused otherwise`` () =
    for count in [ 1; 2; 8; 16; 23; 24 ] do
        match BitDepth.create count with
        | Ok(BitDepth.Bits kept) -> same count kept
        | Error error -> Assert.Fail $"{count} bits are refused: %A{error}"

    same (Error(BitsBelowOne 0)) (BitDepth.create 0 |> Result.map (fun _ -> ()))
    same (Error(BitsBelowOne -5)) (BitDepth.create -5 |> Result.map (fun _ -> ()))
    same (Error(BitsBelowOne Int32.MinValue)) (BitDepth.create Int32.MinValue |> Result.map (fun _ -> ()))
    same (Error(BitsAboveTwentyFour 25)) (BitDepth.create 25 |> Result.map (fun _ -> ()))
    same (Error(BitsAboveTwentyFour Int32.MaxValue)) (BitDepth.create Int32.MaxValue |> Result.map (fun _ -> ()))

/// <summary>
/// The stored columns of four and eight bits are reproduced bit for bit: every value is a multiple of a power of two and
/// every operation is exact, so the stored double is the float32 result.
/// </summary>
[<Fact>]
let ``the quantiser gives the stored columns bit for bit`` () =
    let rows = StoredVectors.rows 3 "effects/bitcrush-quantise"
    same 513 rows.Length
    let inputs = rows |> Array.map (fun row -> float32 row[0])

    for column, count in [ 1, 4; 2, 8 ] do
        let expected = rows |> Array.map (fun row -> float32 row[column])
        same (patternsOf expected) (patternsOf (byNumbers (quantiserOf count) inputs))
        same (patternsOf expected) (patternsOf (byLanes (quantiserOf count) inputs))

/// <summary>
/// Every half is rounded to the even neighbour, built by hand: for a step of one over q, the half between two levels j
/// and j + 1 goes to the even one, the number just below it to j and the number just above it to j + 1.
/// </summary>
[<Fact>]
let ``halves go to the even level and their neighbours to the nearer`` () =
    for count in [ 1; 2; 3; 4; 8; 12 ] do
        let q = float32 (1 <<< (count - 1))
        let quantiser = quantiserOf count

        let level whole source =
            match whole = 0 && source < 0.0f with
            | true -> -0.0f
            | false -> float32 whole / q

        for j in -(1 <<< (count - 1)) - 1 .. (1 <<< (count - 1)) do
            let half = (float32 j + 0.5f) / q
            let upper = if j % 2 = 0 then j else j + 1
            let nearerZero = BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits half - 1u)
            let fartherFromZero = BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits half + 1u)
            let lowerOfTwo, higherOfTwo = if half > 0.0f then nearerZero, fartherFromZero else fartherFromZero, nearerZero
            let produced value = BitConverter.SingleToUInt32Bits(Quantiser.number quantiser value)
            same (BitConverter.SingleToUInt32Bits(level upper half)) (produced half)
            same (BitConverter.SingleToUInt32Bits(level j lowerOfTwo)) (produced lowerOfTwo)
            same (BitConverter.SingleToUInt32Bits(level (j + 1) higherOfTwo)) (produced higherOfTwo)

/// <summary>
/// The properties of a quantiser over a sweep: the error is at most half a step, the result is a multiple of the step, it
/// is odd and idempotent bit for bit, and a number from 2^(24 - bits) up is returned as it is.
/// </summary>
[<Fact>]
let ``the quantiser has an error of half a step, is odd and idempotent and keeps what is large`` () =
    let sweep = Array.init 40001 (fun index -> float32 (index - 20000) * 0.00053f)

    for count in hashedDepths do
        let quantiser = quantiserOf count
        let q = float32 (1 <<< (count - 1))
        let threshold = float32 (1 <<< (24 - count))

        for x in sweep do
            let y = Quantiser.number quantiser x

            match abs x < threshold with
            | true ->
                same true (abs (float y - float x) <= 0.5 / float q)
                same 0.0f (y * q - Single.Round(y * q))
            | false -> same (BitConverter.SingleToUInt32Bits x) (BitConverter.SingleToUInt32Bits y)

            same (BitConverter.SingleToUInt32Bits y) (BitConverter.SingleToUInt32Bits(Quantiser.number quantiser y))
            same (BitConverter.SingleToUInt32Bits(-y)) (BitConverter.SingleToUInt32Bits(Quantiser.number quantiser -x))

/// <summary>
/// The edges: zero keeps its sign, a small negative number goes to negative zero, infinity and the largest number are kept,
/// the threshold itself is kept and a not-a-number gives a not-a-number.
/// </summary>
[<Fact>]
let ``the edges of the quantiser`` () =
    let quantiser = quantiserOf 8
    let pattern value = BitConverter.SingleToUInt32Bits(Quantiser.number quantiser value)
    same 0u (pattern 0.0f)
    same 0x80000000u (pattern -0.0f)
    same 0x80000000u (pattern -1.0e-10f)
    same 0u (pattern 1.0e-10f)
    same (BitConverter.SingleToUInt32Bits Single.PositiveInfinity) (pattern Single.PositiveInfinity)
    same (BitConverter.SingleToUInt32Bits Single.NegativeInfinity) (pattern Single.NegativeInfinity)
    same (BitConverter.SingleToUInt32Bits Single.MaxValue) (pattern Single.MaxValue)
    same (BitConverter.SingleToUInt32Bits 65536.0f) (pattern 65536.0f)
    same (BitConverter.SingleToUInt32Bits 65535.5f) (pattern 65535.5f)
    same true (Single.IsNaN(Quantiser.number quantiser Single.NaN))
    same 1.0f (Quantiser.number (quantiserOf 1) 0.75f)
    same 0.0f (Quantiser.number (quantiserOf 1) 0.5f)
    same -1.0f (Quantiser.number (quantiserOf 1) -0.75f)

/// <summary>
/// The vector form equals the scalar form on every length around the vector widths, over a ramp and the edges.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    let special = [| 0.0f; -0.0f; 0.5f; -0.5f; Single.PositiveInfinity; Single.NegativeInfinity; Single.MaxValue; 1.0e-10f; 65536.0f; 0.0390625f |]

    for count in hashedDepths do
        let quantiser = quantiserOf count

        for length in lengths do
            let source = Array.init length (fun index -> if index % 4 = 3 then special[index / 4 % special.Length] else float32 (index - 11) * 0.0371f)
            let expected = Array.map (Quantiser.number quantiser) source
            same (patternsOf expected) (patternsOf (byNumbers quantiser source))
            same (patternsOf expected) (patternsOf (byLanes quantiser source))

/// <summary>
/// The vector form equals the scalar form on random blocks, every number of bits.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let numbers = Gen.map (fun count -> float32 count / 7919.0f) (Gen.choose (-90000000, 90000000))
    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length numbers)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        hashedDepths |> List.forall (fun count -> patternsOf (byNumbers (quantiserOf count) source) = patternsOf (byLanes (quantiserOf count) source)))

/// <summary>
/// The quantiser of each stored depth gives its stored hash over the stored input, the ties and their neighbours among it,
/// by the vector form and by the scalar form.
/// </summary>
[<Fact>]
let ``each depth gives its stored hash over the stored input`` () =
    let input = storedInput "quantiser"
    same true (input.Length > 2400)

    for count in hashedDepths do
        StoredHash.expectHash (storedHash $"quantiser-{count}") (byLanes (quantiserOf count) input)
        StoredHash.expectHash (storedHash $"quantiser-{count}") (byNumbers (quantiserOf count) input)
