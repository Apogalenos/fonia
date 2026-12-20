module Fonia.Kernels.Tests.CutOffTests

open System
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The number with the given bit pattern.
/// </summary>
/// <param name="bits">The pattern.</param>
/// <returns>The number.</returns>
let private numberOf bits = BitConverter.UInt32BitsToSingle bits

/// <summary>
/// The bit pattern of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

let private cases =
    [ 0x0D800000u, 0x0D800000u
      0x0D800001u, 0x0D800001u
      0x0D7FFFFFu, 0u
      0x8D800000u, 0x8D800000u
      0x8D800001u, 0x8D800001u
      0x8D7FFFFFu, 0u
      0u, 0u
      0x80000000u, 0u
      0x00000001u, 0u
      0x80000001u, 0u
      0x007FFFFFu, 0u
      0x00800000u, 0u
      0x80800000u, 0u
      0x3F800000u, 0x3F800000u
      0xBF800000u, 0xBF800000u
      0x7F7FFFFFu, 0x7F7FFFFFu
      0xFF7FFFFFu, 0xFF7FFFFFu
      0x7F800000u, 0x7F800000u
      0xFF800000u, 0xFF800000u
      0x7FC00000u, 0x7FC00000u
      0xFFC00000u, 0xFFC00000u
      0x7F800001u, 0x7F800001u ]

/// <summary>
/// The limit is 2 to the power -100 exactly.
/// </summary>
[<Fact>]
let ``the limit is two to the power minus one hundred`` () =
    same 0x0D800000u (bitsOf CutOff.limit)
    same 1.0f (CutOff.limit * numberOf 0x71800000u)

/// <summary>
/// Each pattern of the table is kept or turned into positive zero by the scalar form.
/// </summary>
[<Fact>]
let ``the scalar form keeps what is at or above the limit and zeroes what is below`` () =
    for input, expected in cases do
        same expected (bitsOf (CutOff.scalar (numberOf input)))

/// <summary>
/// Each pattern of the table is treated the same in every lane of the vector form.
/// </summary>
[<Fact>]
let ``the vector form does the same in every lane`` () =
    for input, expected in cases do
        let result = CutOff.vector (Vector128.Create(numberOf input))

        for lane in 0..3 do
            same expected (bitsOf (result.GetElement lane))

/// <summary>
/// Four different patterns in one vector are each decided by their own lane.
/// </summary>
[<Fact>]
let ``lanes of one vector are decided independently`` () =
    let result = CutOff.vector (Vector128.Create(numberOf 0x0D7FFFFFu, numberOf 0x0D800000u, numberOf 0x8D7FFFFFu, numberOf 0x8D800000u))
    same [ 0u; 0x0D800000u; 0u; 0x8D800000u ] [ for lane in 0..3 -> bitsOf (result.GetElement lane) ]

/// <summary>
/// Any pattern, near the limit or anywhere, is kept when its magnitude bits reach 0x0D800000 and zeroed otherwise,
/// the same in both forms.
/// </summary>
[<Property>]
let ``both forms follow the integer comparison of the magnitude bits`` () =
    let near = Gen.map (fun offset -> uint32 (0x0D800000 + offset)) (Gen.choose (-40, 40))
    let signed = Gen.map2 (fun magnitude negative -> if negative then magnitude ||| 0x80000000u else magnitude) near (Gen.elements [ true; false ])
    let anywhere = Gen.map (fun (high, low) -> (uint32 high <<< 16) ||| uint32 low) (Gen.zip (Gen.choose (0, 65535)) (Gen.choose (0, 65535)))

    Prop.forAll (Arb.fromGen (Gen.oneof [ signed; anywhere ])) (fun input ->
        let expected = if (input &&& 0x7FFFFFFFu) >= 0x0D800000u then input else 0u
        let lanes = CutOff.vector (Vector128.Create(numberOf input))
        bitsOf (CutOff.scalar (numberOf input)) = expected && bitsOf (lanes.GetElement 2) = expected)
