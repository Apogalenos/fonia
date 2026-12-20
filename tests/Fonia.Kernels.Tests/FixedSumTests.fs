module Fonia.Kernels.Tests.FixedSumTests

open System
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
/// The sum of a block by the scalar form.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The sum.</returns>
let private scalarOf block = FixedSum.scalar (ReadOnlySpan<float32>(array = block))

/// <summary>
/// The sum of a block by the vector form.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The sum.</returns>
let private vectorOf block = FixedSum.vector (ReadOnlySpan<float32>(array = block))

/// <summary>
/// The bit pattern of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// The reduction tree written out by hand over eight lane sums.
/// </summary>
/// <param name="lanes">The eight lane sums.</param>
/// <returns>((l0 + l4) + (l2 + l6)) + ((l1 + l5) + (l3 + l7)).</returns>
let private tree lanes =
    let lane = Array.item
    ((lane 0 lanes + lane 4 lanes) + (lane 2 lanes + lane 6 lanes)) + ((lane 1 lanes + lane 5 lanes) + (lane 3 lanes + lane 7 lanes))

/// <summary>
/// The model of the whole sum: each lane takes its elements in index order from positive zero, then the tree.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The sum in the fixed shape.</returns>
let private model block =
    tree (Array.init 8 (fun lane -> block |> Array.indexed |> Array.filter (fun (index, _) -> index % 8 = lane) |> Array.fold (fun total (_, each) -> total + each) 0.0f))

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

/// <summary>
/// The empty block sums to positive zero.
/// </summary>
[<Fact>]
let ``the empty block sums to positive zero`` () =
    same 0u (bitsOf (scalarOf [||]))
    same 0u (bitsOf (vectorOf [||]))

/// <summary>
/// Eight small whole numbers, every partial sum exact, give 36 whatever the tree.
/// </summary>
[<Fact>]
let ``a block of one to eight sums exactly`` () =
    let block = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f; 7.0f; 8.0f |]
    same 36.0f (scalarOf block)
    same 36.0f (vectorOf block)
    same 1.0f (scalarOf [| 1.0f |])
    same 1.0f (vectorOf [| 1.0f |])

/// <summary>
/// One lane receives 2^24, 1 and 1 in that order: 2^24 + 1 rounds back to 2^24 twice, where the other order gives 2^24 + 2.
/// The expected value is the tree written out by hand; a left-to-right sum of the same numbers is another number.
/// </summary>
[<Fact>]
let ``the lane sums keep index order and the tree keeps its shape`` () =
    let block = Array.zeroCreate 17
    block[0] <- 16777216.0f
    block[8] <- 1.0f
    block[16] <- 1.0f
    let expected = ((16777216.0f + 0.0f) + (0.0f + 0.0f)) + ((0.0f + 0.0f) + (0.0f + 0.0f))
    same (bitsOf expected) (bitsOf (scalarOf block))
    same (bitsOf expected) (bitsOf (vectorOf block))
    let otherOrder = Array.sum [| 1.0f; 1.0f; 16777216.0f |]
    Assert.NotEqual(bitsOf expected, bitsOf otherOrder)

/// <summary>
/// Eight lanes of values chosen so that the pairing matters: lane zero cancels lane four exactly, which no other pairing does.
/// </summary>
[<Fact>]
let ``the tree pairs lane zero with lane four and not with lane one`` () =
    let block = [| 1.0e8f; 1.0f; 1.0f; 1.0f; -1.0e8f; 1.0f; 1.0f; 1.0f |]
    let expected = ((1.0e8f + -1.0e8f) + (1.0f + 1.0f)) + ((1.0f + 1.0f) + (1.0f + 1.0f))
    same (bitsOf expected) (bitsOf (scalarOf block))
    same (bitsOf expected) (bitsOf (vectorOf block))
    Assert.NotEqual(bitsOf expected, bitsOf (Array.fold (+) 0.0f block))

/// <summary>
/// Both forms equal the model, and each other, bit for bit, on every length that exercises a path.
/// </summary>
[<Property>]
let ``both forms equal the model on every length`` () =
    let pool = [| 1.0e8f; 1.0f; -1.0e8f; 0.1f; 3.3f; -0.7f; 16777216.0f; 1.0e-3f; -1.0e-30f; 0.0f; -0.0f; 123456.78f |]

    let blocks =
        Gen.elements lengths
        |> Gen.bind (fun length -> Gen.arrayOfLength length (Gen.elements pool))

    Prop.forAll (Arb.fromGen blocks) (fun block ->
        bitsOf (scalarOf block) = bitsOf (model block) && bitsOf (vectorOf block) = bitsOf (model block))

/// <summary>
/// Every length of the list, with a ramp of unequal numbers, gives the same bits in both forms.
/// </summary>
[<Fact>]
let ``both forms agree on a ramp at every length`` () =
    for length in lengths do
        let block = Array.init length (fun index -> float32 (index + 1) * 0.1f - 1.7f)
        same (bitsOf (model block)) (bitsOf (scalarOf block))
        same (bitsOf (model block)) (bitsOf (vectorOf block))
