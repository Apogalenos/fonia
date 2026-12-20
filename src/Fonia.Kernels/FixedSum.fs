namespace Fonia.Kernels

open System
open System.Runtime.Intrinsics

module FixedSum =

    let laneCount = 8

    /// <summary>
    /// Sums one lane of a block: the elements at index, index + 8, ... in index order from positive zero.
    /// </summary>
    /// <param name="block">The numbers to add.</param>
    /// <param name="index">The first index of the lane.</param>
    /// <param name="total">The lane sum so far.</param>
    /// <returns>The lane sum.</returns>
    [<TailCall>]
    let rec private laneSum (block: ReadOnlySpan<float32>) index total =
        if index < block.Length then
            laneSum block (index + laneCount) (total + block[index])
        else
            total

    /// <summary>
    /// Sums a block one number at a time, in the fixed shape.
    /// </summary>
    /// <param name="block">The numbers to add.</param>
    /// <returns>The sum.</returns>
    /// <remarks>
    /// The fixed shape of ADR-0002 rule 4: eight logical lanes, element i added to lane i mod 8 in index order from
    /// positive zero, then the lanes reduced as ((l0 + l4) + (l2 + l6)) + ((l1 + l5) + (l3 + l7)).
    /// </remarks>
    let scalar (block: ReadOnlySpan<float32>) =
        let l0 = laneSum block 0 0.0f
        let l1 = laneSum block 1 0.0f
        let l2 = laneSum block 2 0.0f
        let l3 = laneSum block 3 0.0f
        let l4 = laneSum block 4 0.0f
        let l5 = laneSum block 5 0.0f
        let l6 = laneSum block 6 0.0f
        let l7 = laneSum block 7 0.0f
        ((l0 + l4) + (l2 + l6)) + ((l1 + l5) + (l3 + l7))

    /// <summary>
    /// Adds a block to two vector accumulators in groups of eight, padding the last group with positive zero.
    /// </summary>
    /// <param name="block">The numbers to add.</param>
    /// <param name="start">The first index of the group.</param>
    /// <param name="lo">The accumulator for lanes zero to three.</param>
    /// <param name="hi">The accumulator for lanes four to seven.</param>
    /// <returns>The two accumulators after every group, as a struct tuple so that a block allocates nothing.</returns>
    [<TailCall>]
    let rec private addGroups (block: ReadOnlySpan<float32>) start lo hi =
        match block.Length - start with
        | remaining when remaining >= laneCount ->
            let lowPart = Vector128.Create<float32> (block.Slice(start, 4))
            let highPart = Vector128.Create<float32> (block.Slice(start + 4, 4))
            addGroups block (start + laneCount) (lo + lowPart) (hi + highPart)
        | remaining when remaining > 0 ->
            let padding = Vector128.WithElement(Vector128<float32>.Zero, start % 4, block[start])
            match start % laneCount < 4 with
            | true -> addGroups block (start + 1) (lo + padding) hi
            | false -> addGroups block (start + 1) lo (hi + padding)
        | _ -> struct (lo, hi)

    /// <summary>
    /// Sums a block with two 128-bit vectors as the eight lanes, in the same fixed shape.
    /// </summary>
    /// <param name="block">The numbers to add.</param>
    /// <returns>The sum, bit for bit as the scalar form gives it.</returns>
    let vector (block: ReadOnlySpan<float32>) =
        let struct (lo, hi) = addGroups block 0 Vector128<float32>.Zero Vector128<float32>.Zero
        let sum = lo + hi
        (Vector128.GetElement(sum, 0) + Vector128.GetElement(sum, 2)) + (Vector128.GetElement(sum, 1) + Vector128.GetElement(sum, 3))
