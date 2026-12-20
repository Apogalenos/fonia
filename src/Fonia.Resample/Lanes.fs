namespace Fonia.Resample

open System
open System.Runtime.Intrinsics

module Lanes =

    /// <summary>
    /// The sum of one lane's remaining tap, for the less than eight taps that follow the last whole group.
    /// </summary>
    /// <param name="row">The coefficients.</param>
    /// <param name="window">The inputs, as many as the coefficients.</param>
    /// <param name="index">The index of the first remaining tap, a multiple of eight.</param>
    /// <param name="lane">The lane, from 0 to 7.</param>
    /// <param name="total">The lane's sum so far.</param>
    /// <returns>The lane's sum with its remaining tap, if it has one.</returns>
    let private remainingTap (row: ReadOnlySpan<float32>) (window: ReadOnlySpan<float32>) index lane total =
        match index + lane < row.Length with
        | true -> total + float row[index + lane] * float window[index + lane]
        | false -> total

    /// <summary>
    /// The combination of the eight lanes by the fixed tree.
    /// </summary>
    /// <param name="a0">The sum of lane 0.</param>
    /// <param name="a1">The sum of lane 1.</param>
    /// <param name="a2">The sum of lane 2.</param>
    /// <param name="a3">The sum of lane 3.</param>
    /// <param name="a4">The sum of lane 4.</param>
    /// <param name="a5">The sum of lane 5.</param>
    /// <param name="a6">The sum of lane 6.</param>
    /// <param name="a7">The sum of lane 7.</param>
    /// <returns>((a0 + a1) + (a2 + a3)) + ((a4 + a5) + (a6 + a7)).</returns>
    let private tree a0 a1 a2 a3 a4 a5 a6 a7 =
        ((a0 + a1) + (a2 + a3)) + ((a4 + a5) + (a6 + a7))

    /// <summary>
    /// The sum of the products of a row and a window, one tap at a time, in eight lanes of float64.
    /// </summary>
    /// <param name="row">The coefficients.</param>
    /// <param name="window">The inputs, as many as the coefficients.</param>
    /// <param name="index">The index of the next group of eight taps.</param>
    /// <param name="a0">The sum of lane 0 so far.</param>
    /// <param name="a1">The sum of lane 1 so far.</param>
    /// <param name="a2">The sum of lane 2 so far.</param>
    /// <param name="a3">The sum of lane 3 so far.</param>
    /// <param name="a4">The sum of lane 4 so far.</param>
    /// <param name="a5">The sum of lane 5 so far.</param>
    /// <param name="a6">The sum of lane 6 so far.</param>
    /// <param name="a7">The sum of lane 7 so far.</param>
    /// <returns>The sum, the lanes combined by the tree.</returns>
    [<TailCall>]
    let rec private scalarGroups (row: ReadOnlySpan<float32>) (window: ReadOnlySpan<float32>) index a0 a1 a2 a3 a4 a5 a6 a7 =
        match index + 8 <= row.Length with
        | true ->
            scalarGroups
                row
                window
                (index + 8)
                (a0 + float row[index] * float window[index])
                (a1 + float row[index + 1] * float window[index + 1])
                (a2 + float row[index + 2] * float window[index + 2])
                (a3 + float row[index + 3] * float window[index + 3])
                (a4 + float row[index + 4] * float window[index + 4])
                (a5 + float row[index + 5] * float window[index + 5])
                (a6 + float row[index + 6] * float window[index + 6])
                (a7 + float row[index + 7] * float window[index + 7])
        | false ->
            tree
                (remainingTap row window index 0 a0)
                (remainingTap row window index 1 a1)
                (remainingTap row window index 2 a2)
                (remainingTap row window index 3 a3)
                (remainingTap row window index 4 a4)
                (remainingTap row window index 5 a5)
                (remainingTap row window index 6 a6)
                (remainingTap row window index 7 a7)

    /// <summary>
    /// The sum of the products of a row of the table and a window of inputs, in float64, before the rounding to float32:
    /// the scalar form, which is the oracle of the vector form.
    /// </summary>
    /// <param name="row">The coefficients.</param>
    /// <param name="window">The inputs, as many as the coefficients.</param>
    /// <returns>The sum in the fixed order: lane l adds the taps whose index leaves l modulo 8, in ascending order from
    /// zero, and the lanes are combined by the tree.</returns>
    /// <remarks>
    /// A float32 times a float32 is exact in float64. ADR-0002 rules 3 and 4: only additions and multiplications, a fixed
    /// number of lanes and a fixed tree. The rounding to float32 hides the order of the sum except at a tie, so a test
    /// pins the order on this float64 value.
    /// </remarks>
    let scalar (row: ReadOnlySpan<float32>) (window: ReadOnlySpan<float32>) =
        scalarGroups row window 0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0

    /// <summary>
    /// The sum of the products in four 128-bit vectors of two float64 lanes each, the same eight lanes.
    /// </summary>
    /// <param name="row">The coefficients.</param>
    /// <param name="window">The inputs, as many as the coefficients.</param>
    /// <param name="index">The index of the next group of eight taps.</param>
    /// <param name="lanes01">Lanes 0 and 1 so far.</param>
    /// <param name="lanes23">Lanes 2 and 3 so far.</param>
    /// <param name="lanes45">Lanes 4 and 5 so far.</param>
    /// <param name="lanes67">Lanes 6 and 7 so far.</param>
    /// <returns>The sum, the lanes combined by the tree, the remaining taps added to their lanes one at a time.</returns>
    [<TailCall>]
    let rec private vectorGroups (row: ReadOnlySpan<float32>) (window: ReadOnlySpan<float32>) index lanes01 lanes23 lanes45 lanes67 =
        match index + 8 <= row.Length with
        | true ->
            let rowLow = Vector128.Create<float32>(row.Slice(index, 4))
            let rowHigh = Vector128.Create<float32>(row.Slice(index + 4, 4))
            let windowLow = Vector128.Create<float32>(window.Slice(index, 4))
            let windowHigh = Vector128.Create<float32>(window.Slice(index + 4, 4))

            vectorGroups
                row
                window
                (index + 8)
                (lanes01 + Vector128.WidenLower rowLow * Vector128.WidenLower windowLow)
                (lanes23 + Vector128.WidenUpper rowLow * Vector128.WidenUpper windowLow)
                (lanes45 + Vector128.WidenLower rowHigh * Vector128.WidenLower windowHigh)
                (lanes67 + Vector128.WidenUpper rowHigh * Vector128.WidenUpper windowHigh)
        | false ->
            tree
                (remainingTap row window index 0 (Vector128.GetElement(lanes01, 0)))
                (remainingTap row window index 1 (Vector128.GetElement(lanes01, 1)))
                (remainingTap row window index 2 (Vector128.GetElement(lanes23, 0)))
                (remainingTap row window index 3 (Vector128.GetElement(lanes23, 1)))
                (remainingTap row window index 4 (Vector128.GetElement(lanes45, 0)))
                (remainingTap row window index 5 (Vector128.GetElement(lanes45, 1)))
                (remainingTap row window index 6 (Vector128.GetElement(lanes67, 0)))
                (remainingTap row window index 7 (Vector128.GetElement(lanes67, 1)))

    /// <summary>
    /// The sum of the products of a row and a window with 128-bit vectors: the vector form.
    /// </summary>
    /// <param name="row">The coefficients.</param>
    /// <param name="window">The inputs, as many as the coefficients.</param>
    /// <returns>The same float64 as the scalar form gives, bit for bit.</returns>
    /// <remarks>
    /// A float32 widened to float64 is exact, the product of two is exact, and each lane adds its taps in ascending order,
    /// so a fused multiply-add would give the same bits as a multiplication and an addition.
    /// </remarks>
    let vector (row: ReadOnlySpan<float32>) (window: ReadOnlySpan<float32>) =
        vectorGroups row window 0 Vector128<float>.Zero Vector128<float>.Zero Vector128<float>.Zero Vector128<float>.Zero
