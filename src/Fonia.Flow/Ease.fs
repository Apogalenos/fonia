namespace Fonia.Flow

open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// A count of steps, one or more: a whole number checked once by its maker.
/// </summary>
type StepCount =
    private
        {
            /// The number of steps.
            StepTotal: int
        }

/// <summary>
/// Why a number is not a count of steps.
/// </summary>
type StepCountError =
    | StepCountBelowOne of count: int
    | StepCountBeyondLimit of count: int

module StepCount =

    let limit = 65536

    /// <summary>
    /// Makes a count of steps.
    /// </summary>
    /// <param name="count">The number of steps, from one to the limit.</param>
    /// <returns>The count, or why it is refused.</returns>
    let create count =
        match count < 1, count > limit with
        | true, _ -> Error(StepCountBelowOne count)
        | false, true -> Error(StepCountBeyondLimit count)
        | false, false -> Ok { StepTotal = count }

    /// <summary>
    /// The number of steps, to match on.
    /// </summary>
    /// <param name="count">The count.</param>
    /// <returns>The number of steps.</returns>
    let (|StepCount|) count = count.StepTotal

/// <summary>
/// The power of the polynomial of an ease: the second, the third or the fifth.
/// </summary>
type Degree =
    | Quadratic
    | Cubic
    | Quintic

/// <summary>
/// Which part of the movement is the slow one.
/// </summary>
type Direction =
    | In
    | Out
    | InOut

/// <summary>
/// A shape on the unit interval whose two ends are exact: zero at the start and one at the end.
/// </summary>
type Ease =
    | Linear
    | Steps of StepCount
    | Power of Degree * Direction
    | Smooth
    | Exponential of Direction
    | Sinusoidal of Direction

module internal EaseKernel =

    /// <summary>
    /// Keeps one position between zero and one, giving the positive start for a not-a-number or minus zero.
    /// </summary>
    /// <param name="x">The position.</param>
    /// <returns>The clamped position.</returns>
    let private clamped x =
        match x > 1.0f, x > 0.0f with
        | true, _ -> 1.0f
        | false, true -> x
        | false, false -> 0.0f

    /// <summary>
    /// Keeps four positions between zero and one, giving the positive start for a not-a-number or minus zero.
    /// </summary>
    /// <param name="x">The four positions.</param>
    /// <returns>The clamped positions.</returns>
    let private clampedLanes x =
        let zero = Vector128<float32>.Zero
        let one = Vector128.Create 1.0f
        Vector128.ConditionalSelect(Vector128.GreaterThan(x, one), one, Vector128.ConditionalSelect(Vector128.GreaterThan(x, zero), x, zero))

    /// <summary>
    /// The power of one number by a degree: the square, the cube or the fifth power.
    /// </summary>
    /// <param name="degree">The degree.</param>
    /// <param name="x">The number.</param>
    /// <returns>The power.</returns>
    let private powerOf degree x =
        let square = x * x
        match degree with
        | Quadratic -> square
        | Cubic -> square * x
        | Quintic -> (square * square) * x

    /// <summary>
    /// The power of four numbers by a degree: the square, the cube or the fifth power.
    /// </summary>
    /// <param name="degree">The degree.</param>
    /// <param name="x">The four numbers.</param>
    /// <returns>The powers.</returns>
    let private powerOfLanes degree x =
        let square = x * x
        match degree with
        | Quadratic -> square
        | Cubic -> square * x
        | Quintic -> (square * square) * x

    /// <summary>
    /// The scale of the first half of a power ease that runs both ways.
    /// </summary>
    /// <param name="degree">The degree.</param>
    /// <returns>The scale: two, four or sixteen.</returns>
    let private inOutScale degree =
        match degree with
        | Quadratic -> 2.0f
        | Cubic -> 4.0f
        | Quintic -> 16.0f

    /// <summary>
    /// The power ease in one direction at one position.
    /// </summary>
    /// <param name="degree">The degree of the power.</param>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped position.</param>
    /// <returns>The value of the ease.</returns>
    let private powerEase degree direction x =
        match direction with
        | In -> powerOf degree x
        | Out -> 1.0f - powerOf degree (1.0f - x)
        | InOut ->
            if x < 0.5f then
                powerOf degree x * inOutScale degree
            else
                1.0f - powerOf degree ((1.0f - x) * 2.0f) * 0.5f

    /// <summary>
    /// The power ease in one direction at four positions.
    /// </summary>
    /// <param name="degree">The degree of the power.</param>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped positions.</param>
    /// <returns>The values of the ease.</returns>
    let private powerEaseLanes degree direction x =
        let one = Vector128.Create 1.0f
        let half = Vector128.Create 0.5f
        let two = Vector128.Create 2.0f
        match direction with
        | In -> powerOfLanes degree x
        | Out -> one - powerOfLanes degree (one - x)
        | InOut ->
            let low = powerOfLanes degree x * Vector128.Create(inOutScale degree)
            let high = one - powerOfLanes degree ((one - x) * two) * half
            Vector128.ConditionalSelect(Vector128.LessThan(x, half), low, high)

    /// <summary>
    /// The exponential ease before its direction: the in form at one position.
    /// </summary>
    /// <param name="x">The clamped position.</param>
    /// <returns>The value of the in form.</returns>
    let private exponentialOf x =
        (PowerOfTwo.number (10.0f * x) - 1.0f) / 1023.0f

    /// <summary>
    /// The exponential ease before its direction: the in form at four positions.
    /// </summary>
    /// <param name="x">The clamped positions.</param>
    /// <returns>The values of the in form.</returns>
    let private exponentialOfLanes x =
        (PowerOfTwo.lanes ((Vector128.Create 10.0f) * x) - Vector128.Create 1.0f) / Vector128.Create 1023.0f

    /// <summary>
    /// The exponential ease in one direction at one position.
    /// </summary>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped position.</param>
    /// <returns>The value of the ease.</returns>
    let private exponentialEase direction x =
        match direction with
        | In -> exponentialOf x
        | Out -> 1.0f - exponentialOf (1.0f - x)
        | InOut ->
            if x < 0.5f then
                exponentialOf (x * 2.0f) * 0.5f
            else
                1.0f - exponentialOf ((1.0f - x) * 2.0f) * 0.5f

    /// <summary>
    /// The exponential ease in one direction at four positions.
    /// </summary>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped positions.</param>
    /// <returns>The values of the ease.</returns>
    let private exponentialEaseLanes direction x =
        let one = Vector128.Create 1.0f
        let half = Vector128.Create 0.5f
        let two = Vector128.Create 2.0f
        match direction with
        | In -> exponentialOfLanes x
        | Out -> one - exponentialOfLanes (one - x)
        | InOut ->
            let low = exponentialOfLanes (x * two) * half
            let high = one - exponentialOfLanes ((one - x) * two) * half
            Vector128.ConditionalSelect(Vector128.LessThan(x, half), low, high)

    /// <summary>
    /// The sine of a quarter turn at one position.
    /// </summary>
    /// <param name="x">The clamped position.</param>
    /// <returns>The sine of the quarter turn.</returns>
    let private sineOf x =
        PhaseSine.number PhaseSine.sine (Phase.ofSteps (uint32 (x * 1073741824.0f)))

    /// <summary>
    /// The sine of a quarter turn at four positions.
    /// </summary>
    /// <param name="x">The clamped positions.</param>
    /// <returns>The sines of the quarter turn.</returns>
    let private sineOfLanes x =
        PhaseSine.lanes PhaseSine.sine (Vector128.ConvertToUInt32 (x * Vector128.Create 1073741824.0f))

    /// <summary>
    /// The sinusoidal ease in one direction at one position.
    /// </summary>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped position.</param>
    /// <returns>The value of the ease.</returns>
    let private sinusoidalEase direction x =
        match direction with
        | In -> 1.0f - sineOf (1.0f - x)
        | Out -> sineOf x
        | InOut ->
            let s = sineOf x
            s * s

    /// <summary>
    /// The sinusoidal ease in one direction at four positions.
    /// </summary>
    /// <param name="direction">The slow part of the movement.</param>
    /// <param name="x">The clamped positions.</param>
    /// <returns>The values of the ease.</returns>
    let private sinusoidalEaseLanes direction x =
        let one = Vector128.Create 1.0f
        match direction with
        | In -> one - sineOfLanes (one - x)
        | Out -> sineOfLanes x
        | InOut ->
            let s = sineOfLanes x
            s * s

    /// <summary>
    /// The ease at one number of the unit interval.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <param name="x">The position; below zero or not a number gives the start, above one the end.</param>
    /// <returns>The value of the ease.</returns>
    let number ease x =
        let x = clamped x
        match ease with
        | Linear -> x
        | Smooth -> (x * x) * (3.0f - 2.0f * x)
        | Power(degree, direction) -> powerEase degree direction x
        | Steps count ->
            let (StepCount.StepCount n) = count
            float32 (int (x * float32 n)) / float32 n
        | Exponential direction -> exponentialEase direction x
        | Sinusoidal direction -> sinusoidalEase direction x

    /// <summary>
    /// The ease at four numbers of the unit interval.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <param name="xs">The four positions.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes ease xs =
        let x = clampedLanes xs
        match ease with
        | Linear -> x
        | Smooth -> (x * x) * (Vector128.Create 3.0f - Vector128.Create 2.0f * x)
        | Power(degree, direction) -> powerEaseLanes degree direction x
        | Steps count ->
            let (StepCount.StepCount n) = count
            let steps = Vector128.Create(float32 n)
            Vector128.ConvertToSingle(Vector128.ConvertToInt32(x * steps)) / steps
        | Exponential direction -> exponentialEaseLanes direction x
        | Sinusoidal direction -> sinusoidalEaseLanes direction x

/// <summary>
/// An ease as a body applied to a block: the same ease on one number and on four lanes.
/// </summary>
[<Struct>]
type EaseBody =
    {
        /// The ease the body applies.
        Shape: Ease
    }

    interface IMapBody with
        /// <summary>The ease at one number.</summary>
        /// <param name="value">The position.</param>
        /// <returns>The value.</returns>
        member body.Number value = EaseKernel.number body.Shape value
        /// <summary>The ease at four numbers.</summary>
        /// <param name="values">The positions.</param>
        /// <returns>The values.</returns>
        member body.Lanes values = EaseKernel.lanes body.Shape values

module Ease =

    /// <summary>
    /// The ease at one number of the unit interval.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <param name="x">The position; below zero or not a number gives the start, above one the end.</param>
    /// <returns>The value of the ease.</returns>
    let number ease x = EaseKernel.number ease x

    /// <summary>
    /// The ease at four numbers of the unit interval.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <param name="xs">The four positions.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes ease xs = EaseKernel.lanes ease xs

    /// <summary>
    /// The body that applies an ease to a block.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <returns>The body.</returns>
    let body ease = { Shape = ease }

    /// <summary>
    /// The ease of a number of steps.
    /// </summary>
    /// <param name="count">The number of steps.</param>
    /// <returns>The ease, or why the count is refused.</returns>
    let steps count = StepCount.create count |> Result.map Steps

    let linear = Linear
    let smooth = Smooth
    let quadraticIn = Power(Quadratic, In)
    let quadraticOut = Power(Quadratic, Out)
    let quadraticInOut = Power(Quadratic, InOut)
    let cubicIn = Power(Cubic, In)
    let cubicOut = Power(Cubic, Out)
    let cubicInOut = Power(Cubic, InOut)
    let quinticIn = Power(Quintic, In)
    let quinticOut = Power(Quintic, Out)
    let quinticInOut = Power(Quintic, InOut)
    let exponentialIn = Exponential In
    let exponentialOut = Exponential Out
    let exponentialInOut = Exponential InOut
    let sinusoidalIn = Sinusoidal In
    let sinusoidalOut = Sinusoidal Out
    let sinusoidalInOut = Sinusoidal InOut
