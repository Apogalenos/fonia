namespace Fonia.Kernels

open System
open System.Runtime.Intrinsics

module internal PowerOfTwoReduction =

    let private magic = 12582912.0f

    let private magicPattern = 0x4B400000

    let private lowest = -126.0f

    let private overflow = 128.0f

    /// <summary>
    /// The value of the polynomial on the fraction, scaled by two to the exponent, in two exact multiplications.
    /// </summary>
    /// <param name="coefficients">The coefficients of two to a power on the half unit either side of zero.</param>
    /// <param name="x">An argument from -126 up to just below 128.</param>
    /// <returns>Two to the power x.</returns>
    /// <remarks>
    /// Adding and taking away 1.5 times 2 to the power 23 rounds x to the nearest whole number, ties to even, with the
    /// whole number in the low bits of the sum, so the exponent is read from the bits and the fraction x - n is exact. The
    /// scale 2^n is built from two powers of two, 2^(n - n/2) and 2^(n/2), because 2^128 is not a float32.
    /// </remarks>
    let private scaledNumber coefficients x =
        let sum = x + magic
        let fraction = x - (sum - magic)
        let exponent = BitConverter.SingleToInt32Bits sum - magicPattern
        let half = exponent >>> 1
        let polynomial = Horner.plain coefficients fraction
        polynomial * BitConverter.Int32BitsToSingle((exponent - half + 127) <<< 23) * BitConverter.Int32BitsToSingle((half + 127) <<< 23)

    /// <summary>
    /// Two to the power of one number: zero below -126, positive infinity from 128 on, a not-a-number kept.
    /// </summary>
    /// <param name="coefficients">The coefficients of two to a power on the half unit either side of zero.</param>
    /// <param name="x">The exponent.</param>
    /// <returns>Two to the power x.</returns>
    let number coefficients x =
        match x >= lowest, x < overflow with
        | true, true -> scaledNumber coefficients x
        | true, false -> Single.PositiveInfinity
        | false, true -> 0.0f
        | false, false -> x

    /// <summary>
    /// Two to the power of four numbers, each as number gives it.
    /// </summary>
    /// <param name="coefficients">The coefficients, in every lane.</param>
    /// <param name="x">The four exponents.</param>
    /// <returns>Two to the power of each.</returns>
    let lanes coefficients x =
        let inRange = Vector128.GreaterThanOrEqual(x, Vector128.Create lowest) &&& Vector128.LessThan(x, Vector128.Create overflow)
        let safe = Vector128.ConditionalSelect(inRange, x, Vector128<float32>.Zero)
        let sum = safe + Vector128.Create magic
        let fraction = safe - (sum - Vector128.Create magic)
        let exponent = sum.AsInt32() - Vector128.Create magicPattern
        let half = Vector128.ShiftRightArithmetic(exponent, 1)
        let first = Vector128.ShiftLeft(exponent - half + Vector128.Create 127, 23).AsSingle()
        let second = Vector128.ShiftLeft(half + Vector128.Create 127, 23).AsSingle()
        let scaled = Horner.plain coefficients fraction * first * second
        let beyond = Vector128.GreaterThanOrEqual(x, Vector128.Create overflow)
        let below = Vector128.LessThan(x, Vector128.Create lowest)
        let infinity = Vector128.Create Single.PositiveInfinity
        Vector128.ConditionalSelect(inRange, scaled, Vector128.ConditionalSelect(beyond, infinity, Vector128.ConditionalSelect(below, Vector128<float32>.Zero, x)))

/// <summary>
/// Two to a power as a body applied to a block: its coefficients as numbers and as lanes.
/// </summary>
[<Struct>]
type PowerOfTwoBody =
    {
        /// The coefficients for one number.
        PowerNumbers: PlainDegreeSeven<float32>
        /// The same coefficients in every lane of a vector.
        PowerLanes: PlainDegreeSeven<Vector128<float32>>
    }

    interface IMapBody with
        /// <summary>Two to the power of one number.</summary>
        /// <param name="value">The exponent.</param>
        /// <returns>The power.</returns>
        member body.Number value = PowerOfTwoReduction.number body.PowerNumbers value
        /// <summary>Two to the power of four numbers.</summary>
        /// <param name="values">The exponents.</param>
        /// <returns>The powers.</returns>
        member body.Lanes values = PowerOfTwoReduction.lanes body.PowerLanes values

module PowerOfTwo =

    let body =
        let coefficients =
            { Plain0 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower0
              Plain1 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower1
              Plain2 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower2
              Plain3 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower3
              Plain4 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower4
              Plain5 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower5
              Plain6 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower6
              Plain7 = PowerOfTwoCoefficients.powerOfTwoCoefficientOfPower7 }

        { PowerNumbers = coefficients
          PowerLanes = coefficients |> PlainDegreeSeven.map (fun value -> Vector128.Create<float32>(value)) }

    /// <summary>
    /// Two to the power of one number.
    /// </summary>
    /// <param name="x">The exponent.</param>
    /// <returns>Two to the power x: zero below -126, positive infinity from 128 on, a not-a-number kept.</returns>
    let number x = PowerOfTwoReduction.number body.PowerNumbers x

    /// <summary>
    /// Two to the power of four numbers.
    /// </summary>
    /// <param name="x">The four exponents.</param>
    /// <returns>The four powers, each as number gives it.</returns>
    let lanes x = PowerOfTwoReduction.lanes body.PowerLanes x
