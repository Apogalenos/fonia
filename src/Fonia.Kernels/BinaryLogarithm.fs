namespace Fonia.Kernels

open System
open System.Runtime.Intrinsics
open Fonia.Kernels.BinaryLogarithmCoefficients

module BinaryLogarithm =

    /// <summary>
    /// A number as the same number in every lane of a vector.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>Four lanes of it.</returns>
    /// <remarks>
    /// The conversion to float32 is the identity on a float32; it is what lets the overload of Create be settled with no
    /// annotation.
    /// </remarks>
    let inline private inLanes value = Vector128.Create(float32 value)

    /// <summary>
    /// The binary logarithm's series on one number or on four lanes: the same operations in the same order as the
    /// coefficient file states them.
    /// </summary>
    /// <param name="lift">Turns a coefficient into the number type of the argument.</param>
    /// <param name="f">The fraction from the reduction, between minus 0.2929 and 0.4143.</param>
    /// <returns>c0 + f * (c1 + f * (c2 + ... + f * c9)).</returns>
    let inline private reduced lift f =
        let through8 = lift binaryLogarithmCoefficientOfPower8 + f * lift binaryLogarithmCoefficientOfPower9
        let through7 = lift binaryLogarithmCoefficientOfPower7 + f * through8
        let through6 = lift binaryLogarithmCoefficientOfPower6 + f * through7
        let through5 = lift binaryLogarithmCoefficientOfPower5 + f * through6
        let through4 = lift binaryLogarithmCoefficientOfPower4 + f * through5
        let through3 = lift binaryLogarithmCoefficientOfPower3 + f * through4
        let through2 = lift binaryLogarithmCoefficientOfPower2 + f * through3
        let through1 = lift binaryLogarithmCoefficientOfPower1 + f * through2
        lift binaryLogarithmCoefficientOfPower0 + f * through1

    /// <summary>
    /// The binary logarithm of one number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>Its binary logarithm.</returns>
    /// <remarks>
    /// Zero of either sign gives negative infinity; a negative number, including negative infinity, gives Single.NaN;
    /// positive infinity gives itself; a not-a-number comes back with its bits unchanged. A subnormal is normalised through
    /// the exact conversion of its integer bit pattern to float32, which is a normal number, with an exponent offset of
    /// minus 149, so no operation is done on a subnormal float. Powers of two give whole numbers exactly and one gives
    /// positive zero.
    /// </remarks>
    let number value =
        let bits = BitConverter.SingleToInt32Bits value

        match Single.IsNaN value with
        | true -> value
        | false ->
            match bits &&& 0x7FFFFFFF with
            | 0 -> Single.NegativeInfinity
            | _ ->
                match bits < 0, bits = 0x7F800000 with
                | true, _ -> Single.NaN
                | false, true -> Single.PositiveInfinity
                | false, false ->
                    let source, offset =
                        match bits >= 0x00800000 with
                        | true -> bits, 0
                        | false -> BitConverter.SingleToInt32Bits(float32 bits), -149

                    let exponent0 = (source >>> 23) - 127 + offset
                    let mantissa = source &&& 0x7FFFFF
                    let adjust = (mantissa + 0x4AFB0D) >>> 23
                    let m = BitConverter.Int32BitsToSingle(mantissa ||| ((127 - adjust) <<< 23))
                    let f = m - 1.0f
                    let exponent = exponent0 + adjust
                    float32 exponent + f * reduced id f

    /// <summary>
    /// The binary logarithm of four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The same reduction in integer lanes and the same polynomial, with the general path computed in every lane and the
    /// special lanes selected in the scalar form's order: a not-a-number keeps its input bits, zero gives negative
    /// infinity, a negative number gives Single.NaN, positive infinity gives itself, and any other lane gives the computed
    /// value. The result is bit for bit the scalar form's.
    /// </remarks>
    let lanes values =
        let isZero = Vector128.Equals(values, Vector128<float32>.Zero)
        let bits = values.AsInt32()
        let isNumber = Vector128.Equals(values, values)
        let isNegative = Vector128.LessThan(bits, Vector128<int>.Zero).AsSingle()
        let isInfinity = Vector128.Equals(bits, Vector128.Create 0x7F800000).AsSingle()
        let isNormal = Vector128.GreaterThanOrEqual(bits, Vector128.Create 0x00800000)
        let subnormalSource = Vector128.ConvertToSingle(bits).AsInt32()
        let source = Vector128.ConditionalSelect(isNormal, bits, subnormalSource)
        let offset = Vector128.ConditionalSelect(isNormal, Vector128<int>.Zero, Vector128.Create -149)
        let exponent0 = Vector128.ShiftRightArithmetic(source, 23) - Vector128.Create 127 + offset
        let mantissa = source &&& Vector128.Create 0x7FFFFF
        let adjust = Vector128.ShiftRightArithmetic(mantissa + Vector128.Create 0x4AFB0D, 23)
        let m = (mantissa ||| Vector128.ShiftLeft(Vector128.Create 127 - adjust, 23)).AsSingle()
        let f = m - Vector128.Create 1.0f
        let exponent = exponent0 + adjust
        let computed = Vector128.ConvertToSingle(exponent) + f * reduced inLanes f
        let infinite = Vector128.ConditionalSelect(isInfinity, Vector128.Create Single.PositiveInfinity, computed)
        let negative = Vector128.ConditionalSelect(isNegative, Vector128.Create Single.NaN, infinite)
        let zero = Vector128.ConditionalSelect(isZero, Vector128.Create Single.NegativeInfinity, negative)
        Vector128.ConditionalSelect(isNumber, zero, values)

    /// <summary>
    /// The binary logarithm as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type Body =
        | Body

        interface IMapBody with
            /// <summary>The kernel on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The result.</returns>
            member _.Number value = number value
            /// <summary>The kernel on four lanes.</summary>
            /// <param name="values">The numbers.</param>
            /// <returns>The results.</returns>
            member _.Lanes values = lanes values
