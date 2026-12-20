module Fonia.Primitives.Tests.ExactSupport

open System
open System.Numerics

/// <summary>
/// A fraction of unbounded integers, the denominator positive.
/// </summary>
type Fraction =
    {
        /// The numerator.
        Numerator: bigint
        /// The positive denominator.
        Denominator: bigint
    }

let period = BigInteger.Pow(2I, 32)

/// <summary>
/// A double as the exact whole number over a positive power of two it stands for.
/// </summary>
/// <param name="value">A finite double.</param>
/// <returns>The numerator and the denominator, a power of two.</returns>
let exactFraction value =
    let bits = BitConverter.DoubleToInt64Bits value
    let exponentField = int ((bits >>> 52) &&& 0x7FFL)
    let fraction = bits &&& 0xFFFFFFFFFFFFFL
    let mantissa, exponent = if exponentField = 0 then fraction, -1074 else (fraction ||| (1L <<< 52)), exponentField - 1075
    let signed = if bits < 0L then -(bigint mantissa) else bigint mantissa

    match exponent >= 0 with
    | true -> signed * BigInteger.Pow(2I, exponent), 1I
    | false -> signed, BigInteger.Pow(2I, -exponent)

/// <summary>
/// The whole number nearest to a fraction, a tie going to the even one, by hand on unbounded integers.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The positive denominator.</param>
/// <returns>The rounded whole number.</returns>
let nearestEven numerator denominator =
    let magnitude = BigInteger.Abs numerator
    let whole, remainder = BigInteger.DivRem(magnitude, denominator)
    let doubled = remainder * 2I

    let rounded =
        match BigInteger.Compare(doubled, denominator) with
        | 0 -> if whole.IsEven then whole else whole + 1I
        | 1 -> whole + 1I
        | _ -> whole

    if numerator.Sign < 0 then -rounded else rounded

/// <summary>
/// A whole number modulo 2 to the power 32, never negative.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The residue.</returns>
let modulo32 value = uint32 (((value % period) + period) % period)


/// <summary>
/// The exact value of a double as a fraction.
/// </summary>
/// <param name="value">A finite double.</param>
/// <returns>The fraction.</returns>
let fractionOf value =
    let numerator, denominator = exactFraction value
    { Numerator = numerator; Denominator = denominator }

/// <summary>
/// A whole number as a fraction.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The fraction.</returns>
let inline wholeOf value = { Numerator = bigint (int64 value); Denominator = 1I }

/// <summary>
/// The sum of two fractions.
/// </summary>
/// <param name="first">The first.</param>
/// <param name="second">The second.</param>
/// <returns>The sum, not reduced.</returns>
let plus first second =
    { Numerator = first.Numerator * second.Denominator + second.Numerator * first.Denominator
      Denominator = first.Denominator * second.Denominator }

/// <summary>
/// The difference of two fractions.
/// </summary>
/// <param name="first">The first.</param>
/// <param name="second">The second.</param>
/// <returns>The first less the second, not reduced.</returns>
let minus first second =
    { Numerator = first.Numerator * second.Denominator - second.Numerator * first.Denominator
      Denominator = first.Denominator * second.Denominator }

/// <summary>
/// The product of two fractions.
/// </summary>
/// <param name="first">The first.</param>
/// <param name="second">The second.</param>
/// <returns>The product, not reduced.</returns>
let times first second =
    { Numerator = first.Numerator * second.Numerator
      Denominator = first.Denominator * second.Denominator }

/// <summary>
/// The quotient of two fractions, the second not zero.
/// </summary>
/// <param name="first">The first.</param>
/// <param name="second">The second.</param>
/// <returns>The quotient with a positive denominator.</returns>
let over first second =
    let numerator, denominator = first.Numerator * second.Denominator, first.Denominator * second.Numerator

    match denominator.Sign < 0 with
    | true -> { Numerator = -numerator; Denominator = -denominator }
    | false -> { Numerator = numerator; Denominator = denominator }

/// <summary>
/// Whether a double is within a bound of an exact fraction, all compared exactly.
/// </summary>
/// <param name="exact">The exact value.</param>
/// <param name="bound">The largest distance allowed, a finite double.</param>
/// <param name="actual">The double under test.</param>
/// <returns>True when the distance is not above the bound.</returns>
let within exact bound actual =
    let value = fractionOf actual
    let limit = fractionOf bound
    let difference = BigInteger.Abs(value.Numerator * exact.Denominator - exact.Numerator * value.Denominator)
    difference * limit.Denominator <= limit.Numerator * value.Denominator * exact.Denominator
