namespace Fonia.Music

open System.Numerics

/// <summary>
/// An exact fraction of whole numbers in lowest terms with a positive denominator, so that equal values are equal fractions.
/// </summary>
/// <remarks>
/// Made by <c>Rational.make</c> or <c>Rational.ofFloat</c> only; the representation is private.
/// </remarks>
[<NoComparison>]
type Rational = private Rational of numerator: BigInteger * denominator: BigInteger

module Rational =

    let zero = Rational(0I, 1I)

    /// <summary>
    /// The numerator and the denominator of a fraction, to match on.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, above zero.</param>
    /// <returns>The two numbers.</returns>
    let (|Fraction|) (Rational(numerator, denominator)) = numerator, denominator

    /// <summary>
    /// A fraction in lowest terms from a numerator and a denominator above zero.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, above zero.</param>
    /// <returns>The fraction.</returns>
    let private reduced numerator denominator =
        let divisor = BigInteger.GreatestCommonDivisor(numerator, denominator)
        Rational(numerator / divisor, denominator / divisor)

    /// <summary>
    /// A fraction of two whole numbers in lowest terms with a positive denominator.
    /// </summary>
    /// <param name="numerator">The numerator.</param>
    /// <param name="denominator">The denominator, not nought.</param>
    /// <returns>The fraction, or nothing when the denominator is nought.</returns>
    /// <example><code>Rational.make 2I 4I</code></example>
    let make numerator denominator =
        match sign denominator with
        | 0 -> None
        | -1 -> Some(reduced -numerator -denominator)
        | _ -> Some(reduced numerator denominator)

    /// <summary>
    /// A fraction equal to a whole number.
    /// </summary>
    /// <param name="value">The whole number.</param>
    /// <returns>The fraction.</returns>
    /// <example><code>Rational.ofInteger 3I</code></example>
    let ofInteger value = Rational(value, 1I)

    /// <summary>
    /// The exact fraction of a finite float64, with minus zero taken as zero.
    /// </summary>
    /// <param name="value">The float64.</param>
    /// <returns>The exact fraction, or nothing when the number is not finite.</returns>
    /// <example><code>Rational.ofFloat 0.5</code></example>
    let ofFloat value =
        let bits = System.BitConverter.DoubleToInt64Bits value
        let field = int ((bits >>> 52) &&& 0x7FFL)
        let fraction = bits &&& 0xFFFFFFFFFFFFFL

        let sign =
            match bits < 0L with
            | true -> -1I
            | false -> 1I

        match field with
        | 0x7FF -> None
        | 0 -> Some(reduced (BigInteger fraction * sign) (BigInteger.Pow(2I, 1074)))
        | _ ->
            let significand = BigInteger(fraction ||| 0x10000000000000L) * sign

            match field < 1075 with
            | true -> Some(reduced significand (BigInteger.Pow(2I, 1075 - field)))
            | false -> Some(reduced (significand * BigInteger.Pow(2I, field - 1075)) 1I)

    /// <summary>
    /// The exact sum of two fractions.
    /// </summary>
    /// <param name="firstNumerator">The numerator of the first fraction.</param>
    /// <param name="firstDenominator">The denominator of the first fraction.</param>
    /// <param name="secondNumerator">The numerator of the second fraction.</param>
    /// <param name="secondDenominator">The denominator of the second fraction.</param>
    /// <returns>The sum in lowest terms.</returns>
    /// <example><code>Rational.add (Rational.ofInteger 1I) (Rational.ofInteger 2I)</code></example>
    let add (Rational(firstNumerator, firstDenominator)) (Rational(secondNumerator, secondDenominator)) =
        reduced (firstNumerator * secondDenominator + secondNumerator * firstDenominator) (firstDenominator * secondDenominator)

    /// <summary>
    /// The exact difference of two fractions.
    /// </summary>
    /// <param name="firstNumerator">The numerator of the first fraction.</param>
    /// <param name="firstDenominator">The denominator of the first fraction.</param>
    /// <param name="secondNumerator">The numerator of the second fraction.</param>
    /// <param name="secondDenominator">The denominator of the second fraction.</param>
    /// <returns>The difference in lowest terms.</returns>
    /// <example><code>Rational.subtract (Rational.ofInteger 3I) (Rational.ofInteger 1I)</code></example>
    let subtract (Rational(firstNumerator, firstDenominator)) (Rational(secondNumerator, secondDenominator)) =
        reduced (firstNumerator * secondDenominator - secondNumerator * firstDenominator) (firstDenominator * secondDenominator)

    /// <summary>
    /// The exact product of two fractions.
    /// </summary>
    /// <param name="firstNumerator">The numerator of the first fraction.</param>
    /// <param name="firstDenominator">The denominator of the first fraction.</param>
    /// <param name="secondNumerator">The numerator of the second fraction.</param>
    /// <param name="secondDenominator">The denominator of the second fraction.</param>
    /// <returns>The product in lowest terms.</returns>
    /// <example><code>Rational.multiply (Rational.ofInteger 2I) (Rational.ofInteger 3I)</code></example>
    let multiply (Rational(firstNumerator, firstDenominator)) (Rational(secondNumerator, secondDenominator)) =
        reduced (firstNumerator * secondNumerator) (firstDenominator * secondDenominator)

    /// <summary>
    /// The exact quotient of one fraction by another.
    /// </summary>
    /// <param name="firstNumerator">The numerator of the first fraction.</param>
    /// <param name="firstDenominator">The denominator of the first fraction.</param>
    /// <param name="secondNumerator">The numerator of the second fraction.</param>
    /// <param name="secondDenominator">The denominator of the second fraction.</param>
    /// <returns>The quotient in lowest terms, or nothing when the divisor is nought.</returns>
    /// <example><code>Rational.divide (Rational.ofInteger 1I) (Rational.ofInteger 2I)</code></example>
    let divide (Rational(firstNumerator, firstDenominator)) (Rational(secondNumerator, secondDenominator)) =
        make (firstNumerator * secondDenominator) (firstDenominator * secondNumerator)

    /// <summary>
    /// The order of two fractions as the numbers they are.
    /// </summary>
    /// <param name="firstNumerator">The numerator of the first fraction.</param>
    /// <param name="firstDenominator">The denominator of the first fraction.</param>
    /// <param name="secondNumerator">The numerator of the second fraction.</param>
    /// <param name="secondDenominator">The denominator of the second fraction.</param>
    /// <returns>-1 when the first is below the second, 1 when above, and 0 when equal.</returns>
    /// <example><code>Rational.compare (Rational.ofInteger 1I) (Rational.ofInteger 2I)</code></example>
    let compare (Rational(firstNumerator, firstDenominator)) (Rational(secondNumerator, secondDenominator)) =
        sign (BigInteger.Compare(firstNumerator * secondDenominator, secondNumerator * firstDenominator))

    /// <summary>
    /// The whole number nearest to a fraction, with halves taken to the even whole number.
    /// </summary>
    /// <param name="numerator">The numerator of the fraction.</param>
    /// <param name="denominator">The denominator of the fraction.</param>
    /// <returns>The nearest whole number.</returns>
    /// <remarks>
    /// The rule R0 of docs/spec/phase-conversions.md, taken of the exact value. The floor is found from the remainder made
    /// not negative, so both signs are treated alike.
    /// </remarks>
    /// <example><code>Rational.make 5I 2I |> Option.map Rational.nearestEven</code></example>
    let nearestEven (Rational(numerator, denominator)) =
        let remainder = (numerator % denominator + denominator) % denominator
        let floor = (numerator - remainder) / denominator

        match sign (BigInteger.Compare(remainder * 2I, denominator)), floor.IsEven with
        | -1, _ -> floor
        | 1, _ -> floor + 1I
        | _, true -> floor
        | _, false -> floor + 1I
