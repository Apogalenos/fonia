module Fonia.Music.Tests.RationalTests

open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Music
open Fonia.Music.Tests.Support

/// <summary>
/// A fraction the test knows to be valid.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator, not nought.</param>
/// <returns>The fraction.</returns>
let private fraction numerator denominator =
    match Rational.make (BigInteger(int numerator)) (BigInteger(int denominator)) with
    | Some value -> value
    | None -> failwith "a denominator that is not nought was refused"

/// <summary>
/// A fraction read as its lowest terms.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator.</param>
/// <returns>The numerator and the denominator as 64-bit integers.</returns>
let private termsOf (Rational.Fraction(numerator, denominator)) = int64 numerator, int64 denominator

/// <summary>
/// Fractions are kept in lowest terms with a positive denominator, so that equal values are equal.
/// </summary>
[<Fact>]
let ``a fraction is in lowest terms with a positive denominator`` () =
    same (1L, 2L) (termsOf (fraction 2 4))
    same (-1L, 2L) (termsOf (fraction 1 -2))
    same (1L, 2L) (termsOf (fraction -3 -6))
    same (0L, 1L) (termsOf (fraction 0 -7))
    same (fraction 3 9) (fraction 1 3)
    same None (Rational.make 1I 0I)

/// <summary>
/// The sum of three thirds is one, exactly, where three float64 thirds are not.
/// </summary>
[<Fact>]
let ``three thirds are exactly one`` () =
    let third = fraction 1 3
    same (Rational.ofInteger 1I) (Rational.add third (Rational.add third third))
    same (1L, 6L) (termsOf (Rational.subtract (fraction 1 2) third))
    same (2L, 9L) (termsOf (Rational.multiply (fraction 1 3) (fraction 2 3)))
    same (Some(fraction 9 4)) (Rational.divide (fraction 3 2) (fraction 2 3))
    same None (Rational.divide (fraction 3 2) (Rational.ofInteger 0I))

/// <summary>
/// A float64 is the exact fraction it is: a tenth is not a tenth but 3602879701896397 over 2^55; halves, and large and small
/// powers of two are exact; a number that is not finite has no fraction.
/// </summary>
[<Fact>]
let ``a float64 is taken as the exact fraction it is`` () =
    same (Some(3602879701896397L, 36028797018963968L)) (Rational.ofFloat 0.1 |> Option.map termsOf)
    same (Some(1L, 2L)) (Rational.ofFloat 0.5 |> Option.map termsOf)
    same (Some(-5L, 4L)) (Rational.ofFloat -1.25 |> Option.map termsOf)
    same (Some(0L, 1L)) (Rational.ofFloat 0.0 |> Option.map termsOf)
    same (Some(0L, 1L)) (Rational.ofFloat -0.0 |> Option.map termsOf)
    same (Some(124L, 1L)) (Rational.ofFloat 124.0 |> Option.map termsOf)
    same None (Rational.ofFloat nan)
    same None (Rational.ofFloat infinity)
    same None (Rational.ofFloat -infinity)
    same (Some(BigInteger.Pow(2I, 1023), 1I)) (Rational.ofFloat (System.Math.Pow(2.0, 1023.0)) |> Option.map (fun (Rational.Fraction(n, d)) -> n, d))
    same (Some(1I, BigInteger.Pow(2I, 1074))) (Rational.ofFloat System.Double.Epsilon |> Option.map (fun (Rational.Fraction(n, d)) -> n, d))

/// <summary>
/// The nearest whole number of a fraction, halves to the even one, as R0 says: all the halves by hand, both signs.
/// </summary>
[<Fact>]
let ``the nearest whole number takes halves to the even one`` () =
    for (numerator, denominator), expected in
        [ (1, 2), 0L
          (3, 2), 2L
          (5, 2), 2L
          (7, 2), 4L
          (-1, 2), 0L
          (-3, 2), -2L
          (-5, 2), -2L
          (7, 3), 2L
          (8, 3), 3L
          (-7, 3), -2L
          (-8, 3), -3L
          (1, 3), 0L
          (2, 3), 1L
          (4, 1), 4L
          (0, 1), 0L
          (9, 4), 2L
          (11, 4), 3L ] do
        same (numerator, denominator, expected) (numerator, denominator, int64 (Rational.nearestEven (fraction numerator denominator)))

/// <summary>
/// The order of fractions is that of the numbers, not of the terms.
/// </summary>
[<Fact>]
let ``fractions compare as the numbers they are`` () =
    same -1 (Rational.compare (fraction 1 3) (fraction 1 2))
    same 1 (Rational.compare (fraction 2 3) (fraction 1 2))
    same 0 (Rational.compare (fraction 2 6) (fraction 1 3))
    same -1 (Rational.compare (fraction -1 2) (fraction -1 3))
    same -1 (Rational.compare (fraction -1 2) (fraction 1 1000))

/// <summary>
/// The laws of exact arithmetic, over generated fractions: addition is commutative and associative, multiplication
/// distributes over it, and a quotient times its divisor is the dividend.
/// </summary>
[<Property>]
let ``exact arithmetic obeys the laws of a field`` () =
    let parts = Gen.choose (-1000, 1000) |> Gen.zip (Gen.choose (1, 1000))
    let triples = Gen.zip3 parts parts parts

    Prop.forAll (Arb.fromGen triples) (fun ((db, nb), (dc, nc), (dd, nd)) ->
        let a, b, c = fraction nb db, fraction nc dc, fraction nd dd
        let sum = Rational.add a b
        let product = Rational.multiply a (Rational.add b c)

        sum = Rational.add b a
        && Rational.add sum c = Rational.add a (Rational.add b c)
        && product = Rational.add (Rational.multiply a b) (Rational.multiply a c)
        && (Rational.divide a b |> Option.map (Rational.multiply b)) |> Option.forall ((=) a))
