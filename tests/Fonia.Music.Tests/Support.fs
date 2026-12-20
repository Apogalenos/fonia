module Fonia.Music.Tests.Support

open System
open System.Numerics
open System.Text.RegularExpressions
open Xunit

/// <summary>
/// Fails the test when two values differ, saying both.
/// </summary>
/// <param name="expected">The value stated by hand or read from a stored reference.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The lines of a stored reference under the vectors folder.
/// </summary>
/// <param name="name">The file name.</param>
/// <returns>The lines.</returns>
let storedLines name =
    IO.File.ReadAllLines(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name))

/// <summary>
/// A float64 from sixteen hexadecimal digits of its bit pattern.
/// </summary>
/// <param name="text">The digits.</param>
/// <returns>The float64.</returns>
let floatOfBits text =
    BitConverter.UInt64BitsToDouble(Convert.ToUInt64(text, 16))

/// <summary>
/// A finite float64 as a whole number times a power of two, worked out here from its bit pattern.
/// </summary>
/// <param name="value">The float64, finite and not below zero.</param>
/// <returns>The mantissa and the exponent of two.</returns>
let dyadic value =
    let bits = BitConverter.DoubleToInt64Bits value
    let field = int ((bits >>> 52) &&& 0x7FFL)
    let fraction = bits &&& 0xFFFFFFFFFFFFFL

    match field with
    | 0 -> BigInteger fraction, -1074
    | _ -> BigInteger(fraction ||| 0x10000000000000L), field - 1075

/// <summary>
/// A decimal written as one digit, a point, forty-nine digits, an e and a signed exponent, as a numerator over a power of ten.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The numerator and the exponent of ten of the denominator.</returns>
let decimalFraction text =
    let found = Regex.Match(text, @"^(\d)\.(\d+)e([+-]\d+)$")
    let digits = found.Groups[2].Value
    BigInteger.Parse(found.Groups[1].Value + digits), String.length digits - int found.Groups[3].Value

/// <summary>
/// Whether a float64 is within a relative error of 2^-52 + 2^-106 of an exact decimal: the bound of two roundings to nearest
/// each of at most half a unit in the last place, the product (1 + 2^-53)^2 - 1, derived by hand.
/// </summary>
/// <param name="numerator">The numerator of the exact value.</param>
/// <param name="tenth">The exponent of ten of its denominator.</param>
/// <param name="value">The float64, finite and above zero.</param>
/// <returns>True when the error is within the bound.</returns>
let withinTwoRoundings (numerator, tenth) value =
    let mantissa, exponent = dyadic value
    let scale = BigInteger.Pow(10I, tenth)
    let twoPower = BigInteger.Pow(2I, abs exponent)

    let valueOver, exactOver =
        match exponent < 0 with
        | true -> mantissa * scale, numerator * twoPower
        | false -> mantissa * twoPower * scale, numerator

    let difference = BigInteger.Abs(valueOver - exactOver)
    difference * BigInteger.Pow(2I, 106) <= (BigInteger.Pow(2I, 54) + 1I) * exactOver
