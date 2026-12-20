namespace Fonia.Kernels

open System.Runtime.Intrinsics

/// <summary>
/// The coefficients of a polynomial of the odd powers 1, 3, 5 and 7, in one number type: the plain number or a vector of lanes.
/// </summary>
type OddDegreeSeven<'v> =
    {
        /// The coefficient of x.
        Odd1: 'v
        /// The coefficient of x cubed.
        Odd3: 'v
        /// The coefficient of x to the fifth.
        Odd5: 'v
        /// The coefficient of x to the seventh.
        Odd7: 'v
    }

/// <summary>
/// The coefficients of a polynomial of the even powers 0, 2, 4, 6 and 8, in one number type.
/// </summary>
type EvenDegreeEight<'v> =
    {
        /// The constant coefficient.
        Even0: 'v
        /// The coefficient of x squared.
        Even2: 'v
        /// The coefficient of x to the fourth.
        Even4: 'v
        /// The coefficient of x to the sixth.
        Even6: 'v
        /// The coefficient of x to the eighth.
        Even8: 'v
    }

/// <summary>
/// The coefficients of a polynomial of every power from 0 to 7, in one number type.
/// </summary>
type PlainDegreeSeven<'v> =
    {
        /// The constant coefficient.
        Plain0: 'v
        /// The coefficient of x.
        Plain1: 'v
        /// The coefficient of x squared.
        Plain2: 'v
        /// The coefficient of x cubed.
        Plain3: 'v
        /// The coefficient of x to the fourth.
        Plain4: 'v
        /// The coefficient of x to the fifth.
        Plain5: 'v
        /// The coefficient of x to the sixth.
        Plain6: 'v
        /// The coefficient of x to the seventh.
        Plain7: 'v
    }

module OddDegreeSeven =

    /// <summary>
    /// Gives every coefficient to a function, for the lanes of a vector made from the numbers.
    /// </summary>
    /// <param name="convert">The function applied to each coefficient.</param>
    /// <param name="coefficients">The coefficients.</param>
    /// <returns>The converted coefficients.</returns>
    let map convert coefficients =
        { Odd1 = convert coefficients.Odd1
          Odd3 = convert coefficients.Odd3
          Odd5 = convert coefficients.Odd5
          Odd7 = convert coefficients.Odd7 }

module EvenDegreeEight =

    /// <summary>
    /// Gives every coefficient to a function, for the lanes of a vector made from the numbers.
    /// </summary>
    /// <param name="convert">The function applied to each coefficient.</param>
    /// <param name="coefficients">The coefficients.</param>
    /// <returns>The converted coefficients.</returns>
    let map convert coefficients =
        { Even0 = convert coefficients.Even0
          Even2 = convert coefficients.Even2
          Even4 = convert coefficients.Even4
          Even6 = convert coefficients.Even6
          Even8 = convert coefficients.Even8 }

module PlainDegreeSeven =

    /// <summary>
    /// Gives every coefficient to a function, for the lanes of a vector made from the numbers.
    /// </summary>
    /// <param name="convert">The function applied to each coefficient.</param>
    /// <param name="coefficients">The coefficients.</param>
    /// <returns>The converted coefficients.</returns>
    let map convert coefficients =
        { Plain0 = convert coefficients.Plain0
          Plain1 = convert coefficients.Plain1
          Plain2 = convert coefficients.Plain2
          Plain3 = convert coefficients.Plain3
          Plain4 = convert coefficients.Plain4
          Plain5 = convert coefficients.Plain5
          Plain6 = convert coefficients.Plain6
          Plain7 = convert coefficients.Plain7 }

module Horner =

    /// <summary>
    /// Evaluates an odd polynomial of degree seven in Horner's scheme in x squared, in the order of the coefficient tool.
    /// </summary>
    /// <param name="coefficients">The coefficients, in the same number type as x.</param>
    /// <param name="x">The argument.</param>
    /// <returns>x * (c1 + x2 * (c3 + x2 * (c5 + x2 * c7))) with x2 = x * x, each operation rounded on its own.</returns>
    let inline odd coefficients x =
        let square = x * x
        let power5 = coefficients.Odd7 * square + coefficients.Odd5
        let power3 = power5 * square + coefficients.Odd3
        let power1 = power3 * square + coefficients.Odd1
        x * power1

    /// <summary>
    /// Evaluates an even polynomial of degree eight in Horner's scheme in x squared, in the order of the coefficient tool.
    /// </summary>
    /// <param name="coefficients">The coefficients, in the same number type as x.</param>
    /// <param name="x">The argument.</param>
    /// <returns>c0 + x2 * (c2 + x2 * (c4 + x2 * (c6 + x2 * c8))) with x2 = x * x, each operation rounded on its own.</returns>
    let inline even coefficients x =
        let square = x * x
        let power6 = coefficients.Even8 * square + coefficients.Even6
        let power4 = power6 * square + coefficients.Even4
        let power2 = power4 * square + coefficients.Even2
        power2 * square + coefficients.Even0

    /// <summary>
    /// Evaluates a polynomial of degree seven in Horner's scheme in x, in the order of the coefficient tool.
    /// </summary>
    /// <param name="coefficients">The coefficients, in the same number type as x.</param>
    /// <param name="x">The argument.</param>
    /// <returns>c0 + x * (c1 + x * (c2 + ... + x * c7)), each operation rounded on its own.</returns>
    let inline plain coefficients x =
        let power6 = coefficients.Plain7 * x + coefficients.Plain6
        let power5 = power6 * x + coefficients.Plain5
        let power4 = power5 * x + coefficients.Plain4
        let power3 = power4 * x + coefficients.Plain3
        let power2 = power3 * x + coefficients.Plain2
        let power1 = power2 * x + coefficients.Plain1
        power1 * x + coefficients.Plain0

/// <summary>
/// An odd polynomial of degree seven as a body applied to a block: its coefficients as numbers and as lanes.
/// </summary>
[<Struct>]
type OddBody =
    {
        /// The coefficients for one number.
        OddNumbers: OddDegreeSeven<float32>
        /// The same coefficients in every lane of a vector.
        OddLanes: OddDegreeSeven<Vector128<float32>>
    }

    interface IMapBody with
        /// <summary>The polynomial at one number.</summary>
        /// <param name="value">The argument.</param>
        /// <returns>The value.</returns>
        member body.Number value = Horner.odd body.OddNumbers value
        /// <summary>The polynomial at four numbers.</summary>
        /// <param name="values">The arguments.</param>
        /// <returns>The values.</returns>
        member body.Lanes values = Horner.odd body.OddLanes values

/// <summary>
/// An even polynomial of degree eight as a body applied to a block: its coefficients as numbers and as lanes.
/// </summary>
[<Struct>]
type EvenBody =
    {
        /// The coefficients for one number.
        EvenNumbers: EvenDegreeEight<float32>
        /// The same coefficients in every lane of a vector.
        EvenLanes: EvenDegreeEight<Vector128<float32>>
    }

    interface IMapBody with
        /// <summary>The polynomial at one number.</summary>
        /// <param name="value">The argument.</param>
        /// <returns>The value.</returns>
        member body.Number value = Horner.even body.EvenNumbers value
        /// <summary>The polynomial at four numbers.</summary>
        /// <param name="values">The arguments.</param>
        /// <returns>The values.</returns>
        member body.Lanes values = Horner.even body.EvenLanes values

module OddBody =

    /// <summary>
    /// Makes the body of an odd polynomial from its coefficients as numbers.
    /// </summary>
    /// <param name="coefficients">The coefficients.</param>
    /// <returns>The body, with the same coefficients in every lane.</returns>
    let create coefficients =
        { OddNumbers = coefficients
          OddLanes = coefficients |> OddDegreeSeven.map (fun value -> Vector128.Create<float32>(value)) }

module EvenBody =

    /// <summary>
    /// Makes the body of an even polynomial from its coefficients as numbers.
    /// </summary>
    /// <param name="coefficients">The coefficients.</param>
    /// <returns>The body, with the same coefficients in every lane.</returns>
    let create coefficients =
        { EvenNumbers = coefficients
          EvenLanes = coefficients |> EvenDegreeEight.map (fun value -> Vector128.Create<float32>(value)) }
