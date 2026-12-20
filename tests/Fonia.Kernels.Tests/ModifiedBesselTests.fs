module Fonia.Kernels.Tests.ModifiedBesselTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Kernels.Tests.TableSupport

let private tableRows = rowsOf "numerics/bessel-i-scaled" 52

let private tableArguments = tableRows |> Array.map Array.head

let private arguments = argumentsWith tableArguments

let private crossCheckBound = 512.0 * roundoff

/// <summary>
/// The scaled values of the orders 0 to a highest order, or a failed test.
/// </summary>
/// <param name="argument">The argument.</param>
/// <param name="highest">The highest order.</param>
/// <returns>The values.</returns>
let private valuesOf argument highest =
    match ModifiedBessel.scaledFirstKind argument highest with
    | Ok(ModifiedBessel.ScaledOrders values) -> values
    | Error error -> failwithf "scaled I of %g to order %d was refused with %A" argument highest error

/// <summary>
/// The scaled values of the orders 0 to a highest order by the ascending series, or a failed test.
/// </summary>
/// <param name="argument">The argument.</param>
/// <param name="highest">The highest order.</param>
/// <returns>The values.</returns>
let private seriesOf argument highest =
    match ModifiedBessel.byAscendingSeries argument highest with
    | Ok(ModifiedBessel.ScaledOrders values) -> values
    | Error error -> failwithf "the series of %g to order %d was refused with %A" argument highest error

/// <summary>
/// Every stored scaled value of orders 0 to 50 at every stored argument is within the sweep's relative bound.
/// </summary>
/// <remarks>
/// The values are positive and cancellation-free, so no absolute floor is needed: the bound is 128 u relative, from the
/// random-walk model of the ordinary kind's test (at most 300 steps, each adding at most u of either sign, six
/// standard deviations, 100 u, taken as 128 u).
/// </remarks>
[<Fact>]
let ``every stored scaled value is matched within the sweep's relative bound`` () =
    for row in tableRows do
        let argument = row[0]
        let values = valuesOf argument 50

        for order in 0..50 do
            let expected = row[1 + order]
            near $"scaled I({order}) at {argument}" (sweepBound * abs expected) expected values[order]

/// <summary>
/// The argument zero gives one and then exact zeros, at every order.
/// </summary>
[<Fact>]
let ``the argument zero gives one and exact zeros`` () =
    same (1.0 :: List.replicate 150 0.0) (valuesOf 0.0 150)
    same (1.0 :: List.replicate 150 0.0) (valuesOf -0.0 150)

/// <summary>
/// The edges of the domain: the highest argument and order are accepted and one more of either is a typed error.
/// </summary>
[<Fact>]
let ``the edges of the domain are accepted and beyond them a typed error is returned`` () =
    let below = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits 30.0 - 1L)
    let above = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits 30.0 + 1L)
    same 151 (List.length (valuesOf 30.0 150))
    same 1 (List.length (valuesOf below 0))
    same (Error(ArgumentBeyondDomain above)) (ModifiedBessel.scaledFirstKind above 0 |> Result.map ignore)
    same (Error(ArgumentBeyondDomain -31.0)) (ModifiedBessel.scaledFirstKind -31.0 3 |> Result.map ignore)
    same (Error ArgumentNotFinite) (ModifiedBessel.scaledFirstKind Double.NaN 3 |> Result.map ignore)
    same (Error ArgumentNotFinite) (ModifiedBessel.scaledFirstKind Double.PositiveInfinity 3 |> Result.map ignore)
    same (Error(OrderNegative -1)) (ModifiedBessel.scaledFirstKind 1.0 -1 |> Result.map ignore)
    same (Error(OrderBeyondDomain 151)) (ModifiedBessel.scaledFirstKind 1.0 151 |> Result.map ignore)
    same (Error(OrderBeyondDomain 151)) (ModifiedBessel.byAscendingSeries 1.0 151 |> Result.map ignore)

/// <summary>
/// The value holds its argument and its highest order, and gives one order or nothing.
/// </summary>
[<Fact>]
let ``the orders give back their argument, their highest order and one value or nothing`` () =
    match ModifiedBessel.scaledFirstKind 2.5 4 with
    | Error error -> failwithf "refused with %A" error
    | Ok orders ->
        same 2.5 (ModifiedBessel.argument orders)
        same 4 (ModifiedBessel.highestOrder orders)
        same (ValueSome(List.item 3 (valuesOf 2.5 4))) (ModifiedBessel.order 3 orders)
        same ValueNone (ModifiedBessel.order 5 orders)
        same ValueNone (ModifiedBessel.order -1 orders)

/// <summary>
/// Whether the sum identity e^-x (I0 + 2 (I1 + I2 + ...)) = 1 holds at an argument, over the orders 0 to 150.
/// </summary>
/// <param name="argument">The argument.</param>
/// <returns>True when the sum is within 512 u of 1.</returns>
/// <remarks>
/// The terms are positive and sum to 1, so their relative errors of up to 128 u move the sum by at most 128 u, and 151
/// additions of positive numbers add at most 151 u: 280 u, taken as 2 to the power 9 u.
/// </remarks>
let private sumIdentityHolds argument =
    let values = valuesOf argument 150
    let rest = values |> List.tail |> List.rev |> List.sum
    abs (values[0] + 2.0 * rest - 1.0) <= squaresBound

/// <summary>
/// The sum identity holds at every stored argument and at random ones.
/// </summary>
[<Property>]
let ``the values satisfy the sum identity at every argument`` () = Prop.forAll arguments sumIdentityHolds

/// <summary>
/// The sum identity holds at every stored argument, zero, the series limit and the highest argument among them.
/// </summary>
[<Fact>]
let ``the values satisfy the sum identity at every stored argument`` () =
    for argument in tableArguments do
        same true (sumIdentityHolds argument)

/// <summary>
/// Whether the recurrence I(n-1) - I(n+1) = (2n/x) I(n) holds at one order and argument, to the sweep's bound relative
/// to the three terms.
/// </summary>
/// <param name="values">The scaled values of the orders 0 to 150 at the argument.</param>
/// <param name="argument">The argument, above zero.</param>
/// <param name="order">The order, from 1 to 149.</param>
/// <returns>True when the residual is within the tolerance.</returns>
/// <remarks>
/// The values are positive and each has a relative error of up to 128 u, so the residual is within 128 u of the sum of
/// the three terms; where a value is subnormal its spacing is 2 to the power -1074, an absolute error of up to 256 of
/// those spacings, scaled by 2n/x + 2.
/// </remarks>
let private recurrenceHolds values argument order =
    let below = List.item (order - 1) values
    let above = List.item (order + 1) values
    let factor = 2.0 * float order / argument
    let middle = factor * List.item order values
    let tolerance = sweepBound * (abs below + abs above + abs middle) + (factor + 2.0) * subnormalSlack
    abs (below - above - middle) <= tolerance

/// <summary>
/// The three-term recurrence holds at every order below 150 at random arguments.
/// </summary>
[<Property>]
let ``the values satisfy the three-term recurrence at every argument`` () =
    let positive = Arb.fromGen (Gen.map (fun steps -> float steps / 1.0e6 + 1.0e-3) (Gen.choose (0, 29990000)))

    Prop.forAll positive (fun argument ->
        let values = valuesOf argument 150
        [ 1..149 ] |> List.forall (recurrenceHolds values argument))

/// <summary>
/// The recurrence holds at every stored argument above zero, with the edge orders 1 and 149 pinned.
/// </summary>
[<Fact>]
let ``the values satisfy the three-term recurrence at every stored argument`` () =
    for argument in tableArguments |> Array.filter (fun value -> value > 0.0) do
        let values = valuesOf argument 150

        for order in [ 1; 2; 25; 49; 50; 51; 148; 149 ] do
            same true (recurrenceHolds values argument order)

/// <summary>
/// A negative argument gives the same magnitudes with the sign (-1)^n, exactly (a zero of either sign is a zero).
/// </summary>
[<Property>]
let ``a negative argument flips the sign of the odd orders and nothing else`` () =
    Prop.forAll arguments (fun argument ->
        let flipped =
            valuesOf argument 60
            |> List.mapi (fun order value ->
                match order % 2 with
                | 1 -> -value
                | _ -> value)

        flipped = valuesOf -argument 60)

/// <summary>
/// The ascending series, an independent method, agrees with the recurrence at every stored argument and every stored
/// order.
/// </summary>
/// <remarks>
/// Everything is positive, so the comparison is relative. The series' running power has 2n roundings (100 at order 50),
/// its sum at most about 120 additions of positive terms for the argument 30, the exponential's series as many, and
/// the recurrence its own 128 u: about 470 u, taken as 512 u.
/// </remarks>
[<Fact>]
let ``the ascending series agrees with the recurrence at every stored argument`` () =
    for argument in tableArguments do
        List.zip (valuesOf argument 50) (seriesOf argument 50)
        |> List.iteri (fun order (fast, slow) ->
            near $"series against recurrence at order {order}, argument {argument}" (crossCheckBound * abs fast) slow fast)

/// <summary>
/// The two methods meet at the series limit: the values at 1 and at the next double above agree.
/// </summary>
[<Fact>]
let ``the series and the recurrence agree on either side of the series limit`` () =
    let next = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits Bessel.seriesLimit + 1L)

    List.zip (valuesOf Bessel.seriesLimit 50) (valuesOf next 50)
    |> List.iteri (fun order (series, recurrence) ->
        near $"limit at order {order}" (crossCheckBound * abs series) series recurrence)

/// <summary>
/// A tiny argument gives the leading terms: the scaled I0 is 1 - x to within x^2, and the scaled I1 is x/2 to within
/// x^2.
/// </summary>
/// <remarks>
/// The first omitted terms: e^-x I0(x) = 1 - x + 3 x^2 / 4 - ..., and e^-x I1(x) = x/2 - x^2/2 + ...; both less than
/// x^2 for x below 1, plus four units of rounding.
/// </remarks>
[<Fact>]
let ``a tiny argument gives the leading terms of the series`` () =
    for argument in [ 1.0e-300; 1.0e-20; 1.0e-5 ] do
        let values = valuesOf argument 2
        near $"scaled I(0) at {argument}" (argument * argument + 4.0 * roundoff) (1.0 - argument) values[0]
        near $"scaled I(1) at {argument}" (argument * argument + 4.0 * roundoff * argument) (argument / 2.0) values[1]
        same true (values[2] >= 0.0 && values[2] <= argument * argument)
