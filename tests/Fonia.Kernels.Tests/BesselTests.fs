module Fonia.Kernels.Tests.BesselTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Kernels.Tests.TableSupport

let private tableRows = rowsOf "numerics/bessel-j" 52

let private tableArguments = tableRows |> Array.map Array.head

/// <summary>
/// The values of the orders 0 to a highest order, or a failed test.
/// </summary>
/// <param name="argument">The argument.</param>
/// <param name="highest">The highest order.</param>
/// <returns>The values.</returns>
let private valuesOf argument highest =
    match Bessel.firstKind argument highest with
    | Ok(Bessel.Orders values) -> values
    | Error error -> failwithf "J of %g to order %d was refused with %A" argument highest error

/// <summary>
/// The values of the orders 0 to a highest order by the ascending series, or a failed test.
/// </summary>
/// <param name="argument">The argument.</param>
/// <param name="highest">The highest order.</param>
/// <returns>The values.</returns>
let private seriesOf argument highest =
    match Bessel.byAscendingSeries argument highest with
    | Ok(Bessel.Orders values) -> values
    | Error error -> failwithf "the series of %g to order %d was refused with %A" argument highest error

/// <summary>
/// The tolerance on one stored value: the sweep's relative bound of 128 u, and, where the order is below the argument and the
/// function oscillates through zeros, the same bound in absolute terms, since a relative bound means nothing near a
/// zero.
/// </summary>
/// <param name="argument">The argument.</param>
/// <param name="order">The order.</param>
/// <param name="expected">The stored value.</param>
/// <returns>The greatest difference allowed.</returns>
let private tableTolerance argument order expected =
    let nearZeros =
        match float order < argument with
        | true -> sweepBound
        | false -> 0.0

    sweepBound * abs expected + nearZeros

let private arguments = argumentsWith tableArguments

/// <summary>
/// Every stored value of orders 0 to 50 at every stored argument, among them the first five zeros of the order 0 and
/// the double just below 30, is within the sweep's bound.
/// </summary>
/// <remarks>
/// The bound is a random-walk model: a step of the sweep (a division, a multiplication, a subtraction) adds a
/// relative error of at most u (2 to the power -53), of either sign and independent of the others; over the at most
/// 300 steps of a sweep their sum has a standard deviation below sqrt(3 * 300) u / sqrt(3), about 17 u, and six
/// standard deviations are 100 u, taken as 128 u of the stored value (the worst case, all errors of one sign, would be
/// 900 u; the tests do not claim it). Below the argument, where the function oscillates through zeros, the same 128 u
/// absolute besides, since near a zero of J(n) the error follows the size of the operands, not of the result. The
/// series path (arguments up to 1) has 2n roundings in its running power and about 20 in its sum, below the same bound.
/// </remarks>
[<Fact>]
let ``every stored value of the first kind is matched within the sweep's bound`` () =
    for row in tableRows do
        let argument = row[0]
        let values = valuesOf argument 50

        for order in 0..50 do
            let expected = row[1 + order]
            near $"J({order}) at {argument}" (tableTolerance argument order expected) expected values[order]

/// <summary>
/// The argument zero gives one and then exact zeros, at every order.
/// </summary>
[<Fact>]
let ``the argument zero gives one and exact zeros`` () =
    same (1.0 :: List.replicate 150 0.0) (valuesOf 0.0 150)
    same (1.0 :: List.replicate 150 0.0) (valuesOf -0.0 150)

/// <summary>
/// The first zeros of the order 0, stored as the nearest doubles, give an order 0 below the absolute bound.
/// </summary>
[<Fact>]
let ``the order 0 vanishes at its first five zeros within the absolute bound`` () =
    let zeros = [ 2.404825557695773; 5.520078110286311; 8.653727912911012; 11.791534439014281; 14.930917708487787 ]

    for zero in zeros do
        near $"J(0) at {zero}" sweepBound 0.0 (List.head (valuesOf zero 0))

/// <summary>
/// The highest argument and the highest order are accepted, and one more of either is a typed error.
/// </summary>
[<Fact>]
let ``the edges of the domain are accepted and beyond them a typed error is returned`` () =
    let below = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits 30.0 - 1L)
    let above = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits 30.0 + 1L)
    same 151 (List.length (valuesOf 30.0 150))
    same 151 (List.length (valuesOf -30.0 150))
    same 1 (List.length (valuesOf below 0))
    same (Error(ArgumentBeyondDomain above)) (Bessel.firstKind above 0 |> Result.map ignore)
    same (Error(ArgumentBeyondDomain -31.0)) (Bessel.firstKind -31.0 3 |> Result.map ignore)
    same (Error ArgumentNotFinite) (Bessel.firstKind Double.NaN 3 |> Result.map ignore)
    same (Error ArgumentNotFinite) (Bessel.firstKind Double.PositiveInfinity 3 |> Result.map ignore)
    same (Error ArgumentNotFinite) (Bessel.firstKind Double.NegativeInfinity 3 |> Result.map ignore)
    same (Error(OrderNegative -1)) (Bessel.firstKind 1.0 -1 |> Result.map ignore)
    same (Error(OrderBeyondDomain 151)) (Bessel.firstKind 1.0 151 |> Result.map ignore)
    same (Error(OrderBeyondDomain 151)) (Bessel.byAscendingSeries 1.0 151 |> Result.map ignore)

/// <summary>
/// The value holds its argument and its highest order, and gives one order or nothing.
/// </summary>
[<Fact>]
let ``the orders give back their argument, their highest order and one value or nothing`` () =
    match Bessel.firstKind 2.5 4 with
    | Error error -> failwithf "refused with %A" error
    | Ok orders ->
        same 2.5 (Bessel.argument orders)
        same 4 (Bessel.highestOrder orders)
        same (ValueSome(List.item 3 (valuesOf 2.5 4))) (Bessel.order 3 orders)
        same ValueNone (Bessel.order 5 orders)
        same ValueNone (Bessel.order -1 orders)

/// <summary>
/// Whether the sum identity J0 + 2 (J2 + J4 + ...) = 1 holds at an argument, over the orders 0 to 150.
/// </summary>
/// <param name="argument">The argument.</param>
/// <returns>True when the sum is within the identity bound of 1.</returns>
/// <remarks>
/// The bound: 151 values of relative error up to 128 u and a sum of at most 151 roundings, over a total magnitude of
/// at most the square root of 151 (Cauchy-Schwarz with the identity on the squares), twice over for the weight 2:
/// 2 * 12.3 * 128 u + 151 * 12.3 u, about 5000 u, taken as 2 to the power 13 u.
/// </remarks>
let private sumIdentityHolds argument =
    let values = valuesOf argument 150

    let evens =
        values
        |> List.indexed
        |> List.filter (fun (order, _) -> order > 0 && order % 2 = 0)
        |> List.map snd
        |> List.rev
        |> List.sum

    abs (values[0] + 2.0 * evens - 1.0) <= identityBound

/// <summary>
/// Whether the identity on the squares J0^2 + 2 (J1^2 + J2^2 + ...) = 1 holds at an argument; the normalisation does
/// not enforce it.
/// </summary>
/// <param name="argument">The argument.</param>
/// <returns>True when the sum is within the squares bound of 1.</returns>
/// <remarks>
/// The relative error of each value is up to 128 u, twice that on its square, and the squares sum to at most 1, so
/// 256 u; with 151 additions, 410 u, taken as 2 to the power 9 u.
/// </remarks>
let private squaresIdentityHolds argument =
    let values = valuesOf argument 150
    let rest = values |> List.tail |> List.map (fun value -> value * value) |> List.rev |> List.sum
    abs (values[0] * values[0] + 2.0 * rest - 1.0) <= squaresBound

/// <summary>
/// The sum identity holds at every stored argument and at random ones.
/// </summary>
[<Property>]
let ``the values satisfy the sum identity at every argument`` () = Prop.forAll arguments sumIdentityHolds

/// <summary>
/// The sum identity holds at every stored argument, the argument zero, the series limit and the highest argument
/// among them.
/// </summary>
[<Fact>]
let ``the values satisfy the sum identity at every stored argument`` () =
    for argument in tableArguments do
        same true (sumIdentityHolds argument)

/// <summary>
/// The identity on the squares holds at every stored argument and at random ones.
/// </summary>
[<Property>]
let ``the squares of the values satisfy the sum identity at every argument`` () =
    Prop.forAll arguments squaresIdentityHolds

/// <summary>
/// The identity on the squares holds at every stored argument.
/// </summary>
[<Fact>]
let ``the squares of the values satisfy the sum identity at every stored argument`` () =
    for argument in tableArguments do
        same true (squaresIdentityHolds argument)

/// <summary>
/// The three-term recurrence J(n-1) + J(n+1) = (2n/x) J(n) holds at every order below 150, to the sweep's bound
/// relative to the three terms.
/// </summary>
/// <remarks>
/// Where the order is below the argument J(n) may be near a zero, and its error follows the neighbours, so the
/// tolerance there is widened by the factor (2n/x + 2) on the neighbours' size. Where a value is subnormal its
/// spacing is 2 to the power -1074, an absolute error of up to 256 of those spacings through the running power, scaled
/// by the same factor.
/// </remarks>
[<Property>]
let ``the values satisfy the three-term recurrence at every argument`` () =
    let positive = Arb.fromGen (Gen.map (fun steps -> float steps / 1.0e6 + 1.0e-3) (Gen.choose (0, 29990000)))

    Prop.forAll positive (fun argument ->
        let values = valuesOf argument 150

        [ 1..149 ]
        |> List.forall (fun order ->
            let below = values[order - 1]
            let above = values[order + 1]
            let middle = values[order]
            let factor = 2.0 * float order / argument

            let widening =
                match float order < argument with
                | true -> (factor + 2.0) * (abs below + abs above + abs middle)
                | false -> 0.0

            let tolerance =
                sweepBound * (abs below + abs above + abs (factor * middle) + widening) + (factor + 2.0) * subnormalSlack
            abs (below + above - factor * middle) <= tolerance))

/// <summary>
/// The same three-term recurrence at every stored argument, including the zeros of the order 0 and the double just
/// below 30, with the edge orders 1 and 149 pinned.
/// </summary>
[<Fact>]
let ``the values satisfy the three-term recurrence at every stored argument`` () =
    for argument in tableArguments |> Array.filter (fun value -> value > 0.0) do
        let values = valuesOf argument 150

        for order in [ 1; 2; 25; 49; 50; 51; 148; 149 ] do
            let below = values[order - 1]
            let above = values[order + 1]
            let middle = values[order]
            let factor = 2.0 * float order / argument

            let widening =
                match float order < argument with
                | true -> (factor + 2.0) * (abs below + abs above + abs middle)
                | false -> 0.0

            let tolerance =
                sweepBound * (abs below + abs above + abs (factor * middle) + widening) + (factor + 2.0) * subnormalSlack
            near $"recurrence at order {order}, argument {argument}" tolerance (factor * middle) (below + above)

/// <summary>
/// A negative argument gives the same magnitudes with the sign (-1)^n, exactly (a zero of either sign is a zero).
/// </summary>
[<Property>]
let ``a negative argument flips the sign of the odd orders and nothing else`` () =
    Prop.forAll arguments (fun argument ->
        let positive = valuesOf argument 60
        let negative = valuesOf -argument 60

        let flipped =
            positive
            |> List.mapi (fun order value ->
                match order % 2 with
                | 1 -> -value
                | _ -> value)

        flipped = negative)

/// <summary>
/// The ascending series, an independent method, agrees with the values of the recurrence at the stored arguments up
/// to 8 and at the edge orders.
/// </summary>
/// <remarks>
/// The series is the cross-check, not the oracle: its terms grow to about I0(x), below e^x, and about 40 of them are
/// added, so it errs by up to 40 u e^x; the tolerance is that plus the sweep's own bound on the recurrence.
/// </remarks>
[<Fact>]
let ``the ascending series agrees with the recurrence at the stored arguments up to 8`` () =
    for argument in tableArguments |> Array.filter (fun value -> value <= 8.0) do
        let byRecurrence = valuesOf argument 50
        let bySeries = seriesOf argument 50

        List.zip byRecurrence bySeries
        |> List.iteri (fun order (fast, slow) ->
            let tolerance = 40.0 * roundoff * Math.Exp argument + sweepBound * abs fast
            near $"series against recurrence at order {order}, argument {argument}" tolerance slow fast)

/// <summary>
/// The two methods meet at the series limit: the values at 1 and at the next double above agree to the bound.
/// </summary>
[<Fact>]
let ``the series and the recurrence agree on either side of the series limit`` () =
    let next = BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits Bessel.seriesLimit + 1L)

    List.zip (valuesOf Bessel.seriesLimit 50) (valuesOf next 50)
    |> List.iteri (fun order (series, recurrence) ->
        near $"limit at order {order}" (2.0 * sweepBound * abs series + 40.0 * roundoff * Math.Exp Bessel.seriesLimit) series recurrence)

/// <summary>
/// A tiny argument gives its leading terms: J0 is 1 less x^2/4 and J1 is x/2 less x^3/16, the first omitted term of
/// each, and J2 lies between zero and x^2.
/// </summary>
[<Fact>]
let ``a tiny argument gives the leading terms of the series`` () =
    for argument in [ 1.0e-300; 1.0e-20; 1.0e-5 ] do
        let values = valuesOf argument 3
        near $"J(0) at {argument}" (argument * argument / 4.0 + roundoff) 1.0 values[0]
        near $"J(1) at {argument}" (argument * argument * argument / 16.0 + 4.0 * roundoff * argument) (argument / 2.0) values[1]
        same true (values[2] >= 0.0 && values[2] <= argument * argument)
