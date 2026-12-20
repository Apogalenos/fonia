namespace Fonia.Kernels

open System

/// <summary>
/// The reasons a Bessel function is not computed.
/// </summary>
type BesselError =
    | ArgumentNotFinite
    | ArgumentBeyondDomain of argument: float
    | OrderNegative of order: int
    | OrderBeyondDomain of order: int

/// <summary>
/// Which of the two three-term recurrences a sweep follows: the ordinary kind, J(n-1) + J(n+1) = (2n/x) J(n), or the
/// modified kind, I(n-1) - I(n+1) = (2n/x) I(n).
/// </summary>
type RecurrenceKind =
    | Ordinary
    | Modified

/// <summary>
/// The Bessel functions of the first kind of one argument, for the orders from 0 to a highest order.
/// </summary>
/// <remarks>
/// The representation is private: the one maker is the function that computes it, so the values are always those of
/// consecutive orders from 0 of the argument that is recorded.
/// </remarks>
type BesselOrders =
    private
        {
            /// The argument, as it was given.
            ArgumentOf: float
            /// The values of the orders 0, 1, 2 and so on.
            ValuesOf: float list
        }

module internal AscendingSeries =

    let private stopBelow = BitConverter.Int64BitsToDouble(int64 (1023 - 64) <<< 52)

    /// <summary>
    /// The sign of the square of the half argument in the ratio of two terms.
    /// </summary>
    /// <param name="kind">The kind of the function.</param>
    /// <returns>Minus one for the ordinary kind and one for the modified kind.</returns>
    let private ratioSign kind =
        match kind with
        | Ordinary -> -1.0
        | Modified -> 1.0

    /// <summary>
    /// Adds terms to a series until the next one is both falling and negligible.
    /// </summary>
    /// <param name="sign">The sign of the ratio.</param>
    /// <param name="halfSquared">The square of half the argument.</param>
    /// <param name="order">The order of the function.</param>
    /// <param name="index">The number of the term in hand.</param>
    /// <param name="term">The term in hand.</param>
    /// <param name="total">The sum so far, the term in hand included.</param>
    /// <returns>The sum of the series.</returns>
    [<TailCall>]
    let rec private accumulate sign halfSquared order index term total =
        let divisor = float ((index + 1) * (order + index + 1))
        let next = term * (sign * halfSquared) / divisor

        match divisor > halfSquared && abs next <= stopBelow * abs total with
        | true -> total + next
        | false -> accumulate sign halfSquared order (index + 1) next (total + next)

    /// <summary>
    /// The functions of the orders from 0 to a highest order by the ascending series.
    /// </summary>
    /// <param name="kind">The kind of the function.</param>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <param name="argument">The argument, not negative and finite.</param>
    /// <returns>The values of the orders 0 to the highest order; the modified kind is not scaled.</returns>
    /// <remarks>
    /// The ascending (Maclaurin) series of DLMF 10.2.2 and 10.25.2: the sum over k of (+-x^2/4)^k (x/2)^n / (k! (n+k)!),
    /// the terms produced by the ratio of one term to the next and added in increasing k. The ordinary kind alternates
    /// in sign and loses about e^x of relative accuracy, so it serves for small arguments and as the cross-check of
    /// the recurrence; the modified kind has terms of one sign and loses nothing.
    /// </remarks>
    let orders kind highestOrder argument =
        let half = argument / 2.0
        let leading = List.scan (fun power order -> power * half / float order) 1.0 [ 1..highestOrder ]

        leading
        |> List.mapi (fun order first -> accumulate (ratioSign kind) (half * half) order 0 first first)

module internal MillerRecurrence =

    let private grown = BitConverter.Int64BitsToDouble(int64 (1023 + 500) <<< 52)
    let private shrinkage = BitConverter.Int64BitsToDouble(int64 (1023 - 500) <<< 52)

    /// <summary>
    /// The smallest whole number whose square is at least a given number, by bisection on integers.
    /// </summary>
    /// <param name="low">The lowest candidate.</param>
    /// <param name="high">A number that is certainly enough.</param>
    /// <param name="target">The number to reach.</param>
    /// <returns>The ceiling of the square root.</returns>
    [<TailCall>]
    let rec private ceilingRoot low high target =
        match (low + high) / 2 with
        | _ when low >= high -> low
        | middle when middle * middle >= target -> ceilingRoot low middle target
        | middle -> ceilingRoot (middle + 1) high target

    /// <summary>
    /// The order at which the sweep starts.
    /// </summary>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <param name="argument">The argument, not negative.</param>
    /// <returns>An even order: the larger of the highest order and the argument rounded up, plus 30, plus the ceiling of
    /// the square root of 90 times that larger number.</returns>
    /// <remarks>
    /// The rule is the research note's (section 2.2: m + 30 + 1.5 sqrt(40 m), measured at the double-precision floor
    /// for orders 0 to 50 and arguments up to 30), with the square root taken in whole numbers: 1.5 sqrt(40 m) is
    /// sqrt(90 m). It rests on Miller's argument that the error of a start order N is damped by the ratio of the
    /// wanted solution to the dominant one at N, which falls faster than any power once N exceeds the order and the
    /// argument. The tests measure the margin on the stored tables.
    /// </remarks>
    let startOrder highestOrder argument =
        let reach = max highestOrder (int argument + 1)
        let wanted = reach + 30 + ceilingRoot 0 (90 * reach) (90 * reach)
        wanted + wanted % 2

    /// <summary>
    /// The sign of the older value in the recurrence.
    /// </summary>
    /// <param name="kind">The kind of the function.</param>
    /// <returns>Minus one for the ordinary kind and one for the modified kind.</returns>
    let private olderSign kind =
        match kind with
        | Ordinary -> -1.0
        | Modified -> 1.0

    /// <summary>
    /// The weight of an order in the sum identity.
    /// </summary>
    /// <param name="kind">The kind of the function.</param>
    /// <param name="order">The order.</param>
    /// <returns>1 for order 0; for the ordinary kind 2 for an even order and 0 for an odd one; for the modified kind 2.</returns>
    let private weight kind order =
        match kind, order with
        | _, 0 -> 1.0
        | Ordinary, even when even % 2 = 0 -> 2.0
        | Ordinary, _ -> 0.0
        | Modified, _ -> 2.0

    /// <summary>
    /// Sweeps down from a start order, holding every value.
    /// </summary>
    /// <param name="sign">The sign of the older value.</param>
    /// <param name="argument">The argument, above zero.</param>
    /// <param name="order">The order of the value in hand.</param>
    /// <param name="current">The value in hand.</param>
    /// <param name="older">The value of the order above.</param>
    /// <param name="held">The values of the orders from the one in hand upwards, the one in hand first.</param>
    /// <returns>The values of the orders from 0 upwards, up to a common scale.</returns>
    [<TailCall>]
    let rec private sweep sign argument order current older held =
        match order with
        | 0 -> held
        | _ ->
            let next = float (2 * order) / argument * current + sign * older

            match abs next > grown with
            | false -> sweep sign argument (order - 1) next current (next :: held)
            | true ->
                let shrunk = List.map (fun value -> value * shrinkage) held
                sweep sign argument (order - 1) (next * shrinkage) (current * shrinkage) (next * shrinkage :: shrunk)

    /// <summary>
    /// The functions of the orders from 0 to a highest order by Miller's backward recurrence.
    /// </summary>
    /// <param name="kind">The kind of the function.</param>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <param name="argument">The argument, above zero and not below 2 to the power -500.</param>
    /// <returns>The values of the orders 0 to the highest order; the modified kind scaled by e^-x.</returns>
    /// <remarks>
    /// Miller's backward recurrence: J. C. P. Miller, Bessel functions, Part II, Mathematical Tables vol. X, British
    /// Association, 1952; W. Gautschi, "Computational aspects of three-term recurrence relations", SIAM Review 9
    /// (1967) 24-82. The sweep starts above the highest order wanted with 0 and 1, applies j(k-1) = (2k/x) j(k) +
    /// s j(k+1) down to order 0 (s is -1 for the ordinary kind, +1 for the modified kind), and divides by the sum
    /// identity: J0 + 2 sum J(2k) = 1, or, for the modified kind scaled by e^-x, I0 + 2 sum I(n) = e^x, which gives
    /// e^-x I(n) with no exponential at all. A value that grows past 2 to the power 500 is brought back by exact
    /// multiplication by 2 to the power -500, applied to every value held.
    /// </remarks>
    let orders kind highestOrder argument =
        let held = sweep (olderSign kind) argument (startOrder highestOrder argument) 1.0 0.0 [ 1.0 ]

        let normaliser =
            List.foldBack (fun (order, value) total -> total + weight kind order * value) (List.indexed held) 0.0

        held |> List.truncate (highestOrder + 1) |> List.map (fun value -> value / normaliser)

module Bessel =

    let argumentLimit = 30.0
    let orderLimit = 150
    let seriesLimit = 1.0

    /// <summary>
    /// The values of the orders, for matching in place of an accessor.
    /// </summary>
    /// <param name="orders">The Bessel functions of one argument.</param>
    /// <returns>The values of the orders 0, 1, 2 and so on.</returns>
    let (|Orders|) orders = orders.ValuesOf

    /// <summary>
    /// The argument the values belong to.
    /// </summary>
    /// <param name="orders">The Bessel functions of one argument.</param>
    /// <returns>The argument, as it was given.</returns>
    let argument orders = orders.ArgumentOf

    /// <summary>
    /// The highest order held.
    /// </summary>
    /// <param name="orders">The Bessel functions of one argument.</param>
    /// <returns>The highest order.</returns>
    let highestOrder orders = List.length orders.ValuesOf - 1

    /// <summary>
    /// The value of one order.
    /// </summary>
    /// <param name="order">The order.</param>
    /// <param name="orders">The Bessel functions of one argument.</param>
    /// <returns>The value, or nothing when the order is negative or above the highest held.</returns>
    let order order orders = List.tryItem order orders.ValuesOf |> ValueOption.ofOption

    /// <summary>
    /// Whether an argument and a highest order lie in the domain.
    /// </summary>
    /// <param name="argument">The argument.</param>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <returns>Nothing, or the reason they do not.</returns>
    let internal domainError argument highestOrder =
        match argument, highestOrder with
        | _, wanted when wanted < 0 -> Error(OrderNegative wanted)
        | _, wanted when wanted > orderLimit -> Error(OrderBeyondDomain wanted)
        | value, _ when not (Double.IsFinite value) -> Error ArgumentNotFinite
        | value, _ when abs value > argumentLimit -> Error(ArgumentBeyondDomain value)
        | _ -> Ok()

    /// <summary>
    /// Gives the values of a negative argument from those of its magnitude.
    /// </summary>
    /// <param name="argument">The argument as given.</param>
    /// <param name="values">The values of the magnitude.</param>
    /// <returns>The values, with the odd orders negated when the argument is negative.</returns>
    let internal withParity argument values =
        match argument < 0.0 with
        | false -> values
        | true ->
            values
            |> List.mapi (fun order value ->
                match order % 2 with
                | 1 -> -value
                | _ -> value)

    /// <summary>
    /// Computes the functions by a given method for the magnitude of the argument.
    /// </summary>
    /// <param name="valuesOf">The method: highest order and magnitude to values.</param>
    /// <param name="argument">The argument.</param>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <returns>The functions, or the reason the request is outside the domain.</returns>
    let private produce valuesOf argument highestOrder =
        domainError argument highestOrder
        |> Result.map (fun () ->
            { ArgumentOf = argument
              ValuesOf = valuesOf highestOrder (abs argument) |> withParity argument })

    /// <summary>
    /// The ascending (Maclaurin) series, DLMF 10.2.2, over the whole domain.
    /// </summary>
    /// <param name="argument">The argument, finite, of magnitude up to 30.</param>
    /// <param name="highestOrder">The highest order wanted, 0 to 150.</param>
    /// <returns>The orders 0 to the highest order, or the reason the request is outside the domain.</returns>
    /// <remarks>
    /// Accurate for small arguments; it loses about e^x of relative accuracy beyond them, so it is the cross-check of
    /// the recurrence and the method below the series limit.
    /// </remarks>
    let byAscendingSeries argument highestOrder =
        produce (AscendingSeries.orders Ordinary) argument highestOrder

    /// <summary>
    /// The Bessel functions of the first kind of orders 0 to a highest order.
    /// </summary>
    /// <param name="argument">The argument, finite, of magnitude up to 30.</param>
    /// <param name="highestOrder">The highest order wanted, 0 to 150.</param>
    /// <returns>The orders 0 to the highest order, or the reason the request is outside the domain.</returns>
    /// <remarks>
    /// ADR-0007 rule 7: Miller's backward recurrence, all orders in one pass, normalised by the sum identity, for
    /// magnitudes above 1; the ascending series for 1 and below, where it is as accurate and needs no division by the
    /// argument (the argument zero included). These are control-rate functions in double precision; their values
    /// reach the output as amplitudes, so they follow the kernel rules (only addition, subtraction, multiplication and
    /// division, in a fixed order). The domain is arguments of magnitude up to 30 and orders 0 to 150; outside it the
    /// result is a typed error, never an exception. At the argument zero the values are 1 and then exact zeros; a
    /// negative argument gives J(n)(-x) = (-1)^n J(n)(x).
    /// </remarks>
    let firstKind argument highestOrder =
        produce
            (fun wanted magnitude ->
                match magnitude <= seriesLimit with
                | true -> AscendingSeries.orders Ordinary wanted magnitude
                | false -> MillerRecurrence.orders Ordinary wanted magnitude)
            argument
            highestOrder
