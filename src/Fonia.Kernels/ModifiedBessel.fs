namespace Fonia.Kernels

open System

/// <summary>
/// The modified Bessel functions of the first kind of one argument, scaled by e to the power minus the magnitude of
/// the argument, for the orders from 0 to a highest order.
/// </summary>
/// <remarks>
/// The representation is private: the one maker is the function that computes it, so the values are always those of
/// consecutive orders from 0 of the argument that is recorded.
/// </remarks>
type ScaledOrders =
    private
        {
            /// The argument, as it was given.
            ScaledArgument: float
            /// The scaled values of the orders 0, 1, 2 and so on.
            ScaledValues: float list
        }

module ModifiedBessel =

    let private stopBelow = BitConverter.Int64BitsToDouble(int64 (1023 - 64) <<< 52)

    /// <summary>
    /// The scaled values of the orders, for matching in place of an accessor.
    /// </summary>
    /// <param name="orders">The scaled modified Bessel functions of one argument.</param>
    /// <returns>The values of the orders 0, 1, 2 and so on.</returns>
    let (|ScaledOrders|) orders = orders.ScaledValues

    /// <summary>
    /// The argument the values belong to.
    /// </summary>
    /// <param name="orders">The scaled modified Bessel functions of one argument.</param>
    /// <returns>The argument, as it was given.</returns>
    let argument orders = orders.ScaledArgument

    /// <summary>
    /// The highest order held.
    /// </summary>
    /// <param name="orders">The scaled modified Bessel functions of one argument.</param>
    /// <returns>The highest order.</returns>
    let highestOrder orders = List.length orders.ScaledValues - 1

    /// <summary>
    /// The value of one order.
    /// </summary>
    /// <param name="order">The order.</param>
    /// <param name="orders">The scaled modified Bessel functions of one argument.</param>
    /// <returns>The value, or nothing when the order is negative or above the highest held.</returns>
    let order order orders = List.tryItem order orders.ScaledValues |> ValueOption.ofOption

    /// <summary>
    /// Adds the terms of the Maclaurin series of the exponential until the next one is negligible.
    /// </summary>
    /// <param name="magnitude">The argument, not negative.</param>
    /// <param name="index">The number of the term in hand.</param>
    /// <param name="term">The term in hand.</param>
    /// <param name="total">The sum so far, the term in hand included.</param>
    /// <returns>The sum of the series.</returns>
    [<TailCall>]
    let rec private exponentialSeries magnitude index term total =
        let next = term * magnitude / float (index + 1)

        match float (index + 1) > magnitude && next <= stopBelow * total with
        | true -> total + next
        | false -> exponentialSeries magnitude (index + 1) next (total + next)

    /// <summary>
    /// The scaled functions by the ascending series: the series of the modified function divided by the series of the
    /// exponential, both of terms of one sign.
    /// </summary>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <param name="magnitude">The argument, not negative.</param>
    /// <returns>The scaled values of the orders 0 to the highest order.</returns>
    let private seriesOrders highestOrder magnitude =
        let exponential = exponentialSeries magnitude 0 1.0 1.0

        AscendingSeries.orders Modified highestOrder magnitude
        |> List.map (fun value -> value / exponential)

    /// <summary>
    /// Computes the functions by a given method for the magnitude of the argument.
    /// </summary>
    /// <param name="valuesOf">The method: highest order and magnitude to scaled values.</param>
    /// <param name="argument">The argument.</param>
    /// <param name="highestOrder">The highest order wanted.</param>
    /// <returns>The functions, or the reason the request is outside the domain.</returns>
    let private produce valuesOf argument highestOrder =
        Bessel.domainError argument highestOrder
        |> Result.map (fun () ->
            { ScaledArgument = argument
              ScaledValues = valuesOf highestOrder (abs argument) |> Bessel.withParity argument })

    /// <summary>
    /// The ascending (Maclaurin) series, DLMF 10.25.2, over the whole domain.
    /// </summary>
    /// <param name="argument">The argument, finite, of magnitude up to 30.</param>
    /// <param name="highestOrder">The highest order wanted, 0 to 150.</param>
    /// <returns>The scaled orders 0 to the highest order, or the reason the request is outside the domain.</returns>
    /// <remarks>
    /// All terms have one sign, so nothing cancels; the exponential is the quotient by its own series, so no
    /// exponential function is called. It is the cross-check of the recurrence and the method at and below the series
    /// limit.
    /// </remarks>
    let byAscendingSeries argument highestOrder = produce seriesOrders argument highestOrder

    /// <summary>
    /// The modified Bessel functions of the first kind of orders 0 to a highest order, scaled by e^-|x|.
    /// </summary>
    /// <param name="argument">The argument, finite, of magnitude up to 30.</param>
    /// <param name="highestOrder">The highest order wanted, 0 to 150.</param>
    /// <returns>The scaled orders 0 to the highest order, or the reason the request is outside the domain.</returns>
    /// <remarks>
    /// ADR-0007 rule 7: Miller's backward recurrence I(n-1) = (2n/x) I(n) + I(n+1), normalised by
    /// e^-x (I0 + 2 sum I(n)) = 1, which needs no exponential, for magnitudes above 1; the ascending series for 1 and
    /// below (the argument zero included). Domain, errors and negative arguments as for the ordinary kind; the scale is
    /// e^-|x| and a negative argument gives (-1)^n times the value at its magnitude.
    /// </remarks>
    let scaledFirstKind argument highestOrder =
        produce
            (fun wanted magnitude ->
                match magnitude <= Bessel.seriesLimit with
                | true -> seriesOrders wanted magnitude
                | false -> MillerRecurrence.orders Modified wanted magnitude)
            argument
            highestOrder
