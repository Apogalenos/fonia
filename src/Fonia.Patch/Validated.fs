namespace Fonia.Patch

module Validated =

    /// <summary>
    /// Combines two validated values; when both fail the faults of the first come before those of the second.
    /// </summary>
    /// <param name="combine">The function applied to the two values.</param>
    /// <param name="first">The first validated value.</param>
    /// <param name="second">The second validated value.</param>
    /// <returns>The combined value, or every fault of both.</returns>
    let map2 combine first second =
        match first, second with
        | Ok one, Ok other -> Ok(combine one other)
        | Error faults, Ok _ -> Error faults
        | Ok _, Error faults -> Error faults
        | Error before, Error after -> Error(before @ after)

    /// <summary>
    /// Combines three validated values.
    /// </summary>
    /// <param name="combine">The function applied to the three values.</param>
    /// <param name="first">The first validated value.</param>
    /// <param name="second">The second validated value.</param>
    /// <param name="third">The third validated value.</param>
    /// <returns>The combined value, or every fault of the three in order.</returns>
    let map3 combine first second third =
        map2 (fun made last -> made last) (map2 combine first second) third

    /// <summary>
    /// Validates every item of a list.
    /// </summary>
    /// <param name="validate">The validation of one item.</param>
    /// <param name="items">The items.</param>
    /// <returns>The validated items in order, or the faults of every item that failed, in the order of the items.</returns>
    let traverse validate items =
        items
        |> List.fold (fun gathered item -> map2 (fun done' each -> each :: done') gathered (validate item)) (Ok [])
        |> Result.map List.rev

    /// <summary>
    /// The faults of a validated value.
    /// </summary>
    /// <param name="validated">The value.</param>
    /// <returns>The faults; empty for a value that passed.</returns>
    let faults validated =
        match validated with
        | Ok _ -> []
        | Error found -> found

    /// <summary>
    /// A fault, or none, as a validated unit.
    /// </summary>
    /// <param name="fault">The fault, if any.</param>
    /// <returns>Ok for none, otherwise the fault as a list of one.</returns>
    let ofFault fault =
        match fault with
        | None -> Ok()
        | Some found -> Error [ found ]
