namespace Fonia.Flow

/// <summary>
/// How a flow behaves over time, decided by its structure alone: never by inspecting a value.
/// </summary>
type FlowClass =
    | Static
    | StaticByLeg
    | Moving

module Classification =

    /// <summary>
    /// The class of two combined parts: moving if either moves, else static on each leg if either is, else static.
    /// </summary>
    /// <param name="first">The first class.</param>
    /// <param name="second">The second class.</param>
    /// <returns>The combined class.</returns>
    let private combine first second =
        match first, second with
        | Moving, _
        | _, Moving -> Moving
        | StaticByLeg, _
        | _, StaticByLeg -> StaticByLeg
        | Static, Static -> Static

    /// <summary>
    /// The class of an expression.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The class.</returns>
    let rec classify expression =
        match expression with
        | Constant _ -> Static
        | Move _
        | Sine _
        | FromNow _ -> Moving
        | Add(first, second)
        | Modulated(first, second) -> combine (classify first) (classify second)
        | Morph(weight, first, second) -> combine (classify weight) (combine (classify first) (classify second))
        | Scaled(shape, _) -> classify shape
        | Clamp(_, _, flow) -> classify flow
        | TwoToThe(exponent, _) -> classify exponent
        | Sequence([], last) -> classify last
        | Sequence(legs, last) ->
            let classes = classify last :: (legs |> List.map (fun leg -> classify leg.StretchFlow))
            match List.fold combine Static classes with
            | Static -> StaticByLeg
            | StaticByLeg -> StaticByLeg
            | Moving -> Moving
