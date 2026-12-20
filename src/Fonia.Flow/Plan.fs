namespace Fonia.Flow

open System
open System.Numerics

/// <summary>
/// Why an expression has no plan.
/// </summary>
type PlanError =
    | DurationRefused of fault: Fonia.Primitives.TimeFault
    | FrequencyRefused of refusal: PhaseRefusal
    | FromNowNotFilled
    | OctaveRefused of octave: Number
    | ExpressionTooLarge of nodes: int
    | PlanTooLarge of nodes: int
    | PlanTooDeep of depth: int
    | SequenceTooLong

module internal Arithmetic =

    /// <summary>
    /// A value held between two bounds by comparison: below the low bound the low bound, else above the high bound the
    /// high bound, else the value itself, so a not-a-number and a zero pass unchanged.
    /// </summary>
    /// <param name="low">The low bound.</param>
    /// <param name="high">The high bound.</param>
    /// <param name="value">The value.</param>
    /// <returns>The held value.</returns>
    let inline bounded low high value =
        match value < low, value > high with
        | true, _ -> low
        | false, true -> high
        | false, false -> value

    /// <summary>
    /// A blend of two values by a weight: the first at nought or below, the second at one or above, else the first plus the
    /// difference times the weight.
    /// </summary>
    /// <param name="weight">The weight.</param>
    /// <param name="first">The value at weight nought.</param>
    /// <param name="second">The value at weight one.</param>
    /// <returns>The blend.</returns>
    let blended weight first second =
        match weight <= 0.0f, weight >= 1.0f with
        | true, _ -> first
        | false, true -> second
        | false, false -> first + (second - first) * weight

/// <summary>
/// One step of a scope's program: the value of a flow, written in terms of the nodes before it.
/// </summary>
type internal Node =
    | Level of bits: uint32
    | Ramp of start: uint32 * finish: uint32 * length: int64 * ease: Ease
    | Wave of phase: Phase * amplitude: uint32
    | Sum of first: int * second: int
    | Product of first: int * second: int
    | Power of exponent: int * octave: uint32
    | Bounded of low: uint32 * high: uint32 * flow: int
    | Blend of weight: int * first: int * second: int
    | Legs of legs: PlanLeg list * last: Scope

/// <summary>
/// A leg of a sequence in samples, with the program of its flow.
/// </summary>
and internal PlanLeg =
    {
        /// The samples the leg lasts, above zero.
        Length: int64
        /// The program of the leg's flow, read from the leg's own start.
        Within: Scope
    }

/// <summary>
/// The nodes of a flow in one time, each after the nodes it reads, and the one that is the flow's value.
/// </summary>
and internal Scope =
    {
        /// The nodes, in an order where each follows the nodes it reads.
        Nodes: Node array
        /// The index of the node that is the value.
        Result: int
        /// The first slot of the scope in the pool an evaluation works in: the scope's nodes, then the scopes under it, one slot for each node of the plan.
        Offset: int
    }

/// <summary>
/// An expression made ready to be evaluated at one sample rate.
/// </summary>
/// <remarks>
/// Its representation is private; the one maker is Plan.compile. Each duration became a whole number of samples by R5
/// once, equal sub-expressions are one node, constants are folded where the evaluation's own operation gives the same
/// bits, and each leg of a sequence is a program of its own, read from the leg's start.
/// </remarks>
type Plan =
    private
        {
            /// The sample rate in hertz.
            Hertz: int
            /// The program of the whole flow.
            Program: Scope
            /// The count of nodes of every scope.
            Total: int
            /// The class of the flow.
            Class: FlowClass
        }

module Boundaries =

    /// <summary>
    /// The exact value of a finite float64 that is not below zero as a whole number times a power of two.
    /// </summary>
    /// <param name="seconds">The float64.</param>
    /// <returns>The whole number and the exponent of two.</returns>
    let private exactly seconds =
        let bits = BitConverter.DoubleToInt64Bits seconds
        let field = int ((bits >>> 52) &&& 0x7FFL)
        let fraction = bits &&& 0xFFFFFFFFFFFFFL

        match field with
        | 0 -> BigInteger fraction, -1074
        | _ -> BigInteger(fraction ||| 0x10000000000000L), field - 1075

    /// <summary>
    /// The nearest whole number to a numerator over a power of two, halves to the even one (R0 of the exact value).
    /// </summary>
    /// <param name="shift">The exponent of the denominator, above zero.</param>
    /// <param name="numerator">The numerator, not below zero.</param>
    /// <returns>The whole number.</returns>
    let private nearest shift numerator =
        let scale = BigInteger.Pow(2I, shift)
        let whole = BigInteger.Divide(numerator, scale)
        let twice = BigInteger.Remainder(numerator, scale) * 2I

        match compare twice scale with
        | 1 -> whole + 1I
        | 0 when BigInteger.Remainder(whole, 2I) = 1I -> whole + 1I
        | _ -> whole

    /// <summary>
    /// The lengths in samples of consecutive stretches, each end being the exact sum of the durations so far times the
    /// rate, rounded to the nearest sample once, halves to even.
    /// </summary>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="durations">The durations in seconds, finite and not below zero.</param>
    /// <returns>The lengths, or nothing when the last end would not fit in 2^62 samples.</returns>
    /// <remarks>
    /// A float64 is a whole number times a power of two, so the sum is exact whatever the order of grouping: the ends are
    /// the nearest samples to the true times and the lengths cannot drift. A stretch whose two ends fall on one sample is
    /// of length nought.
    /// </remarks>
    let lengths (Fonia.Primitives.SampleRate.Hertz hertz) durations =
        let exact = durations |> List.map (fun (Number.Number seconds) -> exactly seconds)
        let lowest = exact |> List.fold (fun least (_, exponent) -> min least exponent) -1
        let numerators = exact |> List.map (fun (mantissa, exponent) -> mantissa <<< (exponent - lowest))
        let ends = numerators |> List.scan (+) 0I |> List.map (fun total -> nearest (-lowest) (total * BigInteger hertz))

        match ends |> List.last >= BigInteger.Pow(2I, 62) with
        | true -> None
        | false -> ends |> List.pairwise |> List.map (fun (before, after) -> int64 (after - before)) |> Some

module Plan =

    let nodeLimit = 256

    let depthLimit = 32

    let treeLimit = 4096

    /// <summary>
    /// The sub-expressions an expression reads, in the order the survey visits them.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The sub-expressions.</returns>
    let private children expression =
        match expression with
        | Constant _
        | Move _
        | FromNow _ -> []
        | Sine(frequency, _) -> [ frequency ]
        | Add(first, second)
        | Modulated(first, second) -> [ first; second ]
        | Scaled(shape, _) -> [ shape ]
        | Clamp(_, _, flow) -> [ flow ]
        | TwoToThe(exponent, _) -> [ exponent ]
        | Morph(weight, first, second) -> [ weight; first; second ]
        | Sequence(legs, last) -> (legs |> List.map (fun leg -> leg.StretchFlow)) @ [ last ]

    /// <summary>
    /// Looks at an expression's depth and tree size without recursion, stopping at the first bound that is passed.
    /// </summary>
    /// <param name="count">The nodes visited so far.</param>
    /// <param name="stack">The nodes still to visit, each with its depth.</param>
    /// <returns>Nothing, or the bound that was passed.</returns>
    [<TailCall>]
    let rec private survey count stack =
        match stack with
        | [] -> Ok()
        | (expression, level) :: rest ->
            match level > depthLimit, count >= treeLimit with
            | true, _ -> Error(PlanTooDeep level)
            | false, true -> Error(ExpressionTooLarge(count + 1))
            | false, false -> survey (count + 1) ((children expression |> List.map (fun child -> child, level + 1)) @ rest)

    /// <summary>
    /// The samples of a duration by R5.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="seconds">The duration in seconds.</param>
    /// <returns>The count of samples, or the fault.</returns>
    let private samplesOf rate (Number.Number seconds) =
        Fonia.Primitives.Duration.samples rate seconds |> Result.map int64 |> Result.mapError DurationRefused

    /// <summary>
    /// The two results combined by a function, or the first error.
    /// </summary>
    /// <param name="combine">The function.</param>
    /// <param name="first">The first result.</param>
    /// <param name="second">The second result.</param>
    /// <returns>The combined value, or the first error.</returns>
    let private map2 combine first second =
        first |> Result.bind (fun a -> second |> Result.map (fun b -> combine a b))

    /// <summary>
    /// The results of a list of steps, in order, or the first error.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>All the values, or the first error.</returns>
    let private collect results =
        results |> List.fold (fun all one -> map2 (fun rest value -> rest @ [ value ]) all one) (Ok [])

    /// <summary>
    /// The expression with every duration turned into the seconds of its whole number of samples, for a phase.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="expression">The expression.</param>
    /// <returns>The snapped expression, or the first duration refused.</returns>
    let rec private snapped rate expression =
        let (Fonia.Primitives.SampleRate.Hertz hertz) = rate

        let inSeconds duration =
            samplesOf rate duration |> Result.map (fun count -> Number.ofFloat (float count / float hertz))

        match expression with
        | Constant _ -> Ok expression
        | Move(start, finish, duration, ease) -> inSeconds duration |> Result.map (fun seconds -> Move(start, finish, seconds, ease))
        | FromNow(target, duration, ease) -> inSeconds duration |> Result.map (fun seconds -> FromNow(target, seconds, ease))
        | Sine(frequency, amplitude) -> snapped rate frequency |> Result.map (fun inner -> Sine(inner, amplitude))
        | Add(first, second) -> map2 (fun a b -> Add(a, b)) (snapped rate first) (snapped rate second)
        | Modulated(flow, gain) -> map2 (fun a b -> Modulated(a, b)) (snapped rate flow) (snapped rate gain)
        | Scaled(shape, amount) -> snapped rate shape |> Result.map (fun inner -> Scaled(inner, amount))
        | Clamp(low, high, flow) -> snapped rate flow |> Result.map (fun inner -> Clamp(low, high, inner))
        | TwoToThe(exponent, octave) -> snapped rate exponent |> Result.map (fun inner -> TwoToThe(inner, octave))
        | Morph(weight, first, second) ->
            snapped rate weight
            |> Result.bind (fun w -> snapped rate first |> Result.bind (fun a -> snapped rate second |> Result.map (fun b -> Morph(w, a, b))))
        | Sequence(legs, last) ->
            let snappedLeg leg =
                map2 (fun flow seconds -> { StretchFlow = flow; StretchDuration = seconds }) (snapped rate leg.StretchFlow) (inSeconds leg.StretchDuration)

            map2 (fun snappedLegs final -> Sequence(snappedLegs, final)) (legs |> List.map snappedLeg |> collect) (snapped rate last)

    /// <summary>
    /// The float32 of a node's bits.
    /// </summary>
    /// <param name="bits">The bits.</param>
    /// <returns>The value.</returns>
    let private valueOf bits = BitConverter.UInt32BitsToSingle bits

    /// <summary>
    /// The bits of a float32 constant.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The bits.</returns>
    let private bitsOf value = BitConverter.SingleToUInt32Bits value

    /// <summary>
    /// The bits of the float32 of a number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The bits.</returns>
    let private narrowed (Number.Number value) = bitsOf (float32 value)

    /// <summary>
    /// A node added to a table of nodes unless an equal one is there.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the node and the table.</returns>
    let private intern node table =
        match Array.tryFindIndex (fun held -> held = node) table with
        | Some index -> index, table
        | None -> Array.length table, Array.append table [| node |]

    /// <summary>
    /// The nodes a node reads in its own scope.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The indices.</returns>
    let private reads node =
        match node with
        | Level _
        | Ramp _
        | Wave _
        | Legs _ -> []
        | Sum(first, second)
        | Product(first, second) -> [ first; second ]
        | Power(exponent, _) -> [ exponent ]
        | Bounded(_, _, flow) -> [ flow ]
        | Blend(weight, first, second) -> [ weight; first; second ]

    /// <summary>
    /// A node with the nodes it reads renamed.
    /// </summary>
    /// <param name="rename">The new index of an old one.</param>
    /// <param name="node">The node.</param>
    /// <returns>The renamed node.</returns>
    let private renamed rename node =
        match node with
        | Level _
        | Ramp _
        | Wave _
        | Legs _ -> node
        | Sum(first, second) -> Sum(rename first, rename second)
        | Product(first, second) -> Product(rename first, rename second)
        | Power(exponent, octave) -> Power(rename exponent, octave)
        | Bounded(low, high, flow) -> Bounded(low, high, rename flow)
        | Blend(weight, first, second) -> Blend(rename weight, rename first, rename second)

    /// <summary>
    /// The indices a node's value depends on, itself included.
    /// </summary>
    /// <param name="nodes">The nodes.</param>
    /// <param name="seen">The indices found.</param>
    /// <param name="index">The node.</param>
    /// <returns>The indices found.</returns>
    let rec private reached nodes seen index =
        match Set.contains index seen with
        | true -> seen
        | false -> Array.item index nodes |> reads |> List.fold (reached nodes) (Set.add index seen)

    /// <summary>
    /// A scope made from a table, with the nodes nothing reads taken out.
    /// </summary>
    /// <param name="table">The nodes.</param>
    /// <param name="result">The index of the value.</param>
    /// <returns>The scope.</returns>
    let private scopeOf table result =
        let kept = reached table Set.empty result |> Set.toArray
        let rename old = Array.findIndex (fun index -> index = old) kept
        { Nodes = kept |> Array.map (fun index -> renamed rename (Array.item index table)); Result = rename result; Offset = 0 }

    /// <summary>
    /// Whether a node carries the legs of a sequence, with the legs and last flow.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The legs and last flow for a sequence node, otherwise WithoutLegs.</returns>
    let private (|WithLegs|WithoutLegs|) node =
        match node with
        | Legs(legs, last) -> WithLegs(legs, last)
        | Level _
        | Ramp _
        | Wave _
        | Sum _
        | Product _
        | Power _
        | Bounded _
        | Blend _ -> WithoutLegs

    /// <summary>
    /// Whether a node's value is a known constant, with its bits.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The bits for a level node, otherwise ValueComputed.</returns>
    let private (|ValueKnown|ValueComputed|) node =
        match node with
        | Level bits -> ValueKnown bits
        | Ramp _
        | Wave _
        | Sum _
        | Product _
        | Power _
        | Bounded _
        | Blend _
        | Legs _ -> ValueComputed

    /// <summary>
    /// The sum of two nodes, folded when both are constants.
    /// </summary>
    /// <param name="first">The first node.</param>
    /// <param name="second">The second node.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the sum and the table.</returns>
    let private sum first second table =
        match Array.item first table, Array.item second table with
        | ValueKnown a, ValueKnown b -> intern (Level(bitsOf (valueOf a + valueOf b))) table
        | ValueKnown _, ValueComputed
        | ValueComputed, ValueKnown _
        | ValueComputed, ValueComputed -> intern (Sum(first, second)) table

    /// <summary>
    /// The product of two nodes, folded when both are constants.
    /// </summary>
    /// <param name="first">The first node.</param>
    /// <param name="second">The second node.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the product and the table.</returns>
    let private product first second table =
        match Array.item first table, Array.item second table with
        | ValueKnown a, ValueKnown b -> intern (Level(bitsOf (valueOf a * valueOf b))) table
        | ValueKnown _, ValueComputed
        | ValueComputed, ValueKnown _
        | ValueComputed, ValueComputed -> intern (Product(first, second)) table

    /// <summary>
    /// The power of a node by an octave, folded when the exponent is a constant.
    /// </summary>
    /// <param name="exponent">The exponent node.</param>
    /// <param name="octave">The bits of the octave.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the power and the table.</returns>
    let private power exponent octave table =
        match Array.item exponent table with
        | ValueKnown a -> intern (Level(bitsOf (Fonia.Kernels.PowerOfTwo.number (valueOf a / valueOf octave)))) table
        | ValueComputed -> intern (Power(exponent, octave)) table

    /// <summary>
    /// A node held between two bounds, folded when it is a constant.
    /// </summary>
    /// <param name="low">The bits of the low bound.</param>
    /// <param name="high">The bits of the high bound.</param>
    /// <param name="flow">The node.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the bounded node and the table.</returns>
    let private bounded low high flow table =
        match Array.item flow table with
        | ValueKnown a -> intern (Level(bitsOf (Arithmetic.bounded (valueOf low) (valueOf high) (valueOf a)))) table
        | ValueComputed -> intern (Bounded(low, high, flow)) table

    /// <summary>
    /// A blend of two nodes by a weight node: the side itself where the weight is a constant that selects one, a constant
    /// where all three are.
    /// </summary>
    /// <param name="weight">The weight node.</param>
    /// <param name="first">The first node.</param>
    /// <param name="second">The second node.</param>
    /// <param name="table">The nodes so far.</param>
    /// <returns>The index of the blend and the table.</returns>
    let private blend weight first second table =
        match Array.item weight table, Array.item first table, Array.item second table with
        | ValueKnown w, _, _ when valueOf w <= 0.0f -> first, table
        | ValueKnown w, _, _ when valueOf w >= 1.0f -> second, table
        | ValueKnown w, ValueKnown a, ValueKnown b -> intern (Level(bitsOf (Arithmetic.blended (valueOf w) (valueOf a) (valueOf b)))) table
        | ValueKnown _, ValueKnown _, ValueComputed
        | ValueKnown _, ValueComputed, ValueKnown _
        | ValueKnown _, ValueComputed, ValueComputed
        | ValueComputed, ValueKnown _, ValueKnown _
        | ValueComputed, ValueKnown _, ValueComputed
        | ValueComputed, ValueComputed, ValueKnown _
        | ValueComputed, ValueComputed, ValueComputed -> intern (Blend(weight, first, second)) table

    /// <summary>
    /// Builds a node for an expression and, first, the nodes it reads.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="expression">The expression, in normal form.</param>
    /// <param name="table">The nodes of the scope so far.</param>
    /// <returns>The index of the node and the table, or why the expression has no plan.</returns>
    let rec private build rate expression table =
        let both first second make =
            build rate first table
            |> Result.bind (fun (a, afterFirst) -> build rate second afterFirst |> Result.map (fun (b, afterSecond) -> make a b afterSecond))

        match expression with
        | Constant number -> Ok(intern (Level(narrowed number)) table)
        | Move(start, finish, duration, ease) ->
            samplesOf rate duration
            |> Result.map (fun length ->
                match length with
                | 0L -> intern (Level(narrowed finish)) table
                | _ -> intern (Ramp(narrowed start, narrowed finish, length, ease)) table)
        | FromNow _ -> Error FromNowNotFilled
        | Sine(frequency, Number.Number amplitude) ->
            snapped rate frequency
            |> Result.bind (fun fixedFrequency -> Phase.ofFrequency fixedFrequency |> Result.mapError FrequencyRefused)
            |> Result.map (fun phase -> intern (Wave(phase, bitsOf (float32 amplitude))) table)
        | Add(first, second) -> both first second sum
        | Modulated(flow, gain) -> both flow gain product
        | Scaled(shape, amount) -> both shape (Constant amount) product
        | Clamp(low, high, flow) -> build rate flow table |> Result.map (fun (index, grown) -> bounded (narrowed low) (narrowed high) index grown)
        | Morph(weight, first, second) ->
            build rate weight table
            |> Result.bind (fun (w, afterWeight) ->
                build rate first afterWeight
                |> Result.bind (fun (a, afterFirst) -> build rate second afterFirst |> Result.map (fun (b, afterSecond) -> blend w a b afterSecond)))
        | TwoToThe(exponent, number) ->
            let (Number.Number value) = number
            let narrow = float32 value

            match Single.IsFinite narrow, narrow > 0.0f with
            | true, true -> build rate exponent table |> Result.map (fun (a, grown) -> power a (bitsOf narrow) grown)
            | false, _ -> Error(OctaveRefused number)
            | true, false -> Error(OctaveRefused number)
        | Sequence(legs, last) -> sequenceNode rate legs last table

    /// <summary>
    /// The program of one expression read from its own start.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="expression">The expression, in normal form.</param>
    /// <returns>The scope, or why the expression has no plan.</returns>
    and private scopeFor rate expression =
        build rate expression [||] |> Result.map (fun (result, table) -> scopeOf table result)

    /// <summary>
    /// The node of a sequence: the legs that last at least a sample, each a scope of its own, then the last flow's. A leg ends at the exact sum of the durations so far, rounded once.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="legs">The legs.</param>
    /// <param name="last">The flow after the legs.</param>
    /// <param name="table">The nodes of the scope so far.</param>
    /// <returns>The index of the node and the table, or why there is no plan.</returns>
    and private sequenceNode rate legs last table =
        let planLeg (leg, length) =
            match length with
            | 0L -> Ok None
            | _ -> scopeFor rate leg.StretchFlow |> Result.map (fun within -> Some { Length = length; Within = within })

        let refused = legs |> List.map (fun leg -> samplesOf rate leg.StretchDuration) |> collect

        match refused |> Result.map (fun _ -> Boundaries.lengths rate (legs |> List.map (fun leg -> leg.StretchDuration))) with
        | Error error -> Error error
        | Ok None -> Error SequenceTooLong
        | Ok(Some lengths) ->
            match List.zip legs lengths |> List.map planLeg |> collect |> Result.map (List.choose id) with
            | Error error -> Error error
            | Ok [] -> build rate last table
            | Ok kept ->
                scopeFor rate last |> Result.map (fun after -> intern (Legs(kept, after)) table)

    /// <summary>
    /// The count of nodes in a scope and in every scope under it.
    /// </summary>
    /// <param name="scope">The scope.</param>
    /// <returns>The count.</returns>
    let rec private countIn scope =
        scope.Nodes
        |> Array.sumBy (fun node ->
            match node with
            | WithLegs(legs, last) -> 1 + countIn last + (legs |> List.sumBy (fun leg -> countIn leg.Within))
            | WithoutLegs -> 1)

    /// <summary>
    /// A scope and the scopes under it given their slots: the scope's nodes first, then each leg's scope and the last flow's, in order.
    /// </summary>
    /// <param name="start">The first slot of the scope.</param>
    /// <param name="scope">The scope.</param>
    /// <returns>The scope with its offsets, and the first slot after it and everything under it.</returns>
    let rec private numbered start scope =
        let numberLeg (passed, at) leg =
            let within, after = numbered at leg.Within
            { leg with Within = within } :: passed, after

        let numberNode (passed, at) node =
            match node with
            | WithLegs(legs, last) ->
                let numberedLegs, afterLegs = legs |> List.fold numberLeg ([], at)
                let numberedLast, after = numbered afterLegs last
                Legs(List.rev numberedLegs, numberedLast) :: passed, after
            | WithoutLegs -> node :: passed, at

        let nodes, finish = scope.Nodes |> Array.fold numberNode ([], start + Array.length scope.Nodes)
        { scope with Nodes = nodes |> List.rev |> Array.ofList; Offset = start }, finish

    /// <summary>
    /// The lengths of the legs of every sequence in a scope, in order.
    /// </summary>
    /// <param name="scope">The scope.</param>
    /// <returns>The lengths in samples.</returns>
    let rec private lengthsIn scope =
        scope.Nodes
        |> Array.toList
        |> List.collect (fun node ->
            match node with
            | WithLegs(legs, last) -> (legs |> List.collect (fun leg -> leg.Length :: lengthsIn leg.Within)) @ lengthsIn last
            | WithoutLegs -> [])

    /// <summary>
    /// Makes the plan of an expression for a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="expression">The expression.</param>
    /// <returns>The plan, or why there is none.</returns>
    /// <remarks>
    /// The bounds: a depth of 32 and a tree of 4096 nodes are looked at before anything else; a plan has at most 256 nodes
    /// after sharing, counted in every scope.
    /// </remarks>
    let compile rate expression =
        let (Fonia.Primitives.SampleRate.Hertz hertz) = rate

        survey 0 [ expression, 1 ]
        |> Result.bind (fun () ->
            let normal = Sequences.normalise expression

            scopeFor rate normal
            |> Result.bind (fun unnumbered ->
                let program, _ = numbered 0 unnumbered
                let total = countIn program

                match total > nodeLimit with
                | true -> Error(PlanTooLarge total)
                | false -> Ok { Hertz = hertz; Program = program; Total = total; Class = Classification.classify normal }))

    /// <summary>
    /// The count of nodes of a plan, after sharing.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The count.</returns>
    let nodeCount plan = plan.Total

    /// <summary>
    /// The lengths in samples of every leg of every sequence of a plan, in the order of the expression.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The lengths.</returns>
    let legLengths plan = lengthsIn plan.Program

    /// <summary>
    /// The class of the flow the plan was made from.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The class.</returns>
    let flowClass plan = plan.Class

    /// <summary>
    /// The sample rate of a plan in hertz.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The hertz.</returns>
    let internal hertzOf plan = plan.Hertz

    /// <summary>
    /// The program of a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The scope.</returns>
    let internal programOf plan = plan.Program
