namespace Fonia.Flow

open System

/// <summary>
/// A float64 kept as its bit pattern, so that equality and hashing are bitwise.
/// </summary>
/// <remarks>
/// Two numbers are equal when their bits are: plus zero and minus zero are different, a not-a-number equals itself and
/// two payloads of not-a-number are different. This is the right equality for a journal and for a value that is encoded
/// and decoded: what is read back is what was written, whatever a user typed (ADR-0014 rule 11 validates it later).
/// </remarks>
type Number =
    private
        {
            /// The bits of the float64.
            Pattern: uint64
        }

module Number =

    /// <summary>
    /// The number of a float64, whatever its value.
    /// </summary>
    /// <param name="value">The float64.</param>
    /// <returns>The number.</returns>
    let ofFloat value = { Pattern = BitConverter.DoubleToUInt64Bits value }

    /// <summary>
    /// The number of the bits of a float64: every pattern is a number, a not-a-number's payload included.
    /// </summary>
    /// <param name="pattern">The 64 bits.</param>
    /// <returns>The number.</returns>
    let ofBits pattern = { Pattern = pattern }

    /// <summary>
    /// The 64 bits of a number.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The bits.</returns>
    let bits number = number.Pattern

    /// <summary>
    /// The float64 of a number, to match on.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The float64.</returns>
    let (|Number|) number = BitConverter.UInt64BitsToDouble number.Pattern

/// <summary>
/// The value of a parameter over time with no unit: a closed union of data, no case holds a function.
/// </summary>
/// <remarks>
/// Durations are in seconds, frequencies in hertz, an amplitude is in the unit of the flow that holds it. A unit is the
/// business of the typed makers of Flow and of the port a flow is sent to; the heavy code (classification, plan,
/// evaluation, sketch, encoding) is written here, on the expression, with no annotation. A sequence is its legs, each
/// with its own duration and read from its own start, then a last flow that goes on for ever; a leg's flow is cut at its
/// duration, a leg of no duration or of a duration that is not above zero is skipped, a later leg is never reached when
/// an earlier one never ends. The makers keep it in one normal form (see Sequences).
/// </remarks>
type Expression =
    | Constant of Number
    | Move of start: Number * finish: Number * duration: Number * ease: Ease
    | Sine of frequency: Expression * amplitude: Number
    | Add of first: Expression * second: Expression
    | Modulated of flow: Expression * gain: Expression
    | Scaled of shape: Expression * amount: Number
    | Clamp of low: Number * high: Number * flow: Expression
    | Sequence of legs: Stretch list * last: Expression
    | Morph of weight: Expression * first: Expression * second: Expression
    | FromNow of target: Number * duration: Number * ease: Ease
    | TwoToThe of exponent: Expression * octave: Number

/// <summary>
/// A flow for a stretch of time of its own, one leg of a sequence.
/// </summary>
and Stretch =
    {
        /// The flow of the leg, read from its own start.
        StretchFlow: Expression
        /// The seconds the leg lasts.
        StretchDuration: Number
    }

module Sequences =

    /// <summary>
    /// Whether a flow is a sequence, and its legs and last flow when it is.
    /// </summary>
    /// <param name="flow">The flow.</param>
    /// <returns>The legs and the last flow of a sequence, or the flow itself when it is not one.</returns>
    let private (|SequenceOf|NotSequence|) flow =
        match flow with
        | Sequence(legs, last) -> SequenceOf(legs, last)
        | other -> NotSequence other

    /// <summary>
    /// A sequence in its normal form: no leg of no duration, and no sequence as the last flow.
    /// </summary>
    /// <param name="legs">The legs in order.</param>
    /// <param name="last">The flow that goes on after the last leg.</param>
    /// <returns>The expression: the last flow alone when no leg remains.</returns>
    /// <remarks>
    /// A leg of no duration (plus or minus zero) lasts no time and is dropped; a last flow that is itself a sequence is
    /// joined to it, so that a sequence of a sequence is the sequence of all the legs. This is structure only, with no
    /// arithmetic on a duration, so the laws hold to the bit: it is associative, and a leg of no duration is its identity.
    /// A duration that is below zero or not a number is kept, for the one place that validates (ADR-0014 rule 11); it
    /// means no time, like zero.
    /// </remarks>
    let rec sequence legs last =
        let kept = legs |> List.filter (fun leg -> leg.StretchDuration <> Number.ofFloat 0.0 && leg.StretchDuration <> Number.ofFloat -0.0)

        match last, kept with
        | SequenceOf(more, final), _ -> sequence (kept @ more) final
        | NotSequence flow, [] -> flow
        | NotSequence flow, _ :: _ -> Sequence(kept, flow)

    /// <summary>
    /// The normal form of an expression, throughout.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>An expression with the same value at every time, every sequence in its normal form.</returns>
    let rec normalise expression =
        match expression with
        | Constant _ | Move _ | FromNow _ -> expression
        | Sine(frequency, amplitude) -> Sine(normalise frequency, amplitude)
        | Add(first, second) -> Add(normalise first, normalise second)
        | Modulated(flow, gain) -> Modulated(normalise flow, normalise gain)
        | Scaled(shape, amount) -> Scaled(normalise shape, amount)
        | Clamp(low, high, flow) -> Clamp(low, high, normalise flow)
        | Sequence(legs, last) ->
            sequence (legs |> List.map (fun leg -> { leg with StretchFlow = normalise leg.StretchFlow })) (normalise last)
        | Morph(weight, first, second) -> Morph(normalise weight, normalise first, normalise second)
        | TwoToThe(exponent, octave) -> TwoToThe(normalise exponent, octave)

module Expressions =

    /// <summary>
    /// The targets of every move from where the parameter is now, in the order of the expression.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The target of each FromNow inside it.</returns>
    let rec fromNowTargets expression =
        match expression with
        | FromNow(target, _, _) -> [ target ]
        | Constant _
        | Move _ -> []
        | Sine(frequency, _) -> fromNowTargets frequency
        | Add(first, second)
        | Modulated(first, second) -> fromNowTargets first @ fromNowTargets second
        | Scaled(shape, _) -> fromNowTargets shape
        | Clamp(_, _, flow) -> fromNowTargets flow
        | TwoToThe(exponent, _) -> fromNowTargets exponent
        | Morph(weight, first, second) -> fromNowTargets weight @ fromNowTargets first @ fromNowTargets second
        | Sequence(legs, last) -> (legs |> List.collect (fun leg -> fromNowTargets leg.StretchFlow)) @ fromNowTargets last

    let private widest = 3.0e38

    /// <summary>
    /// The largest float32 not above a float64: the nearest float32, or the one step below it when the nearest is above.
    /// </summary>
    /// <param name="value">The float64.</param>
    /// <returns>The rounded-down float32.</returns>
    let private roundDown value =
        let nearest = float32 value

        match float nearest > value with
        | false -> nearest
        | true ->
            let bits = BitConverter.SingleToUInt32Bits nearest

            let stepped =
                match bits with
                | 0x00000000u -> 0x80000001u
                | _ when bits &&& 0x80000000u <> 0u -> bits + 1u
                | _ -> bits - 1u

            BitConverter.UInt32BitsToSingle stepped

    /// <summary>
    /// The smallest float32 not below a float64: the nearest float32, or the one step above it when the nearest is below.
    /// </summary>
    /// <param name="value">The float64.</param>
    /// <returns>The rounded-up float32.</returns>
    let private roundUp value =
        let nearest = float32 value

        match float nearest < value with
        | false -> nearest
        | true ->
            let bits = BitConverter.SingleToUInt32Bits nearest

            let stepped =
                match bits with
                | 0x80000000u -> 0x00000001u
                | _ when bits &&& 0x80000000u <> 0u -> bits - 1u
                | _ -> bits + 1u

            BitConverter.UInt32BitsToSingle stepped

    /// <summary>
    /// Whether an expression holds a move from where the parameter is now.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>True when a FromNow is anywhere inside it.</returns>
    let rec hasFromNow expression =
        match expression with
        | FromNow _ -> true
        | Constant _
        | Move _ -> false
        | Sine(frequency, _) -> hasFromNow frequency
        | Add(first, second)
        | Modulated(first, second) -> hasFromNow first || hasFromNow second
        | Scaled(shape, _) -> hasFromNow shape
        | Clamp(_, _, flow) -> hasFromNow flow
        | TwoToThe(exponent, _) -> hasFromNow exponent
        | Morph(weight, first, second) -> hasFromNow weight || hasFromNow first || hasFromNow second
        | Sequence(legs, last) -> hasFromNow last || legs |> List.exists (fun leg -> hasFromNow leg.StretchFlow)

    /// <summary>
    /// The expression with every move from where the parameter is now made a move from a value.
    /// </summary>
    /// <param name="value">The value the parameter has now.</param>
    /// <param name="expression">The expression.</param>
    /// <returns>The expression with no FromNow: each is the move from the value to its own target.</returns>
    /// <remarks>
    /// The one value fills every FromNow, wherever it stands: the parameter is looked at once, at the sample of the event.
    /// </remarks>
    let rec filled value expression =
        match expression with
        | FromNow(target, duration, ease) -> Move(value, target, duration, ease)
        | Constant _
        | Move _ -> expression
        | Sine(frequency, amplitude) -> Sine(filled value frequency, amplitude)
        | Add(first, second) -> Add(filled value first, filled value second)
        | Modulated(flow, gain) -> Modulated(filled value flow, filled value gain)
        | Scaled(shape, amount) -> Scaled(filled value shape, amount)
        | Clamp(low, high, flow) -> Clamp(low, high, filled value flow)
        | TwoToThe(exponent, octave) -> TwoToThe(filled value exponent, octave)
        | Morph(weight, first, second) -> Morph(filled value weight, filled value first, filled value second)
        | Sequence(legs, last) ->
            Sequence(legs |> List.map (fun leg -> { leg with StretchFlow = filled value leg.StretchFlow }), filled value last)

    /// <summary>
    /// The least and greatest value an expression can take, proved from its form, when every number in it is finite.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The two bounds, or nothing when the form allows no proof.</returns>
    /// <remarks>
    /// The same proof as the sketch's last line states. A move stays between its two ends (an ease is within zero and one), a sine within plus and minus its amplitude, a
    /// sum, a product, a scaling, a clamp, a blend and a sequence as the interval arithmetic of their parts says; a blend
    /// stays within its two sides because its weight is held between nought and one. A bound beyond the float32 range is
    /// not claimed.
    /// </remarks>
    let rec proven expression =
        let within (low, high) =
            match abs low <= widest && abs high <= widest with
            | true -> Some(low, high)
            | false -> None

        let hull (a, b) (c, d) = min (min a b) (min c d), max (max a b) (max c d)

        let product (a, b) (c, d) =
            let corners = [ a * c; a * d; b * c; b * d ]
            List.min corners, List.max corners

        let finite value = Double.IsFinite value

        match expression with
        | Constant(Number.Number value) when finite value -> within (value, value)
        | Move(Number.Number a, Number.Number b, _, _) when finite a && finite b -> within (min a b, max a b)
        | Sine(frequency, Number.Number amplitude) when finite amplitude ->
            proven frequency |> Option.bind (fun _ -> within (-(abs amplitude), abs amplitude))
        | Add(first, second) ->
            Option.map2 (fun (a, b) (c, d) -> a + c, b + d) (proven first) (proven second) |> Option.bind within
        | Modulated(flow, gain) -> Option.map2 product (proven flow) (proven gain) |> Option.bind within
        | Scaled(shape, Number.Number amount) when finite amount ->
            proven shape |> Option.bind (fun bounds -> within (product bounds (amount, amount)))
        | Clamp(Number.Number low, Number.Number high, flow) when finite low && finite high && low <= high ->
            let held value = max low (min high value)
            proven flow |> Option.bind (fun (a, b) -> within (held a, held b))
        | TwoToThe(Constant(Number.Number value), Number.Number octave)
            when finite value && Single.IsFinite (float32 octave) && float32 octave > 0.0f ->
            let powered = float (Fonia.Kernels.PowerOfTwo.number (float32 value / float32 octave))
            within (powered, powered)
        | TwoToThe(exponent, Number.Number octave) ->
            let octave32 = float32 octave

            match Single.IsFinite octave32, octave32 > 0.0f with
            | false, _ -> None
            | true, false -> None
            | true, true ->
                proven exponent
                |> Option.map (fun (a, b) ->
                    let low = float (Fonia.Kernels.PowerOfTwo.number (roundDown (a / float octave32))) * (1.0 - 1.0 / 4194304.0)
                    let high = float (Fonia.Kernels.PowerOfTwo.number (roundUp (b / float octave32))) * (1.0 + 1.0 / 4194304.0)
                    low, high)
                |> Option.bind within
        | Morph(weight, first, second) ->
            proven weight |> Option.bind (fun _ -> Option.map2 hull (proven first) (proven second)) |> Option.bind within
        | Sequence(legs, last) ->
            legs
            |> List.map (fun leg -> proven leg.StretchFlow)
            |> List.fold (fun all leg -> Option.map2 hull all leg) (proven last)
            |> Option.bind within
        | Constant _
        | Move _
        | Sine _
        | Scaled _
        | Clamp _
        | FromNow _ -> None
