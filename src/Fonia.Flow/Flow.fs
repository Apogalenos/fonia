namespace Fonia.Flow

open System

/// <summary>
/// A unit of measure carried as a type and no value: a flow keeps its unit without keeping a number.
/// </summary>
[<Struct>]
type Witness<[<Measure>] 'u> = | Witness

module internal Witness =

    /// <summary>
    /// The witness of the unit of a value.
    /// </summary>
    /// <param name="_value">The value, never read.</param>
    /// <returns>The witness of its unit.</returns>
    /// <remarks>A phantom unit can only be tied by a signature: this is one of three annotated functions that tie it.</remarks>
    let ofValue (_value: float<'u>) : Witness<'u> = Witness

    /// <summary>
    /// A float64 given the unit of a witness.
    /// </summary>
    /// <param name="_witness">The witness, never read.</param>
    /// <param name="value">The float64.</param>
    /// <returns>The value in the unit.</returns>
    let measure (_witness: Witness<'u>) value : float<'u> = LanguagePrimitives.FloatWithMeasure value

    /// <summary>
    /// The witness of two that must have one unit.
    /// </summary>
    /// <param name="first">The first witness.</param>
    /// <param name="second">The second witness.</param>
    /// <returns>The witness of the one unit.</returns>
    let join first second = List.head [ first; second ]

    /// <summary>
    /// A witness that is given only if two others have one unit.
    /// </summary>
    /// <param name="_first">The first witness, never read.</param>
    /// <param name="_second">The second witness, never read.</param>
    /// <param name="witness">The witness given back.</param>
    /// <returns>The witness.</returns>
    let required (_first: Witness<'u>) (_second: Witness<'u>) witness = witness

/// <summary>
/// The value of a parameter over time, in a unit: a flow in hertz cannot be added to a flow in seconds, or sent where
/// seconds are wanted.
/// </summary>
/// <remarks>
/// Its representation is private and its makers, in the module Flow, are the only way in. Equality and hashing depend on
/// the expression alone: the unit is a type and carries no value, and a number is its bit pattern.
/// </remarks>
type Flow<[<Measure>] 'u> =
    private
        {
            /// The expression, with no unit.
            Expression: Expression
            /// The unit, carried as a type.
            Tag: Witness<'u>
        }

/// <summary>
/// A flow for a stretch of time of its own, in a unit: one leg of a sequence.
/// </summary>
type Leg<[<Measure>] 'u> =
    private
        {
            /// The stretch, with no unit.
            LegStretch: Stretch
            /// The unit, carried as a type.
            LegUnit: Witness<'u>
        }

/// <summary>
/// The name of a unit, tied to the unit as a type: the label a sketch of a flow in that unit is headed with.
/// </summary>
/// <remarks>
/// Its representation is private and its makers are in the module UnitName, so a label cannot be given to a flow of
/// another unit: the compiler refuses it, and no cast is made.
/// </remarks>
type UnitName<[<Measure>] 'u> =
    private
        {
            /// The name written in a sketch.
            Label: string
            /// The unit, carried as a type.
            Mark: Witness<'u>
            /// The unit as data, for what is journalled.
            Kind: UnitKind
        }

module UnitName =

    let hertz = { Label = "hertz"; Mark = Witness.ofValue 1.0<Fonia.Primitives.hertz>; Kind = InHertz }

    let seconds = { Label = "seconds"; Mark = Witness.ofValue 1.0<second>; Kind = InSeconds }

    let dimensionless = { Label = "no unit"; Mark = Witness.ofValue 1.0; Kind = NoUnit }

    /// <summary>
    /// The unit of a name as data.
    /// </summary>
    /// <param name="name">The name of a unit.</param>
    /// <returns>The kind, which a journal carries when the unit as a type has been erased.</returns>
    let kind name = name.Kind

/// <summary>
/// Why a number of units is not the size of an octave.
/// </summary>
type OctaveFault =
    | OctaveNotAboveZero
    | OctaveNotFinite

module Flow =

    let private dimensionless = Witness.ofValue 1.0

    let private inHertz = Witness.ofValue 1.0<Fonia.Primitives.hertz>

    let private inSeconds = Witness.ofValue 1.0<second>

    /// <summary>
    /// The number of a value of any unit.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The number.</returns>
    let inline private number value = Number.ofFloat (float value)

    /// <summary>
    /// The number of a duration.
    /// </summary>
    /// <param name="value">The duration, which must be in seconds.</param>
    /// <remarks>The value is not computed on, so its bits, a not-a-number's payload and the sign of a zero included, are kept.</remarks>
    /// <returns>The number.</returns>
    let private numberOfSeconds value = Witness.required (Witness.ofValue value) inSeconds (number value)

    /// <summary>
    /// The number of a frequency.
    /// </summary>
    /// <param name="value">The frequency, which must be in hertz.</param>
    /// <returns>The number.</returns>
    let private numberOfHertz value = Witness.required (Witness.ofValue value) inHertz (number value)

    /// <summary>
    /// The seconds of a window as a plain number.
    /// </summary>
    /// <param name="value">The window, which must be in seconds.</param>
    /// <returns>The number.</returns>
    let private plainSeconds value = Witness.required (Witness.ofValue value) inSeconds (float value)

    /// <summary>
    /// The expression of a flow, to match on.
    /// </summary>
    /// <param name="flow">The flow.</param>
    /// <returns>The expression, with no unit.</returns>
    let (|Flow|) flow = flow.Expression

    /// <summary>
    /// The expression of a flow.
    /// </summary>
    /// <param name="flow">The flow.</param>
    /// <returns>The expression, with no unit.</returns>
    let expression flow = flow.Expression

    /// <summary>
    /// A flow of the unit of another, read from an expression: how a decoded expression is given its unit back.
    /// </summary>
    /// <param name="example">A flow of the unit wanted, whose own expression is not used.</param>
    /// <param name="expression">The expression.</param>
    /// <returns>The flow.</returns>
    let readLike example expression = { Expression = expression; Tag = example.Tag }

    /// <summary>
    /// The flow of one value for ever: a number is the constant flow.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The flow.</returns>
    let constant value = { Expression = Constant(number value); Tag = Witness.ofValue value }

    /// <summary>
    /// A move from one value to another over a duration, shaped by an ease.
    /// </summary>
    /// <param name="start">The value at the start.</param>
    /// <param name="finish">The value at the end, which is then kept.</param>
    /// <param name="duration">The duration.</param>
    /// <param name="ease">The shape of the move on the unit interval.</param>
    /// <returns>The flow.</returns>
    let between start finish duration ease =
        { Expression = Move(number start, number finish, numberOfSeconds duration, ease)
          Tag = Witness.join (Witness.ofValue start) (Witness.ofValue finish) }

    /// <summary>
    /// A sine of a steady frequency, between minus one and one.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The dimensionless flow.</returns>
    let sine frequency =
        { Expression = Sine(Constant(numberOfHertz frequency), Number.ofFloat 1.0)
          Tag = dimensionless }

    /// <summary>
    /// A sine of a frequency that is itself a flow in hertz, between minus one and one.
    /// </summary>
    /// <param name="frequency">The frequency over time.</param>
    /// <returns>The dimensionless flow.</returns>
    let sineOf frequency =
        { Expression = Sine(frequency.Expression, Number.ofFloat 1.0)
          Tag = Witness.required frequency.Tag inHertz dimensionless }

    /// <summary>
    /// The sum of two flows of one unit.
    /// </summary>
    /// <param name="first">The first flow.</param>
    /// <param name="second">The second flow.</param>
    /// <returns>The sum.</returns>
    let add first second =
        { Expression = Add(first.Expression, second.Expression)
          Tag = Witness.join first.Tag second.Tag }

    /// <summary>
    /// A flow multiplied by a dimensionless flow.
    /// </summary>
    /// <param name="gain">The dimensionless flow.</param>
    /// <param name="flow">The flow.</param>
    /// <returns>The modulated flow.</returns>
    let modulate gain flow =
        { Expression = Modulated(flow.Expression, gain.Expression)
          Tag = Witness.required gain.Tag dimensionless flow.Tag }

    /// <summary>
    /// A dimensionless flow scaled to a unit.
    /// </summary>
    /// <param name="amount">The value one stands for.</param>
    /// <param name="shape">The dimensionless flow.</param>
    /// <returns>The flow in the unit of the amount.</returns>
    let scale amount shape =
        { Expression = Scaled(shape.Expression, number amount)
          Tag = Witness.required shape.Tag dimensionless (Witness.ofValue amount) }

    /// <summary>
    /// A flow held between two values.
    /// </summary>
    /// <param name="low">The least value.</param>
    /// <param name="high">The greatest value.</param>
    /// <param name="flow">The flow.</param>
    /// <returns>The clamped flow.</returns>
    let clamp low high flow =
        { Expression = Clamp(number low, number high, flow.Expression)
          Tag = Witness.join flow.Tag (Witness.join (Witness.ofValue low) (Witness.ofValue high)) }

    /// <summary>
    /// A flow for some seconds: a leg of a sequence, whose flow is read from its own start and cut at the duration.
    /// </summary>
    /// <param name="duration">The seconds the leg lasts.</param>
    /// <param name="flow">The flow of the leg.</param>
    /// <returns>The leg.</returns>
    let forSeconds duration flow =
        { LegStretch = { StretchFlow = flow.Expression; StretchDuration = numberOfSeconds duration }
          LegUnit = flow.Tag }

    /// <summary>
    /// The legs in order, then a last flow that goes on for ever: the one maker of a sequence, in its normal form.
    /// </summary>
    /// <param name="legs">The legs.</param>
    /// <param name="last">The flow after the last leg.</param>
    /// <returns>The sequence; the last flow itself when no leg has any duration.</returns>
    let sequence legs last =
        { Expression = Sequences.sequence (legs |> List.map (fun leg -> leg.LegStretch)) last.Expression
          Tag = List.fold (fun tag leg -> Witness.join tag leg.LegUnit) last.Tag legs }

    /// <summary>
    /// A leg, then a flow that goes on for ever: the pipe form of a sequence.
    /// </summary>
    /// <param name="last">The flow after the leg.</param>
    /// <param name="leg">The leg, as made by forSeconds.</param>
    /// <returns>The sequence.</returns>
    let andThen last leg = sequence [ leg ] last

    /// <summary>
    /// A blend of two flows by a dimensionless weight: the first at nought, the second at one.
    /// </summary>
    /// <param name="weight">The dimensionless weight over time.</param>
    /// <param name="first">The flow at weight nought.</param>
    /// <param name="second">The flow at weight one.</param>
    /// <returns>The blend.</returns>
    let morph weight first second =
        { Expression = Morph(weight.Expression, first.Expression, second.Expression)
          Tag = Witness.required weight.Tag dimensionless (Witness.join first.Tag second.Tag) }

    /// <summary>
    /// A move from where the parameter is now to a value, filled where the flow is sent.
    /// </summary>
    /// <param name="target">The value at the end.</param>
    /// <param name="duration">The duration.</param>
    /// <param name="ease">The shape of the move.</param>
    /// <returns>The flow.</returns>
    let fromNow target duration ease =
        { Expression = FromNow(number target, numberOfSeconds duration, ease)
          Tag = Witness.ofValue target }

    /// <summary>
    /// The ratio a flow makes when an octave is a number of its units: two to the power of the flow over the octave.
    /// </summary>
    /// <param name="octave">The units that make one octave: 1200 cents, 12 semitones, 1 octave.</param>
    /// <param name="flow">The flow, in those units.</param>
    /// <returns>The dimensionless flow, or why the octave is not a size.</returns>
    let ratioIn octave flow =
        let narrowed = float32 octave

        match Single.IsFinite narrowed, narrowed > 0.0f with
        | false, _ -> Error OctaveNotFinite
        | true, false -> Error OctaveNotAboveZero
        | true, true ->
            Ok
                { Expression = TwoToThe(flow.Expression, number octave)
                  Tag = Witness.required flow.Tag (Witness.ofValue octave) dimensionless }

    /// <summary>
    /// A flow looked at before it is heard: at most four lines of text, a pure function that draws and prints nothing.
    /// </summary>
    /// <param name="label">The name of the flow's unit.</param>
    /// <param name="rate">The sample rate the flow is sketched at.</param>
    /// <param name="window">The seconds from the flow's start that are looked at.</param>
    /// <param name="columns">The count of columns of the row of bars, at least one.</param>
    /// <param name="flow">The flow.</param>
    /// <returns>The text, or why the flow has no plan or the window no samples.</returns>
    let sketch label rate window columns flow =
        Witness.required flow.Tag label.Mark (Sketch.draw label.Label rate (plainSeconds window) columns flow.Expression)

    /// <summary>
    /// The expression of a flow that is in the unit a name stands for: the one way a flow is given to a port of that unit.
    /// </summary>
    /// <param name="name">The name of the unit the port wants.</param>
    /// <param name="flow">The flow, which must be in that unit.</param>
    /// <returns>The expression, with no unit.</returns>
    let expressionIn name flow = Witness.required flow.Tag name.Mark flow.Expression
