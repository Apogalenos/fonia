namespace Fonia.Flow

open System
open Fonia.Kernels

/// <summary>
/// Why a frequency has no exact phase: the form that is not closed.
/// </summary>
type PhaseRefusal =
    | FrequencyModulated
    | FrequencyMorphed
    | FrequencyClamped
    | FrequencyFromNow
    | FrequencyScaled
    | FrequencyPowered
    | FrequencyIsSine
    | FrequencyEaseNotClosed of ease: Ease
    | FrequencySumNotClosed
    | FrequencyNestedSine

/// <summary>
/// The closed form of a phase, in turns.
/// </summary>
type private PhaseForm =
    | Steady of frequency: float
    | LinearMove of start: float * finish: float * duration: float
    | ExponentialMove of start: float * finish: float * duration: float
    | Vibrato of centre: float * amplitude: float * rate: float
    | SequenceLegs of legs: (float * PhaseForm) list * last: PhaseForm

/// <summary>
/// The phase of a sine in turns as a function of the seconds since the start of its flow, in closed form.
/// </summary>
/// <remarks>
/// Its representation is private; the one maker is Phase.ofFrequency. It never accumulates: the phase at a time needs
/// no history.
/// </remarks>
type Phase =
    private
        {
            /// The closed form of the phase.
            Form: PhaseForm
        }

module Phase =

    /// <summary>
    /// The float64 of a number, to compute with.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The float64.</returns>
    let private valueOf number = BitConverter.UInt64BitsToDouble (Number.bits number)

    /// <summary>
    /// Two raised to a whole power from nought to ten, exactly.
    /// </summary>
    /// <param name="power">The exponent.</param>
    /// <returns>Two to the power.</returns>
    let private twoToPower power =
        BitConverter.Int64BitsToDouble ((int64 power + 1023L) <<< 52)

    /// <summary>
    /// The phase inside a linear move, in turns.
    /// </summary>
    /// <param name="start">The starting frequency, in hertz.</param>
    /// <param name="finish">The ending frequency, in hertz.</param>
    /// <param name="duration">The duration, in seconds.</param>
    /// <param name="time">The seconds since the start, not beyond the duration.</param>
    /// <returns>The turns.</returns>
    let private linearInside start finish duration time =
        start * time + ((finish - start) * time) * time / (2.0 * duration)

    /// <summary>
    /// The phase of a linear move, held at its last frequency after the duration, in turns.
    /// </summary>
    /// <param name="start">The starting frequency, in hertz.</param>
    /// <param name="finish">The ending frequency, in hertz.</param>
    /// <param name="duration">The duration, in seconds.</param>
    /// <param name="time">The seconds since the start, above zero.</param>
    /// <returns>The turns.</returns>
    let private linearAt start finish duration time =
        match duration > 0.0, time <= duration with
        | false, _ -> finish * time
        | true, true -> linearInside start finish duration time
        | true, false -> linearInside start finish duration duration + finish * (time - duration)

    /// <summary>
    /// The phase inside an exponential move, in turns.
    /// </summary>
    /// <param name="start">The starting frequency, in hertz.</param>
    /// <param name="finish">The ending frequency, in hertz.</param>
    /// <param name="duration">The duration, in seconds.</param>
    /// <param name="time">The seconds since the start, not beyond the duration.</param>
    /// <returns>The turns.</returns>
    let private exponentialInside start finish duration time =
        let x = 10.0 * time / duration
        let whole = int x
        let fraction = x - float whole
        let power = float (PowerOfTwo.number (float32 fraction)) * twoToPower whole
        start * time + (finish - start) * (duration * (power - 1.0) / (10.0 * 0.6931471805599453) - time) / 1023.0

    /// <summary>
    /// The phase of an exponential move, held at its last frequency after the duration, in turns.
    /// </summary>
    /// <param name="start">The starting frequency, in hertz.</param>
    /// <param name="finish">The ending frequency, in hertz.</param>
    /// <param name="duration">The duration, in seconds.</param>
    /// <param name="time">The seconds since the start, above zero.</param>
    /// <returns>The turns.</returns>
    let private exponentialAt start finish duration time =
        match duration > 0.0, time <= duration with
        | false, _ -> finish * time
        | true, true -> exponentialInside start finish duration time
        | true, false -> exponentialInside start finish duration duration + finish * (time - duration)

    /// <summary>
    /// The cosine of a steady sine's phase in turns at a time, by the kernel.
    /// </summary>
    /// <param name="rate">The frequency, in hertz.</param>
    /// <param name="time">The seconds since the start.</param>
    /// <returns>The cosine.</returns>
    let private cosineAt rate time =
        let magnitude = abs (rate * time)
        let fraction = magnitude - float (int64 magnitude)
        let steps = uint32 (fraction * 4294967296.0)
        float (PhaseSine.number PhaseSine.cosine (Fonia.Kernels.Phase.ofSteps steps))

    /// <summary>
    /// The phase of a steady frequency with a steady sine added, in turns.
    /// </summary>
    /// <param name="centre">The steady frequency, in hertz.</param>
    /// <param name="amplitude">The amplitude of the sine, in hertz.</param>
    /// <param name="rate">The frequency of the sine, in hertz.</param>
    /// <param name="time">The seconds since the start, above zero.</param>
    /// <returns>The turns.</returns>
    let private vibratoAt centre amplitude rate time =
        if rate = 0.0 then
            centre * time
        else
            centre * time + amplitude * (1.0 - cosineAt rate time) / (2.0 * 3.141592653589793 * rate)

    /// <summary>
    /// The phase of a sequence's legs after carrying a phase into them, in turns.
    /// </summary>
    /// <param name="carried">The phase carried from the legs before.</param>
    /// <param name="legs">The remaining legs, each with its duration in seconds.</param>
    /// <param name="last">The flow after the legs.</param>
    /// <param name="time">The seconds since the start of the remaining legs, not below zero.</param>
    /// <returns>The turns.</returns>
    let rec private follow carried legs last time =
        match legs with
        | [] -> carried + formAt last time
        | (duration, legForm) :: _ when time < duration -> carried + formAt legForm time
        | (duration, legForm) :: rest -> follow (carried + formAt legForm duration) rest last (time - duration)

    /// <summary>
    /// The phase of a closed form at a time, in turns.
    /// </summary>
    /// <param name="form">The closed form.</param>
    /// <param name="time">The seconds since the start.</param>
    /// <returns>The turns; a time at or before zero gives positive zero.</returns>
    and private formAt form time =
        if not (time > 0.0) then
            0.0
        else
            match form with
            | Steady frequency -> frequency * time
            | LinearMove(start, finish, duration) -> linearAt start finish duration time
            | ExponentialMove(start, finish, duration) -> exponentialAt start finish duration time
            | Vibrato(centre, amplitude, rate) -> vibratoAt centre amplitude rate time
            | SequenceLegs(legs, last) -> follow 0.0 legs last time

    /// <summary>
    /// The closed form of the phase of a frequency expression.
    /// </summary>
    /// <param name="frequency">The frequency over time, in hertz.</param>
    /// <returns>The closed form, or the form that has none.</returns>
    let rec private formOf frequency =
        match frequency with
        | Constant value -> Ok(Steady(valueOf value))
        | Move(start, finish, duration, ease) ->
            match ease with
            | Linear -> Ok(LinearMove(valueOf start, valueOf finish, valueOf duration))
            | Exponential In -> Ok(ExponentialMove(valueOf start, valueOf finish, valueOf duration))
            | Steps _
            | Power _
            | Smooth
            | Exponential(Out | InOut)
            | Sinusoidal _ -> Error(FrequencyEaseNotClosed ease)
        | Add(first, second) -> addForm first second
        | Modulated _ -> Error FrequencyModulated
        | Morph _ -> Error FrequencyMorphed
        | Clamp _ -> Error FrequencyClamped
        | FromNow _ -> Error FrequencyFromNow
        | Scaled _ -> Error FrequencyScaled
        | TwoToThe _ -> Error FrequencyPowered
        | Sine _ -> Error FrequencyIsSine
        | Sequence(legs, last) -> sequenceForm legs last

    /// <summary>
    /// The constant of a sum and the flow beside it, the first summand's constant taking precedence.
    /// </summary>
    /// <param name="first">The first summand.</param>
    /// <param name="second">The second summand.</param>
    /// <returns>The constant and the other summand, or nothing when neither summand is a constant.</returns>
    and private constantBeside first second =
        match first, second with
        | Constant centre, other -> ValueSome(centre, other)
        | other, Constant centre -> ValueSome(centre, other)
        | _ -> ValueNone

    /// <summary>
    /// The closed form of a constant with a steady sine added, whichever way round the sum is written.
    /// </summary>
    /// <param name="first">The first summand.</param>
    /// <param name="second">The second summand.</param>
    /// <returns>The closed form, or the form that has none.</returns>
    and private addForm first second =
        match constantBeside first second with
        | ValueSome(centre, other) -> withConstant centre other
        | ValueNone -> Error FrequencySumNotClosed

    /// <summary>
    /// The closed form of a constant with one steady sine added, scaled or not.
    /// </summary>
    /// <param name="centre">The constant frequency, in hertz.</param>
    /// <param name="shape">The sine, scaled or not.</param>
    /// <returns>The closed form, or the form that has none.</returns>
    and private withConstant centre shape =
        match shape with
        | Sine(Constant rate, amplitude) -> Ok(Vibrato(valueOf centre, valueOf amplitude, valueOf rate))
        | Scaled(Sine(Constant rate, amplitude), amount) ->
            Ok(Vibrato(valueOf centre, valueOf amplitude * valueOf amount, valueOf rate))
        | Sine _ -> Error FrequencyNestedSine
        | Scaled(Sine _, _) -> Error FrequencyNestedSine
        | Constant _
        | Move _
        | Add _
        | Modulated _
        | Scaled _
        | Clamp _
        | Sequence _
        | Morph _
        | TwoToThe _
        | FromNow _ -> Error FrequencySumNotClosed

    /// <summary>
    /// The closed forms of a sequence's legs in order.
    /// </summary>
    /// <param name="legs">The legs.</param>
    /// <returns>The legs of positive duration, each with its duration in seconds, or the first refusal.</returns>
    and private legsForm legs =
        match legs with
        | [] -> Ok []
        | leg :: rest ->
            formOf leg.StretchFlow
            |> Result.bind (fun legForm ->
                legsForm rest
                |> Result.map (fun restForms ->
                    if valueOf leg.StretchDuration > 0.0 then
                        (valueOf leg.StretchDuration, legForm) :: restForms
                    else
                        restForms))

    /// <summary>
    /// The form of a sequence: its legs, then its last flow, the first refusal stopping it.
    /// </summary>
    /// <param name="legs">The legs.</param>
    /// <param name="last">The last flow.</param>
    /// <returns>The form, or the first refusal.</returns>
    and private sequenceForm legs last =
        legsForm legs
        |> Result.bind (fun legForms -> formOf last |> Result.map (fun lastForm -> SequenceLegs(legForms, lastForm)))

    /// <summary>
    /// The closed-form phase of a frequency expression.
    /// </summary>
    /// <param name="frequency">The frequency over time, in hertz.</param>
    /// <returns>The phase, or the form that has none.</returns>
    /// <remarks>
    /// The float64 phase keeps the tested error up to the largest time of each stored table, where it reaches 2 to the 20 turns (1048576): 2383.1272727272726 s for a steady 440 Hz, 524.963 s for the linear sweep, 351.18163549183413 s for the exponential sweep, 2383.1193707834 s for the vibrato and 1191.6545454545455 s for the sequence. Beyond a phase of 2 to the 20 turns the float64 phase has less than 2 to the -33 turns of resolution, and the tests check the bound there.
    /// </remarks>
    let ofFrequency frequency =
        formOf frequency |> Result.map (fun form -> { Form = form })

    /// <summary>
    /// The phase in turns at a time.
    /// </summary>
    /// <param name="phase">The phase.</param>
    /// <param name="time">The seconds since the start; a time before the start gives zero.</param>
    /// <returns>The turns.</returns>
    let turnsAt phase time = formAt phase.Form time
