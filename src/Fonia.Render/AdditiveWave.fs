namespace Fonia.Render

open System
open System.Runtime.Intrinsics
open Fonia.Kernels
open Fonia.Primitives

module AdditiveWave =

    let private stepsPerTurn = 4294967296.0

    let private quarterTurnScale = 1.4629181e-09f

    let private sine1 = 0.9999971759f
    let private sine3 = -0.1666497966f
    let private sine5 = 0.008307439213f
    let private sine7 = -0.0001838794925f

    /// <summary>
    /// The fast deterministic sine of a phase in steps: an odd degree-seven minimax polynomial on one half turn folded
    /// to a quarter turn, the sign taken from the top bit, the same operations in every scalar and lane form.
    /// </summary>
    /// <param name="steps">The phase in steps, one turn the whole range of the unsigned integer.</param>
    /// <returns>The sine in single, within one part in a million of the exact sine.</returns>
    let inline private fastSineNumber steps =
        let half = steps &&& 0x7FFFFFFFu
        let folded = min half (0x80000000u - half)
        let x = float32 (int32 folded) * quarterTurnScale
        let square = x * x
        let power7 = sine7 * square + sine5
        let power5 = power7 * square + sine3
        let power3 = power5 * square + sine1
        let value = x * power3
        BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits value ^^^ (steps &&& 0x80000000u))

    /// <summary>
    /// The fast deterministic sine of four phases in steps, bit for bit the scalar form in every lane.
    /// </summary>
    /// <param name="steps">The four phases in steps.</param>
    /// <returns>The four sines in single.</returns>
    let inline private fastSineLanes steps =
        let sign = steps &&& Vector128.Create 0x80000000u
        let half = steps &&& Vector128.Create 0x7FFFFFFFu
        let folded = Vector128.Min(half, Vector128.Create 0x80000000u - half)
        let x = Vector128.ConvertToSingle(folded.AsInt32()) * Vector128.Create quarterTurnScale
        let square = x * x
        let power7 = Vector128.Create sine7 * square + Vector128.Create sine5
        let power5 = power7 * square + Vector128.Create sine3
        let power3 = power5 * square + Vector128.Create sine1
        let value = x * power3
        (value.AsUInt32() ^^^ sign).AsSingle()

    /// <summary>
    /// The fast deterministic sine of eight phases in steps, bit for bit the four-lane form in every lane.
    /// </summary>
    /// <param name="steps">The eight phases in steps.</param>
    /// <returns>The eight sines in single.</returns>
    let inline private fastSineLanes256 steps =
        let sign = steps &&& Vector256.Create 0x80000000u
        let half = steps &&& Vector256.Create 0x7FFFFFFFu
        let folded = Vector256.Min(half, Vector256.Create 0x80000000u - half)
        let x = Vector256.ConvertToSingle(folded.AsInt32()) * Vector256.Create quarterTurnScale
        let square = x * x
        let power7 = Vector256.Create sine7 * square + Vector256.Create sine5
        let power5 = power7 * square + Vector256.Create sine3
        let power3 = power5 * square + Vector256.Create sine1
        let value = x * power3
        (value.AsUInt32() ^^^ sign).AsSingle()

    /// <summary>
    /// The raised-cosine taper of the additive note: one below 0.40 of the rate, none at or above 0.45.
    /// </summary>
    /// <param name="ratio">The partial's frequency as a fraction of the sample rate.</param>
    /// <returns>The taper weight.</returns>
    let taperWeight ratio =
        match ratio with
        | _ when ratio <= 0.40 -> 1.0
        | _ when ratio >= 0.45 -> 0.0
        | _ -> 0.5 * (1.0 + Math.Cos(Math.PI * (ratio - 0.40) / 0.05))

    let private sawBases =
        Array.init 8192 (fun index -> float32 (-2.0 / (Math.PI * float (index + 1))))

    let private triangleBases =
        Array.init 8192 (fun order ->
            let partial = 2 * order + 1
            let sign = if order % 2 = 0 then 1.0 else -1.0
            float32 (sign * 8.0 / (Math.PI * Math.PI) / (float partial * float partial)))

    /// <summary>
    /// The ideal sine coefficient of a saw's partial in single, from the cache for the usual partials.
    /// </summary>
    /// <param name="partial">The partial number, from one.</param>
    /// <returns>The coefficient in single.</returns>
    let private sawBase partial =
        match partial >= 1 && partial <= Array.length sawBases with
        | true -> Array.get sawBases (partial - 1)
        | false -> float32 (-2.0 / (Math.PI * float partial))

    /// <summary>
    /// The ideal sine coefficient of a triangle's odd partial in single, from the cache for the usual partials.
    /// </summary>
    /// <param name="order">The order m of the partial k = 2m + 1, from zero.</param>
    /// <returns>The coefficient in single.</returns>
    let private triangleBase order =
        let partial = 2 * order + 1
        match order >= 0 && order < Array.length triangleBases with
        | true -> Array.get triangleBases order
        | false ->
            let sign = if order % 2 = 0 then 1.0 else -1.0
            float32 (sign * 8.0 / (Math.PI * Math.PI) / (float partial * float partial))

    /// <summary>
    /// The tapered coefficient of a saw's partial in single.
    /// </summary>
    /// <param name="partial">The partial number, from one.</param>
    /// <param name="delta">The frequency as a fraction of the sample rate.</param>
    /// <returns>The coefficient in single.</returns>
    let private sawPartialCoefficient partial delta =
        float32 (float (sawBase partial) * taperWeight (float partial * delta))

    /// <summary>
    /// The tapered coefficient of a triangle's odd partial in single.
    /// </summary>
    /// <param name="order">The order m of the partial k = 2m + 1, from zero.</param>
    /// <param name="delta">The frequency as a fraction of the sample rate.</param>
    /// <returns>The coefficient in single.</returns>
    let private trianglePartialCoefficient order delta =
        let partial = 2 * order + 1
        float32 (float (triangleBase order) * taperWeight (float partial * delta))

    /// <summary>
    /// The ideal sine coefficient of a saw's partial.
    /// </summary>
    /// <param name="partial">The partial number, from one.</param>
    /// <returns>The coefficient.</returns>
    let sawCoefficient partial = -2.0 / (Math.PI * float partial)

    /// <summary>
    /// The ideal sine coefficient of a triangle's odd partial.
    /// </summary>
    /// <param name="order">The order m of the partial k = 2m + 1, from zero.</param>
    /// <returns>The coefficient.</returns>
    let triangleCoefficient order =
        let partial = 2 * order + 1
        let sign = if order % 2 = 0 then 1.0 else -1.0
        sign * 8.0 / (Math.PI * Math.PI) / (float partial * float partial)

    /// <summary>
    /// The highest partial a frequency carries: the one below 0.45 of the sample rate, never below one.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The number of the highest partial, or nothing for a frequency of nothing or less.</returns>
    let private highestPartial rate frequency =
        let delta = abs frequency / rate

        match delta <= 0.0 with
        | true -> 0
        | false -> max 1 (int (Math.Floor(0.45 / delta)))

    /// <summary>
    /// The partials of a saw as pairs of harmonic and tapered coefficient, the coefficient in single.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The partials in order.</returns>
    let private sawPartials rate frequency =
        let delta = abs frequency / rate

        [| 1 .. highestPartial rate frequency |]
        |> Array.map (fun partial -> (partial, sawPartialCoefficient partial delta))

    /// <summary>
    /// The partials of a triangle as pairs of harmonic and tapered coefficient, the coefficient in single.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The odd partials in order.</returns>
    let private trianglePartials rate frequency =
        let delta = abs frequency / rate

        [| 0 .. (highestPartial rate frequency - 1) / 2 |]
        |> Array.map (fun order ->
            let partial = 2 * order + 1
            (partial, trianglePartialCoefficient order delta))

    /// <summary>
    /// The partials of an additive shape.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The saw partials of a saw or a pulse, the odd partials of a triangle.</returns>
    let partialsOf shape rate frequency =
        let (SampleRate.Hertz hertz) = rate

        match shape with
        | AdditiveShape.AdditiveSaw
        | AdditiveShape.AdditivePulse _ -> sawPartials (float hertz) frequency
        | AdditiveShape.AdditiveTriangle -> trianglePartials (float hertz) frequency

    /// <summary>
    /// The sum of the partials at a phase, one partial at a time in a fixed shape: the oracle of the lane form.
    /// </summary>
    /// <param name="partials">The partials as pairs of harmonic and coefficient.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    /// <remarks>
    /// The sum has the fixed shape of ADR-0002 rule 4: four logical lanes, partial p added to lane p mod 4 in index order
    /// from positive zero, then the lanes reduced as ((l0 + l2) + (l1 + l3)). The sine of a partial is the kernel's own
    /// polynomial sine of the low thirty-two bits of the harmonic times the count, in single, so nothing depends on the
    /// platform's sine and the lane form is the same bits.
    /// </remarks>
    let private sumNumbers partials steps =
        let rec sumFrom index lane0 lane1 lane2 lane3 =
            match index < Array.length partials with
            | false -> (lane0 + lane2) + (lane1 + lane3)
            | true ->
                let (partial, coefficient) = partials[index]
                let partialPhase = uint32 (uint64 partial * uint64 steps)
                let term = coefficient * fastSineNumber partialPhase

                match index % 4 with
                | 0 -> sumFrom (index + 1) (lane0 + term) lane1 lane2 lane3
                | 1 -> sumFrom (index + 1) lane0 (lane1 + term) lane2 lane3
                | 2 -> sumFrom (index + 1) lane0 lane1 (lane2 + term) lane3
                | _ -> sumFrom (index + 1) lane0 lane1 lane2 (lane3 + term)

        sumFrom 0 0.0f 0.0f 0.0f 0.0f

    /// <summary>
    /// The harmonic of the partial at an index and an offset, or nothing beyond the list.
    /// </summary>
    /// <param name="partials">The partials.</param>
    /// <param name="index">The index of the first of the four lanes.</param>
    /// <param name="offset">The lane offset, from zero to three.</param>
    /// <returns>The harmonic as steps, or nothing past the end.</returns>
    let private harmonicAt partials index offset =
        match index + offset < Array.length partials with
        | true -> uint32 (fst partials[index + offset])
        | false -> 0u

    /// <summary>
    /// The coefficient of the partial at an index and an offset, or nothing beyond the list.
    /// </summary>
    /// <param name="partials">The partials.</param>
    /// <param name="index">The index of the first of the four lanes.</param>
    /// <param name="offset">The lane offset, from zero to three.</param>
    /// <returns>The coefficient, or nothing past the end.</returns>
    let private coefficientAt partials index offset =
        match index + offset < Array.length partials with
        | true -> snd partials[index + offset]
        | false -> 0.0f

    /// <summary>
    /// The sum of the partials at a phase, four partials at a time, bit for bit the one-at-a-time form.
    /// </summary>
    /// <param name="partials">The partials as pairs of harmonic and coefficient.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    /// <remarks>
    /// Four harmonics are multiplied by the phase in the lanes of a 128-bit vector, the low thirty-two bits of each product
    /// being the partial's phase exactly as the scalar form takes it, and the four sines are the kernel's own lane sine.
    /// The tail of fewer than four partials is padded with a coefficient of nothing, so the padded terms are nothing and
    /// the lanes reduce exactly as the scalar form reduces them.
    /// </remarks>
    let private sumLanes partials steps =
        let rec sumFrom index acc =
            match index < Array.length partials with
            | false ->
                (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))
            | true ->
                let harmonics = Vector128.Create(harmonicAt partials index 0, harmonicAt partials index 1, harmonicAt partials index 2, harmonicAt partials index 3)
                let coefficients = Vector128.Create(coefficientAt partials index 0, coefficientAt partials index 1, coefficientAt partials index 2, coefficientAt partials index 3)
                let phases = Vector128.Multiply(harmonics, Vector128.Create (steps + 0u))
                let terms = fastSineLanes phases * coefficients
                sumFrom (index + 4) (acc + terms)

        sumFrom 0 Vector128<float32>.Zero

    /// <summary>
    /// The partials packed four to a lane for a block whose frequency is held, the tail padded with silent terms.
    /// </summary>
    /// <param name="partials">The partials as pairs of harmonic and coefficient.</param>
    /// <returns>The harmonics and coefficients of each group of four lanes.</returns>
    let private laneTables partials =
        let count = (Array.length partials + 3) / 4
        let harmonics = Array.zeroCreate<Vector128<uint32>> count
        let coefficients = Array.zeroCreate<Vector128<float32>> count

        for group in 0 .. count - 1 do
            let index = group * 4
            let harmonic offset = match index + offset < Array.length partials with | true -> uint32 (fst partials[index + offset]) | false -> 0u
            let coefficient offset = match index + offset < Array.length partials with | true -> snd partials[index + offset] | false -> 0.0f
            harmonics[group] <- Vector128.Create(harmonic 0, harmonic 1, harmonic 2, harmonic 3)
            coefficients[group] <- Vector128.Create(coefficient 0, coefficient 1, coefficient 2, coefficient 3)

        struct (harmonics, coefficients)

    /// <summary>
    /// The sum of a shape at a phase for a frequency that moves, four partials at a time without building the partial arrays.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single, bit for bit the sum of the partials of the frequency.</returns>
    let private shapeSumLanesAt shape rate frequency steps =
        let (SampleRate.Hertz hertz) = rate
        let delta = abs frequency / float hertz
        let highest = match delta <= 0.0 with | true -> 0 | false -> max 1 (int (Math.Floor(0.45 / delta)))

        let sawLane partial =
            match partial <= highest with
            | true -> uint32 partial, sawPartialCoefficient partial delta
            | false -> 0u, 0.0f

        let triangleLane order =
            let partial = 2 * order + 1
            match partial <= highest with
            | true -> uint32 partial, trianglePartialCoefficient order delta
            | false -> 0u, 0.0f

        let reduce acc =
            (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))

        let stepVector = Vector128.Create (steps + 0u)

        match shape with
        | AdditiveShape.AdditiveSaw ->
            let rec groups index acc =
                match index < highest with
                | false -> reduce acc
                | true ->
                    let (h0, c0) = sawLane (index + 1)
                    let (h1, c1) = sawLane (index + 2)
                    let (h2, c2) = sawLane (index + 3)
                    let (h3, c3) = sawLane (index + 4)
                    let harmonics = Vector128.Create(h0, h1, h2, h3)
                    let coefficients = Vector128.Create(c0, c1, c2, c3)
                    let terms = fastSineLanes (Vector128.Multiply(harmonics, stepVector)) * coefficients
                    groups (index + 4) (acc + terms)

            groups 0 Vector128<float32>.Zero
        | AdditiveShape.AdditiveTriangle ->
            let orders = (highest - 1) / 2

            let rec groups index acc =
                match index <= orders with
                | false -> reduce acc
                | true ->
                    let (h0, c0) = triangleLane index
                    let (h1, c1) = triangleLane (index + 1)
                    let (h2, c2) = triangleLane (index + 2)
                    let (h3, c3) = triangleLane (index + 3)
                    let harmonics = Vector128.Create(h0, h1, h2, h3)
                    let coefficients = Vector128.Create(c0, c1, c2, c3)
                    let terms = fastSineLanes (Vector128.Multiply(harmonics, stepVector)) * coefficients
                    groups (index + 4) (acc + terms)

            groups 0 Vector128<float32>.Zero
        | AdditiveShape.AdditivePulse dutySteps ->
            let dutyVector = Vector128.Create (dutySteps + 0u)

            let rec groups index rising falling =
                match index < highest with
                | false -> -reduce rising + reduce falling + float32 (2.0 * float dutySteps / stepsPerTurn - 1.0)
                | true ->
                    let (h0, c0) = sawLane (index + 1)
                    let (h1, c1) = sawLane (index + 2)
                    let (h2, c2) = sawLane (index + 3)
                    let (h3, c3) = sawLane (index + 4)
                    let harmonics = Vector128.Create(h0, h1, h2, h3)
                    let coefficients = Vector128.Create(c0, c1, c2, c3)
                    let phases = Vector128.Multiply(harmonics, stepVector)
                    let rise = fastSineLanes phases * coefficients
                    let fall = fastSineLanes (Vector128.Subtract(phases, Vector128.Multiply(harmonics, dutyVector))) * coefficients
                    groups (index + 4) (rising + rise) (falling + fall)

            groups 0 Vector128<float32>.Zero Vector128<float32>.Zero

    /// <summary>
    /// The sum of a shape at a phase, one partial at a time: two readings of the saw sum and its mean for a pulse.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="partials">The saw partials of a saw or a pulse, the odd partials of a triangle.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    let private shapeSumNumbers shape partials steps =
        match shape with
        | AdditiveShape.AdditiveSaw
        | AdditiveShape.AdditiveTriangle -> sumNumbers partials steps
        | AdditiveShape.AdditivePulse dutySteps ->
            let rising = sumNumbers partials steps
            let falling = sumNumbers partials (steps - dutySteps)
            let mean = float32 (2.0 * float dutySteps / stepsPerTurn - 1.0)
            -rising + falling + mean

    /// <summary>
    /// The sum of a shape at a phase, four partials at a time: two lane readings of the saw sum and its mean for a pulse.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="partials">The saw partials of a saw or a pulse, the odd partials of a triangle.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    let private shapeSumLanes shape partials steps =
        match shape with
        | AdditiveShape.AdditiveSaw
        | AdditiveShape.AdditiveTriangle -> sumLanes partials steps
        | AdditiveShape.AdditivePulse dutySteps ->
            let rising = sumLanes partials steps
            let falling = sumLanes partials (steps - dutySteps)
            let mean = float32 (2.0 * float dutySteps / stepsPerTurn - 1.0)
            -rising + falling + mean

    /// <summary>
    /// The sum of a shape at a phase from partials already built, in single, for filling tables.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="partials">The saw partials of a saw or a pulse, the odd partials of a triangle.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    let sumOfPartials shape partials steps = shapeSumNumbers shape partials steps

    /// <summary>
    /// The value of an additive oscillator at a phase, as the note's sum gives it, in single.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum at the phase.</returns>
    let number shape rate frequency steps =
        float (shapeSumNumbers shape (partialsOf shape rate frequency) steps)

    /// <summary>
    /// The frequency of the sample at an index of a frequency that is held or sweeping.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <param name="clock">The clock of the first sample.</param>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The frequency in hertz.</returns>
    let private frequencyAt frequency clock index =
        match frequency with
        | PartialFrequency.Steady steady -> steady / 1.0<hertz>
        | PartialFrequency.Sweeping ramp -> Ramp.valueAt ramp (clock + int64 index * 1L<sample>)

    /// <summary>
    /// The increments of a block whose frequency is held or sweeping.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency.</param>
    /// <param name="clock">The clock of the first sample.</param>
    /// <param name="count">The number of samples.</param>
    /// <returns>The steps the phase advances after each sample.</returns>
    let private incrementsOf rate frequency clock count =
        match frequency with
        | PartialFrequency.Steady steady ->
            let (Phase.Phase increment) = PhaseIncrement.ofFrequency rate steady
            Array.create count increment
        | PartialFrequency.Sweeping _ ->
            Array.init count (fun index ->
                let hertz = frequencyAt frequency clock index * 1.0<hertz>
                let (Phase.Phase increment) = PhaseIncrement.ofFrequency rate hertz
                increment)

    /// <summary>
    /// The phases of a block from its start phase and its increments.
    /// </summary>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="increments">The steps the phase advances after each sample.</param>
    /// <returns>The phase of each sample, and the phase of the sample after the last, as the last element.</returns>
    let private phasesOf phase increments =
        let (Phase.Phase startSteps) = phase
        Array.scan (fun steps increment -> steps + increment) startSteps increments

    /// <summary>
    /// How a block is filled: one partial at a time, or four at a time.
    /// </summary>
    [<Struct>]
    type private Form =
        | ByNumbers
        | ByLanes

    /// <summary>
    /// The sum of a shape at a phase in one of the two forms.
    /// </summary>
    /// <param name="form">The form.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="partials">The partials.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The sum in single.</returns>
    let private shapeSum form shape partials steps =
        match form with
        | ByNumbers -> shapeSumNumbers shape partials steps
        | ByLanes -> shapeSumLanes shape partials steps

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is held or sweeping, and returns the phase of the sample
    /// after the last.
    /// </summary>
    /// <param name="form">The form that fills the block.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="clock">The clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let private fill form shape rate frequency phase clock (target: Span<float32>) =
        let count = target.Length
        let increments = incrementsOf rate frequency clock count
        let phases = phasesOf phase increments
        let heldPartial =
            match frequency with
            | PartialFrequency.Steady steady -> Some(partialsOf shape rate (steady / 1.0<hertz>))
            | PartialFrequency.Sweeping _ -> None

        match form, heldPartial with
        | ByLanes, Some held ->
            let struct (harmonics, coefficients) = laneTables held
            let (Phase.Phase startSteps) = phase
            let increment = match count > 0 with | true -> increments[0] | false -> 0u
            let stepVector = Vector128.Create startSteps
            let advanceVector = Vector128.Create increment
            let phaseVectors = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, stepVector))
            let advances = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, advanceVector))

            match shape with
            | AdditiveShape.AdditiveSaw
            | AdditiveShape.AdditiveTriangle ->
                let reduce acc =
                    (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))

                let rec sumFrom group acc =
                    match group + 1 < Array.length harmonics with
                    | true ->
                        let lowPhase = Array.get phaseVectors group
                        let highPhase = Array.get phaseVectors (group + 1)
                        let phases = Vector256.Create(lowPhase, highPhase)
                        let coefficientsPair = Vector256.Create(Array.get coefficients group, Array.get coefficients (group + 1))
                        let terms = fastSineLanes256 phases * coefficientsPair
                        phaseVectors[group] <- lowPhase + Array.get advances group
                        phaseVectors[group + 1] <- highPhase + Array.get advances (group + 1)
                        sumFrom (group + 2) ((acc + terms.GetLower()) + terms.GetUpper())
                    | false ->
                        match group < Array.length harmonics with
                        | true ->
                            let phaseVector = Array.get phaseVectors group
                            let terms = fastSineLanes phaseVector * Array.get coefficients group
                            phaseVectors[group] <- phaseVector + Array.get advances group
                            acc + terms
                        | false -> acc

                for index in 0 .. count - 1 do
                    target[index] <- reduce (sumFrom 0 Vector128<float32>.Zero)
            | AdditiveShape.AdditivePulse dutySteps ->
                let dutyVector = Vector128.Create (dutySteps + 0u)
                let dutyHarmonics = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, dutyVector))
                let mean = float32 (2.0 * float dutySteps / stepsPerTurn - 1.0)

                let reduce acc =
                    (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))

                let rec sumPulse group rising falling =
                    match group + 1 < Array.length harmonics with
                    | true ->
                        let lowPhase = Array.get phaseVectors group
                        let highPhase = Array.get phaseVectors (group + 1)
                        let phases = Vector256.Create(lowPhase, highPhase)
                        let coefficientsPair = Vector256.Create(Array.get coefficients group, Array.get coefficients (group + 1))
                        let dutyPair = Vector256.Create(Array.get dutyHarmonics group, Array.get dutyHarmonics (group + 1))
                        let riseTerms = fastSineLanes256 phases * coefficientsPair
                        let fallTerms = fastSineLanes256 (Vector256.Subtract(phases, dutyPair)) * coefficientsPair
                        phaseVectors[group] <- lowPhase + Array.get advances group
                        phaseVectors[group + 1] <- highPhase + Array.get advances (group + 1)
                        sumPulse (group + 2) ((rising + riseTerms.GetLower()) + riseTerms.GetUpper()) ((falling + fallTerms.GetLower()) + fallTerms.GetUpper())
                    | false ->
                        match group < Array.length harmonics with
                        | true ->
                            let phaseVector = Array.get phaseVectors group
                            let coefficient = Array.get coefficients group
                            let rise = fastSineLanes phaseVector * coefficient
                            let fall = fastSineLanes (Vector128.Subtract(phaseVector, Array.get dutyHarmonics group)) * coefficient
                            phaseVectors[group] <- phaseVector + Array.get advances group
                            sumPulse (group + 1) (rising + rise) (falling + fall)
                        | false -> rising, falling

                for index in 0 .. count - 1 do
                    let rising, falling = sumPulse 0 Vector128<float32>.Zero Vector128<float32>.Zero
                    target[index] <- -reduce rising + reduce falling + mean
        | ByLanes, None ->
            for index in 0 .. count - 1 do
                target[index] <- shapeSumLanesAt shape rate (frequencyAt frequency clock index) phases[index]
        | _ ->
            for index in 0 .. count - 1 do
                let partials =
                    match heldPartial with
                    | Some held -> held
                    | None -> partialsOf shape rate (frequencyAt frequency clock index)

                target[index] <- shapeSum form shape partials phases[index]

        Phase.ofSteps phases[count]

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is a signal, and returns the phase of the sample after
    /// the last.
    /// </summary>
    /// <param name="form">The form that fills the block.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let private fillDriven form shape rate (frequencies: ReadOnlyMemory<float32>) phase (target: Span<float32>) =
        let count = target.Length
        let span = frequencies.Span
        let first = match count > 0 with | true -> span[0] | false -> 0.0f
        let mutable constant = count > 0
        let mutable scan = 1
        while scan < count && constant do
            constant <- span[scan] = first
            scan <- scan + 1

        match form, constant with
        | ByLanes, true ->
            let partials = partialsOf shape rate (float span[0])
            let struct (harmonics, coefficients) = laneTables partials
            let (Phase.Phase startSteps) = phase
            let (Phase.Phase increment) = PhaseIncrement.ofSignal rate span[0]
            let stepVector = Vector128.Create startSteps
            let advanceVector = Vector128.Create increment
            let phaseVectors = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, stepVector))
            let advances = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, advanceVector))

            match shape with
            | AdditiveShape.AdditiveSaw
            | AdditiveShape.AdditiveTriangle ->
                let reduce acc =
                    (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))

                let rec sumFrom group acc =
                    match group + 1 < Array.length harmonics with
                    | true ->
                        let lowPhase = Array.get phaseVectors group
                        let highPhase = Array.get phaseVectors (group + 1)
                        let phases = Vector256.Create(lowPhase, highPhase)
                        let coefficientsPair = Vector256.Create(Array.get coefficients group, Array.get coefficients (group + 1))
                        let terms = fastSineLanes256 phases * coefficientsPair
                        phaseVectors[group] <- lowPhase + Array.get advances group
                        phaseVectors[group + 1] <- highPhase + Array.get advances (group + 1)
                        sumFrom (group + 2) ((acc + terms.GetLower()) + terms.GetUpper())
                    | false ->
                        match group < Array.length harmonics with
                        | true ->
                            let phaseVector = Array.get phaseVectors group
                            let terms = fastSineLanes phaseVector * Array.get coefficients group
                            phaseVectors[group] <- phaseVector + Array.get advances group
                            acc + terms
                        | false -> acc

                for index in 0 .. count - 1 do
                    target[index] <- reduce (sumFrom 0 Vector128<float32>.Zero)
            | AdditiveShape.AdditivePulse dutySteps ->
                let dutyVector = Vector128.Create (dutySteps + 0u)
                let dutyHarmonics = Array.init (Array.length harmonics) (fun group -> Vector128.Multiply(Array.get harmonics group, dutyVector))
                let mean = float32 (2.0 * float dutySteps / stepsPerTurn - 1.0)

                let reduce acc =
                    (Vector128.GetElement(acc, 0) + Vector128.GetElement(acc, 2)) + (Vector128.GetElement(acc, 1) + Vector128.GetElement(acc, 3))

                let rec sumPulse group rising falling =
                    match group + 1 < Array.length harmonics with
                    | true ->
                        let lowPhase = Array.get phaseVectors group
                        let highPhase = Array.get phaseVectors (group + 1)
                        let phases = Vector256.Create(lowPhase, highPhase)
                        let coefficientsPair = Vector256.Create(Array.get coefficients group, Array.get coefficients (group + 1))
                        let dutyPair = Vector256.Create(Array.get dutyHarmonics group, Array.get dutyHarmonics (group + 1))
                        let riseTerms = fastSineLanes256 phases * coefficientsPair
                        let fallTerms = fastSineLanes256 (Vector256.Subtract(phases, dutyPair)) * coefficientsPair
                        phaseVectors[group] <- lowPhase + Array.get advances group
                        phaseVectors[group + 1] <- highPhase + Array.get advances (group + 1)
                        sumPulse (group + 2) ((rising + riseTerms.GetLower()) + riseTerms.GetUpper()) ((falling + fallTerms.GetLower()) + fallTerms.GetUpper())
                    | false ->
                        match group < Array.length harmonics with
                        | true ->
                            let phaseVector = Array.get phaseVectors group
                            let coefficient = Array.get coefficients group
                            let rise = fastSineLanes phaseVector * coefficient
                            let fall = fastSineLanes (Vector128.Subtract(phaseVector, Array.get dutyHarmonics group)) * coefficient
                            phaseVectors[group] <- phaseVector + Array.get advances group
                            sumPulse (group + 1) (rising + rise) (falling + fall)
                        | false -> rising, falling

                for index in 0 .. count - 1 do
                    let rising, falling = sumPulse 0 Vector128<float32>.Zero Vector128<float32>.Zero
                    target[index] <- -reduce rising + reduce falling + mean

            Phase.ofSteps (startSteps + uint32 count * increment)
        | ByLanes, false ->
            let increments = Array.zeroCreate<uint32> count

            for index in 0 .. count - 1 do
                let (Phase.Phase increment) = PhaseIncrement.ofSignal rate span[index]
                increments[index] <- increment

            let phases = phasesOf phase increments

            for index in 0 .. count - 1 do
                target[index] <- shapeSumLanesAt shape rate (float span[index]) phases[index]

            Phase.ofSteps phases[count]
        | _ ->
            let increments = Array.zeroCreate<uint32> count

            for index in 0 .. count - 1 do
                let (Phase.Phase increment) = PhaseIncrement.ofSignal rate span[index]
                increments[index] <- increment

            let phases = phasesOf phase increments

            for index in 0 .. count - 1 do
                let partials = partialsOf shape rate (float span[index])
                target[index] <- shapeSum form shape partials phases[index]

            Phase.ofSteps phases[count]

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is held or sweeping, one partial at a time: the oracle of
    /// the lane form.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="clock">The clock of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let fillNumbers shape rate frequency phase clock target = fill ByNumbers shape rate frequency phase clock target

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is held or sweeping, four partials at a time.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="clock">The clock of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as fillNumbers gives it.</returns>
    let fillLanes shape rate frequency phase clock target = fill ByLanes shape rate frequency phase clock target

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is a signal, one partial at a time: the oracle of the
    /// lane form.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let fillDrivenNumbers shape rate frequencies phase target = fillDriven ByNumbers shape rate frequencies phase target

    /// <summary>
    /// Fills a block with an additive oscillator whose frequency is a signal, four partials at a time.
    /// </summary>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes shape rate frequencies phase target = fillDriven ByLanes shape rate frequencies phase target
