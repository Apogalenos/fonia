namespace Fonia.Render

open System
open Fonia.Kernels
open Fonia.Primitives

module AdditiveTables =

    /// <summary>
    /// The tables of a sample rate: 97 saw tables and 97 triangle tables, indexed from MIDI note 12.
    /// </summary>
    type Bank =
        | Bank of saw: float32[] array * triangle: float32[] array

    /// <summary>
    /// The frequency of a MIDI note number in the standard tuning.
    /// </summary>
    /// <param name="midi">The MIDI note number.</param>
    /// <returns>The frequency in hertz.</returns>
    let private frequencyOf midi = 440.0 * 2.0 ** (float (midi - 69) / 12.0)

    /// <summary>
    /// The least power of two that is at least a number.
    /// </summary>
    /// <param name="least">The number.</param>
    /// <returns>The power of two.</returns>
    let private nextPowerOfTwo least =
        let rec grow power =
            match power >= least with
            | true -> power
            | false -> grow (power * 2)
        grow 1

    /// <summary>
    /// The length of the table at a frequency: the least power of two giving the highest partial at least eight samples
    /// per cycle.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The table length in samples.</returns>
    let private tableLength rate frequency =
        let (SampleRate.Hertz hertz) = rate
        let delta = frequency / float hertz
        let highest = match delta <= 0.0 with | true -> 1 | false -> max 1 (int (Math.Floor(0.45 / delta)))
        nextPowerOfTwo (8 * highest)

    /// <summary>
    /// One table of a shape at a MIDI note, filled by the sum at the semitone's pitch with its taper.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="midi">The MIDI note number.</param>
    /// <returns>The table values.</returns>
    let private tableAt rate shape midi =
        let frequency = frequencyOf midi
        let partials = AdditiveWave.partialsOf shape rate frequency
        let length = tableLength rate frequency
        Array.init length (fun index ->
            let steps = uint32 ((uint64 index * 4294967296UL) / uint64 length)
            AdditiveWave.sumOfPartials shape partials steps)

    /// <summary>
    /// Builds the saw and triangle tables of a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <returns>The bank of tables.</returns>
    let create rate =
        let saw = Array.init 97 (fun index -> tableAt rate AdditiveShape.AdditiveSaw (12 + index))
        let triangle = Array.init 97 (fun index -> tableAt rate AdditiveShape.AdditiveTriangle (12 + index))
        Bank(saw, triangle)

    /// <summary>
    /// A table read by the cubic four-point read at a phase in steps, with wrap, in single.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The interpolated value.</returns>
    let private readTable table steps =
        let mask = Array.length table - 1
        let product = uint64 (steps + 0u) * uint64 (mask + 1)
        let index = int (product >>> 32)
        let fraction = float32 (product &&& 0xFFFFFFFFUL) * (1.0f / 4294967296.0f)
        let at offset = Array.get table ((index + offset) &&& mask)
        let p0 = at -1
        let p1 = at 0
        let p2 = at 1
        let p3 = at 2
        let a = (-p0 + 3.0f * p1 - 3.0f * p2 + p3) / 6.0f
        let b = 0.5f * p0 - p1 + 0.5f * p2
        let c = (-2.0f * p0 - 3.0f * p1 + 6.0f * p2 - p3) / 6.0f
        ((a * fraction + b) * fraction + c) * fraction + p1

    /// <summary>
    /// The tables position of a frequency: the lower table index from zero and the blend to the next.
    /// </summary>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The lower index and the blend from nothing to one.</returns>
    let private tablePosition frequency =
        let midi = 69.0 + 12.0 * Math.Log2(frequency / 440.0)
        match midi <= 12.0 with
        | true -> 0, 0.0f
        | false ->
            match midi >= 108.0 with
            | true -> 96, 0.0f
            | false ->
                let lower = int (Math.Floor midi) - 12
                let blend = float32 (midi - Math.Floor midi)
                lower, blend

    /// <summary>
    /// The value of a shape at a phase for a frequency, read from the tables with the blend of the semitone.
    /// </summary>
    /// <param name="bank">The bank of tables.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <param name="steps">The phase in steps.</param>
    /// <returns>The value in single.</returns>
    let valueAt bank shape frequency steps =
        let (Bank(saw, triangle)) = bank
        let lower, blend = tablePosition frequency
        let upper = match lower < 96 with | true -> lower + 1 | false -> 96
        let read tables tableIndex readSteps =
            let low = readTable (Array.get tables tableIndex) readSteps
            match blend with
            | 0.0f -> low
            | _ ->
                let high = readTable (Array.get tables (upper)) readSteps
                low + blend * (high - low)
        match shape with
        | AdditiveShape.AdditiveSaw -> read saw lower steps
        | AdditiveShape.AdditiveTriangle -> read triangle lower steps
        | AdditiveShape.AdditivePulse dutySteps ->
            let rising = read saw lower steps
            let falling = read saw lower (steps - dutySteps)
            let mean = float32 (2.0 * float dutySteps / 4294967296.0 - 1.0)
            -rising + falling + mean

    /// <summary>
    /// Renders a held frequency from the tables.
    /// </summary>
    /// <param name="bank">The bank of tables.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="count">The number of samples.</param>
    /// <returns>The samples in single.</returns>
    let renderHeld bank shape rate frequency phase count =
        let (Bank(saw, triangle)) = bank
        let lower, blend = tablePosition frequency
        let upper = match lower < 96 with | true -> lower + 1 | false -> 96
        let (Phase.Phase startSteps) = phase
        let (Phase.Phase increment) = PhaseIncrement.ofFrequency rate (frequency * 1.0<hertz>)

        match shape with
        | AdditiveShape.AdditiveSaw
        | AdditiveShape.AdditiveTriangle ->
            let tables = match shape with | AdditiveShape.AdditiveSaw -> saw | _ -> triangle
            let lowTable = Array.get tables lower
            let highTable = Array.get tables upper
            Array.init count (fun index ->
                let steps = startSteps + uint32 index * increment
                let low = readTable lowTable steps
                match blend with
                | 0.0f -> low
                | _ ->
                    let high = readTable highTable steps
                    low + blend * (high - low))
        | AdditiveShape.AdditivePulse dutySteps ->
            let lowTable = Array.get saw lower
            let highTable = Array.get saw upper
            let mean = float32 (2.0 * float dutySteps / 4294967296.0 - 1.0)
            Array.init count (fun index ->
                let steps = startSteps + uint32 index * increment
                let readAt table readSteps = readTable table readSteps
                let risingLow = readAt lowTable steps
                let fallingLow = readAt lowTable (steps - dutySteps)
                let rising, falling =
                    match blend with
                    | 0.0f -> risingLow, fallingLow
                    | _ ->
                        let risingHigh = readAt highTable steps
                        let fallingHigh = readAt highTable (steps - dutySteps)
                        risingLow + blend * (risingHigh - risingLow), fallingLow + blend * (fallingHigh - fallingLow)
                -rising + falling + mean)

    /// <summary>
    /// Renders a frequency signal from the tables.
    /// </summary>
    /// <param name="bank">The bank of tables.</param>
    /// <param name="shape">The shape.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample in hertz.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <returns>The samples in single.</returns>
    let renderDriven bank shape rate frequencies phase =
        let (Phase.Phase startSteps) = phase
        let increments =
            Array.map (fun frequency ->
                let (Phase.Phase increment) = PhaseIncrement.ofSignal rate frequency
                increment) frequencies
        let phases = Array.scan (fun steps increment -> steps + increment) startSteps increments
        Array.mapi (fun index frequency -> valueAt bank shape (float frequency) (Array.get phases index)) frequencies
