namespace Fonia.Synth

open System
open Fonia.Primitives
open Fonia.Patch

module Synth =

    /// <summary>
    /// Builds a steady tuning from a frequency in hertz.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The tuning.</returns>
    let private steady frequency = Tuning.Steady(Real64.ofNumber (frequency / 1.0<hertz>))

    /// <summary>
    /// Narrows a number a user typed to the single-precision number a patch carries.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The nearest single-precision number; one beyond the range becomes an infinity, which `compile` refuses.</returns>
    let private narrow value = float32 (value * 1.0)

    /// <summary>
    /// Carries a frequency in hertz.
    /// </summary>
    /// <param name="value">The number of cycles in a second.</param>
    /// <returns>The frequency, carried as given: `compile` reports one outside the range.</returns>
    let hertz value = value * 1.0<hertz>

    /// <summary>
    /// Builds a sine oscillator at a frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let sine frequency = Patch.sine (NodeKey.named "sine") (steady frequency)

    /// <summary>
    /// Builds a saw oscillator at a frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let saw frequency = Patch.saw (NodeKey.named "saw") (steady frequency)

    /// <summary>
    /// Builds a triangle oscillator at a frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let triangle frequency = Patch.triangle (NodeKey.named "triangle") (steady frequency)

    /// <summary>
    /// Builds a pulse oscillator with a duty at a frequency.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period.</param>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// A duty outside the open interval from nothing to one is carried as no steps and refused by `compile` with every other fault.
    /// </remarks>
    let pulse duty frequency = Patch.pulse (NodeKey.named "pulse") duty (steady frequency)

    /// <summary>
    /// Builds an additive saw oscillator at a frequency: the note's saw as a sum of partials.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let additiveSaw frequency = Patch.additiveSaw (NodeKey.named "additive-saw") (steady frequency)

    /// <summary>
    /// Builds an additive triangle oscillator at a frequency: the note's triangle as its sum of odd partials.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let additiveTriangle frequency = Patch.additiveTriangle (NodeKey.named "additive-triangle") (steady frequency)

    /// <summary>
    /// Builds an additive pulse oscillator with a duty at a frequency: the note's pulse as two readings of the saw sum.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period.</param>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// A duty outside the open interval from nothing to one is carried as no steps and refused by `compile` with every other fault.
    /// </remarks>
    let additivePulse duty frequency = Patch.additivePulse (NodeKey.named "additive-pulse") duty (steady frequency)

    /// <summary>
    /// Builds a sine oscillator whose frequency is a signal in hertz, the piped patch: one definition played at any pitch.
    /// </summary>
    /// <param name="pitch">The patch whose output is the frequency of each sample, such as `Synth.parameter "pitch" Frequency 440.0`.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// The phase is accumulated from the increment of each sample's frequency, held within minus and plus half the rate
    /// (docs/spec/phase-conversions.md, R4). A frequency that stays constant gives the bits of `Synth.sine` at that frequency.
    /// </remarks>
    let sineAt pitch = Operators.sequence pitch (Patch.sine (NodeKey.named "sine") Tuning.Driven)

    /// <summary>
    /// Builds a saw oscillator whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let sawAt pitch = Operators.sequence pitch (Patch.saw (NodeKey.named "saw") Tuning.Driven)

    /// <summary>
    /// Builds a triangle oscillator whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let triangleAt pitch = Operators.sequence pitch (Patch.triangle (NodeKey.named "triangle") Tuning.Driven)

    /// <summary>
    /// Builds a pulse oscillator with a duty whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period.</param>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let pulseAt duty pitch = Operators.sequence pitch (Patch.pulse (NodeKey.named "pulse") duty Tuning.Driven)

    /// <summary>
    /// Builds an additive saw oscillator whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let additiveSawAt pitch = Operators.sequence pitch (Patch.additiveSaw (NodeKey.named "additive-saw") Tuning.Driven)

    /// <summary>
    /// Builds an additive triangle oscillator whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let additiveTriangleAt pitch = Operators.sequence pitch (Patch.additiveTriangle (NodeKey.named "additive-triangle") Tuning.Driven)

    /// <summary>
    /// Builds an additive pulse oscillator with a duty whose frequency is a signal in hertz, the piped patch.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period.</param>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let additivePulseAt duty pitch = Operators.sequence pitch (Patch.additivePulse (NodeKey.named "additive-pulse") duty Tuning.Driven)

    /// <summary>
    /// Builds a signal from a flow: the value of the flow at each sample of the sound's own clock, from its start.
    /// </summary>
    /// <param name="signal">The flow, in any unit; the stage it is piped into reads it as hertz, as a ratio or as seconds.</param>
    /// <returns>The patch with no input and one output, to be given to any stage that takes a signal, such as `Synth.sawAt`.</returns>
    /// <remarks>
    /// Takes a flow of any unit; the unit is not checked here: a `Flow<'u>` erases its unit at run time and every stage of this vocabulary takes an untyped patch. Checking that a flow in hertz feeds a frequency is the work of the typed surface of phase 10 (ADR-0019), whose functions take `Flow<Hz>` where a frequency is meant and call `Synth.flow` underneath. A flow that is static takes the code of the number it is (`Synth.constant`): `compile` decides it, never the user. A move from where the parameter is now, or a flow `compile` of the flow's plan refuses, is refused by `compile` of the patch with every other fault.
    /// </remarks>
    let flow signal = Patch.flow (Fonia.Flow.Flow.expression signal)

    /// <summary>
    /// Builds a noise source of a seed on stream zero.
    /// </summary>
    /// <param name="seed">The seed.</param>
    /// <returns>The patch.</returns>
    let noise seed = Patch.noise (NoiseKey.ofSeed seed 0UL)

    /// <summary>
    /// Builds a noise source of a seed and a stream.
    /// </summary>
    /// <param name="seed">The seed.</param>
    /// <param name="stream">The stream.</param>
    /// <returns>The patch.</returns>
    let noiseStream seed stream = Patch.noise (NoiseKey.ofSeed seed stream)

    /// <summary>
    /// Builds a constant signal at a level.
    /// </summary>
    /// <param name="level">The level as a plain number, narrowed once.</param>
    /// <returns>The patch.</returns>
    let constant level = Patch.constant (narrow level)

    /// <summary>
    /// Builds a partial of an additive bank.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <param name="loudness">The loudness.</param>
    /// <param name="startSteps">The start phase.</param>
    /// <returns>The partial.</returns>
    let partial frequency loudness startSteps =
        { PartialSpec.Tuning = steady frequency
          Loudness = loudness
          StartSteps = startSteps }

    /// <summary>
    /// Builds an additive bank of partials.
    /// </summary>
    /// <param name="partials">The partials.</param>
    /// <returns>The patch.</returns>
    let bank partials = Patch.bank (NodeKey.named "bank") partials

    /// <summary>
    /// Builds a line from a start point to an end point of the render's clock.
    /// </summary>
    /// <param name="startTime">The start time in seconds.</param>
    /// <param name="endTime">The end time in seconds.</param>
    /// <param name="startValue">The start value.</param>
    /// <param name="endValue">The end value.</param>
    /// <returns>The line.</returns>
    /// <remarks>The times come first and then the values, as in `straight` and `exponential`; `compile` converts the times to samples at the render's rate.</remarks>
    let line startTime endTime startValue endValue =
        { Line.StartTime = Real64.ofNumber startTime
          StartValue = Real64.ofNumber startValue
          EndTime = Real64.ofNumber endTime
          EndValue = Real64.ofNumber endValue }

    /// <summary>
    /// Builds a straight envelope segment from a start time to an end time.
    /// </summary>
    /// <param name="startTime">The start time in seconds.</param>
    /// <param name="endTime">The end time in seconds.</param>
    /// <param name="startValue">The start value.</param>
    /// <param name="endValue">The end value.</param>
    /// <returns>The segment.</returns>
    let straight startTime endTime startValue endValue =
        { TimedSegment.StartTime = Real64.ofNumber startTime
          EndTime = Real64.ofNumber endTime
          Movement = Movement.Straight(Real64.ofNumber startValue, Real64.ofNumber endValue) }

    /// <summary>
    /// Builds an exponential envelope segment from a start time to an end time.
    /// </summary>
    /// <param name="startTime">The start time in seconds.</param>
    /// <param name="endTime">The end time in seconds.</param>
    /// <param name="startValue">The start value.</param>
    /// <param name="octaves">The octaves.</param>
    /// <returns>The segment.</returns>
    let exponential startTime endTime startValue octaves =
        { TimedSegment.StartTime = Real64.ofNumber startTime
          EndTime = Real64.ofNumber endTime
          Movement = Movement.Exponential(Real64.ofNumber startValue, Real64.ofNumber octaves) }

    /// <summary>
    /// Appends a constant gain stage after a patch.
    /// </summary>
    /// <param name="factor">The factor as a plain number, narrowed once.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let gain factor patch = Operators.sequence patch (Patch.gain (narrow factor))

    /// <summary>
    /// Appends a gain stage following a ramp after a patch.
    /// </summary>
    /// <param name="ramp">The line.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let rampedGain ramp patch = Operators.sequence patch (Patch.rampedGain ramp)

    /// <summary>
    /// Multiplies a patch by another patch.
    /// </summary>
    /// <param name="other">The other.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let ringModulate other patch = Operators.sequence (Operators.alongside patch other) Patch.multiply

    /// <summary>
    /// Multiplies a patch by an envelope read from the clock.
    /// </summary>
    /// <param name="segments">The segments.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let envelope segments patch = ringModulate (Patch.envelope segments) patch

    /// <summary>
    /// Amplitude-modulates a carrier patch by a modulator patch at a depth.
    /// </summary>
    /// <param name="depth">The depth as a plain number, narrowed once.</param>
    /// <param name="modulator">The modulator.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// Example: `Synth.sine (Synth.hertz 220.0) |> Synth.amplitudeModulate 0.5 (Synth.sine (Synth.hertz 5.0))`
    /// makes the piped patch the carrier and the other the modulator.
    /// </remarks>
    let amplitudeModulate depth modulator patch =
        Operators.sequence (Operators.alongside patch modulator) (Patch.amplitudeModulate (narrow depth))

    /// <summary>
    /// Makes the piped patch the modulator of a phase-modulated operator: a carrier at a frequency whose phase it moves.
    /// </summary>
    /// <param name="frequency">The frequency of the carrier operator.</param>
    /// <param name="index">The modulation index as a plain number, narrowed once.</param>
    /// <param name="modulator">The modulator.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// Example: `Synth.sine (Synth.hertz 220.0) |> Synth.modulateOperator (Synth.hertz 110.0) 0.75` reads as the sine
    /// modulating an operator at 110 hertz; the piped patch is the modulator, and the operator is the carrier.
    /// </remarks>
    let modulateOperator frequency index modulator =
        Operators.sequence modulator (Patch.operator (NodeKey.named "operator") (steady frequency) (narrow index))

    /// <summary>
    /// Makes the piped patch the modulator of a phase-modulated operator whose carrier's frequency is a signal in hertz.
    /// </summary>
    /// <param name="pitch">The patch whose output is the carrier's frequency of each sample.</param>
    /// <param name="index">The modulation index as a plain number, narrowed once.</param>
    /// <param name="modulator">The modulator.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// Example: `Synth.sine (Synth.hertz 220.0) |> Synth.modulateOperatorAt (Synth.parameter "pitch" Frequency 110.0) 0.75`.
    /// </remarks>
    let modulateOperatorAt pitch index modulator =
        Operators.sequence
            (Operators.alongside modulator pitch)
            (Patch.operator (NodeKey.named "operator") Tuning.Driven (narrow index))

    /// <summary>
    /// Adds another patch to a patch, the piped patch first.
    /// </summary>
    /// <param name="other">The other.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// Example: `Synth.sine (Synth.hertz 220.0) |> Synth.mix (Synth.saw (Synth.hertz 110.0))` adds the saw to the piped
    /// sine, the piped patch first.
    /// </remarks>
    let mix other patch = Operators.sequence (Operators.alongside patch other) Patch.add

    /// <summary>
    /// Builds a source that plays a clip from its first sample and is silent after its end.
    /// </summary>
    /// <param name="clip">The clip.</param>
    /// <returns>The patch.</returns>
    let samples clip = Patch.sampleSource clip

    /// <summary>
    /// Reads the bytes of a WAV file into one clip for each channel.
    /// </summary>
    /// <param name="bytes">The bytes of the file.</param>
    /// <returns>The clips, channel zero first, each at the rate of the file; or the reader's typed error.</returns>
    let clipsOfWav bytes =
        Fonia.Wav.WavReader.read bytes
        |> Result.map (fun wav ->
            Fonia.Wav.Recording.channels wav
            |> Array.map (Clip.ofSamples (Fonia.Wav.Recording.sampleRate wav))
            |> List.ofArray)

    /// <summary>
    /// Builds a parameter: a named source whose value is lent at render time and is the default when nothing is lent.
    /// </summary>
    /// <param name="name">The name; `compile` refuses one outside the legal form of a port's name.</param>
    /// <param name="role">What the value is for, `Frequency` for a pitch in hertz or `Level` for a gain: it gives the range of the default and of every value an event sets.</param>
    /// <param name="defaultValue">The default, a plain number narrowed once to single precision.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// The function is `Patch.parameterPort`. Two parameters of one name, role and default are one port; two defaults or two roles for one name, and a default outside the role's range, are refused by `compile`.
    /// </remarks>
    let parameter name role defaultValue = Patch.parameterPort name role (narrow defaultValue)

    let busInput = Patch.parameterPort "bus-in" AudioInput 0.0f
