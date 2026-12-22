namespace Fonia.Patch

open System.Globalization
open Fonia.Kernels
open Fonia.Primitives

module Print =

    /// <summary>
    /// Formats a single-precision number as its shortest round-trip decimal text.
    /// </summary>
    /// <param name="real">The number.</param>
    /// <returns>The text.</returns>
    let private formatReal32 real =
        match real with
        | Real32.Real32 value -> value.ToString("R", CultureInfo.InvariantCulture)

    /// <summary>
    /// Formats a double-precision number as its shortest round-trip decimal text.
    /// </summary>
    /// <param name="real">The number.</param>
    /// <returns>The text.</returns>
    let private formatReal64 real =
        match real with
        | Real64.Real64 value -> value.ToString("R", CultureInfo.InvariantCulture)

    /// <summary>
    /// Formats a line as its start and end time in seconds and value.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>The text.</returns>
    let private formatLine line =
        match line with
        | { Line.StartTime = startTime
            StartValue = startValue
            EndTime = endTime
            EndValue = endValue } ->
            $"{formatReal64 startTime}s:{formatReal64 startValue}..{formatReal64 endTime}s:{formatReal64 endValue}"

    /// <summary>
    /// Formats the character of a name with its escape when the form requires one.
    /// </summary>
    /// <param name="character">The character.</param>
    /// <returns>The character, or a backslash and the character.</returns>
    let private escapeCharacter character =
        match character with
        | '\\' -> "\\\\"
        | '"' -> "\\\""
        | other -> string other

    /// <summary>
    /// Formats a key as a quoted name and an optional copy number.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <returns>The text.</returns>
    let private formatKey key =
        match key with
        | NodeKey.NodeKey(name, copy) ->
            let quoted = $"\"{String.collect escapeCharacter name}\""
            let copyText = copy.ToString(CultureInfo.InvariantCulture)
            match copy > 0 with
            | true -> $"{quoted}#{copyText}"
            | false -> quoted

    /// <summary>
    /// The printed name of a role.
    /// </summary>
    /// <param name="role">The role.</param>
    /// <returns>The role's case name in lower case words joined by hyphens.</returns>
    let private roleName role =
        match role with
        | Level -> "level"
        | Factor -> "factor"
        | Depth -> "depth"
        | ModulationIndex -> "modulation-index"
        | Frequency -> "frequency"
        | FrequencyFrom -> "frequency-from"
        | FrequencyTo -> "frequency-to"
        | LevelFrom -> "level-from"
        | LevelTo -> "level-to"
        | ValueFrom -> "value-from"
        | ValueTo -> "value-to"
        | OctaveSpan -> "octave-span"
        | StartSteps -> "start-steps"
        | AudioInput -> "audio-input"

    /// <summary>
    /// Formats a tuning as a steady frequency, a sweep or a driven pitch.
    /// </summary>
    /// <param name="tuning">The tuning.</param>
    /// <returns>The text.</returns>
    let private formatTuning tuning =
        match tuning with
        | Tuning.Steady hertz -> $"{formatReal64 hertz}Hz"
        | Tuning.Sweeping line -> $"sweep {formatLine line}"
        | Tuning.Driven -> "driven"

    /// <summary>
    /// Formats a loudness as a constant level or a moving level.
    /// </summary>
    /// <param name="loudness">The loudness.</param>
    /// <returns>The text.</returns>
    let private formatLoudness loudness =
        match loudness with
        | Loudness.Constant level -> formatReal32 level
        | Loudness.Moving line -> $"moving {formatLine line}"

    /// <summary>
    /// Formats one partial of a bank.
    /// </summary>
    /// <param name="partial">The partial.</param>
    /// <returns>The text.</returns>
    let private formatPartial partial =
        let startSteps = partial.StartSteps.ToString(CultureInfo.InvariantCulture)
        $"partial {formatTuning partial.Tuning} level {formatLoudness partial.Loudness} phase {startSteps}"

    /// <summary>
    /// Formats one segment of an envelope.
    /// </summary>
    /// <param name="segment">The segment.</param>
    /// <returns>The text.</returns>
    let private formatSegment segment =
        match segment with
        | { TimedSegment.StartTime = startTime
            EndTime = endTime
            Movement = movement } ->
            let start = $"{formatReal64 startTime}s"
            let finish = $"{formatReal64 endTime}s"

            match movement with
            | Movement.Straight(startValue, endValue) ->
                $"straight {start}..{finish} {formatReal64 startValue} to {formatReal64 endValue}"
            | Movement.Exponential(startValue, octaves) ->
                $"exponential {start}..{finish} {formatReal64 startValue} by {formatReal64 octaves} octaves"

    /// <summary>
    /// Formats the response of a biquad as its kind's name and its parameters.
    /// </summary>
    /// <param name="response">The response.</param>
    /// <returns>The text.</returns>
    let private formatResponse response =
        match response with
        | BiquadResponse.Lowpass(cutOff, quality) -> $"lowpass {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.Highpass(cutOff, quality) -> $"highpass {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.BandpassSkirt(cutOff, quality) ->
            $"bandpass-skirt {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.BandpassPeak(cutOff, quality) ->
            $"bandpass-peak {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.Notch(cutOff, quality) -> $"notch {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.Allpass(cutOff, quality) -> $"allpass {formatReal64 cutOff}Hz quality {formatReal64 quality}"
        | BiquadResponse.Peaking(cutOff, quality, gainDb) ->
            $"peaking {formatReal64 cutOff}Hz quality {formatReal64 quality} gain {formatReal64 gainDb}dB"
        | BiquadResponse.Lowshelf(cutOff, gainDb) -> $"lowshelf {formatReal64 cutOff}Hz gain {formatReal64 gainDb}dB"
        | BiquadResponse.Highshelf(cutOff, gainDb) -> $"highshelf {formatReal64 cutOff}Hz gain {formatReal64 gainDb}dB"

    /// <summary>
    /// Formats the output of a state-variable filter as its name.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The text.</returns>
    let private formatStateVariableOutput output =
        match output with
        | LowPassOutput -> "lowpass"
        | BandPassOutput -> "bandpass"
        | HighPassOutput -> "highpass"

    /// <summary>
    /// Formats the text of a primitive, without its index or its sources.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The text.</returns>
    let private formatPrim prim =
        match prim with
        | Prim.ModulatedDelay(key, least, greatest) ->
            $"modulated-delay {formatKey key} {formatReal64 least}..{formatReal64 greatest} seconds"
        | Prim.SampleSource clip ->
            $"sample-source {(Clip.rate clip).ToString(CultureInfo.InvariantCulture)}Hz {(Clip.length clip).ToString(CultureInfo.InvariantCulture)} samples"
        | Prim.Biquad(key, response) -> $"biquad {formatKey key} {formatResponse response}"
        | Prim.OnePole(key, hertz) -> $"one-pole {formatKey key} cut-off {formatReal32 hertz} hertz"
        | Prim.StateVariableFilter(key, output, quality) ->
            $"state-variable {formatKey key} {formatStateVariableOutput output} quality {formatReal64 quality}"
        | Prim.Shaper curve ->
            let shape =
                match curve with
                | HyperbolicTangentCurve -> "hyperbolic-tangent"
                | RationalCurve -> "rational"
                | CubicCurve -> "cubic"
                | HardClipCurve -> "hard-clip"

            $"shaper {shape}"
        | Prim.Quantiser bits -> $"quantiser {bits.ToString(CultureInfo.InvariantCulture)} bits"
        | Prim.StringLoop(key, read, loss, decay, lowest) ->
            let reading =
                match read with
                | ReadLinear -> "linear"
                | ReadCubic -> "cubic"

            $"string {formatKey key} {reading} loss {formatReal32 loss} decay {formatReal32 decay} lowest {formatReal32 lowest} hertz"
        | Prim.ShapedString(key, read, loss, decay, lowest, drive) ->
            let reading =
                match read with
                | ReadLinear -> "linear"
                | ReadCubic -> "cubic"

            $"saturating string {formatKey key} {reading} loss {formatReal32 loss} decay {formatReal32 decay} lowest {formatReal32 lowest} hertz drive {formatReal32 drive}"
        | Prim.BowedString(key, read, loss, decay, lowest, place, contrast, slip) ->
            let reading =
                match read with
                | ReadLinear -> "linear"
                | ReadCubic -> "cubic"

            $"bowed string {formatKey key} {reading} loss {formatReal32 loss} decay {formatReal32 decay} lowest {formatReal32 lowest} hertz place {formatReal32 place} contrast {formatReal32 contrast} slip {formatReal32 slip}"
        | Prim.Pickup(key, read, position, response, lowest) ->
            let reading =
                match read with
                | ReadLinear -> "linear"
                | ReadCubic -> "cubic"

            let responding =
                match response with
                | Displacement -> "displacement"
                | Velocity -> "velocity"

            $"pickup {formatKey key} {reading} {responding} at {formatReal32 position} lowest {formatReal32 lowest} hertz"
        | Prim.ModalBank(key, modes) ->
            let each { ModeSetting.ModeFrequency = frequency; ModeDecaySeconds = decay; ModeGain = gain } =
                $"{formatReal32 frequency} hertz {formatReal32 decay} seconds gain {formatReal32 gain}"

            let listed = modes |> List.map each |> String.concat "; "

            $"modal-bank {formatKey key} {listed}"
        | Prim.Hold(key, period) ->
            $"hold {formatKey key} every {formatReal64 period} seconds"
        | Prim.LevelFollower(key, form, attack, release) ->
            let shape =
                match form with
                | FollowerForm.Decoupled -> "decoupled"
                | FollowerForm.Branching -> "branching"

            $"level-follower {formatKey key} {shape} attack {formatReal32 attack} release {formatReal32 release}"
        | Prim.GainCurve(threshold, ratio, knee) ->
            let shownRatio =
                match ratio with
                | RatioSetting.Finite value -> formatReal32 value
                | RatioSetting.Limiting -> "limiting"

            $"gain-curve threshold {formatReal32 threshold} ratio {shownRatio} knee {formatReal32 knee}"
        | Prim.DecibelLevel -> "decibel-level"
        | Prim.DecibelGain -> "decibel-gain"
        | Prim.Input port -> $"input {port.ToString(CultureInfo.InvariantCulture)}"
        | Prim.ParameterPort(name, role, defaultValue) ->
            let quoted = $"\"{String.collect escapeCharacter name}\""
            $"parameter {quoted} role {roleName role} default {formatReal32 defaultValue}"
        | Prim.Flow expression -> $"flow {Fonia.Flow.FlowEncoding.hash expression}"
        | Prim.Constant value -> $"constant {formatReal32 value}"
        | Prim.Ramp line -> $"ramp {formatLine line}"
        | Prim.Noise key ->
            let first = key.First.ToString(CultureInfo.InvariantCulture)
            let second = key.Second.ToString(CultureInfo.InvariantCulture)
            $"noise {first}/{second}"
        | Prim.Envelope segments ->
            let shown = segments |> List.map formatSegment |> String.concat "; "
            $"envelope [{shown}]"
        | Prim.Gain factor -> $"gain {formatReal32 factor}"
        | Prim.RampedGain line -> $"ramped-gain {formatLine line}"
        | Prim.Multiply -> "multiply"
        | Prim.Add -> "add"
        | Prim.AmplitudeModulate depth -> $"amplitude-modulate {formatReal32 depth}"
        | Prim.Sine(key, tuning) -> $"sine {formatKey key} {formatTuning tuning}"
        | Prim.Operator(key, tuning, index) ->
            $"operator {formatKey key} {formatTuning tuning} index {formatReal32 index}"
        | Prim.Saw(key, tuning) -> $"saw {formatKey key} {formatTuning tuning}"
        | Prim.Pulse(key, steps, tuning) ->
            $"pulse {formatKey key} duty {steps.ToString(CultureInfo.InvariantCulture)} {formatTuning tuning}"
        | Prim.Triangle(key, tuning) -> $"triangle {formatKey key} {formatTuning tuning}"
        | Prim.AdditiveWave(key, shape, tuning) ->
            let shapeText =
                match shape with
                | AdditiveShape.AdditiveSaw -> "saw"
                | AdditiveShape.AdditivePulse steps -> $"pulse duty {steps.ToString(CultureInfo.InvariantCulture)}"
                | AdditiveShape.AdditiveTriangle -> "triangle"

            $"additive-{shapeText} {formatKey key} {formatTuning tuning}"
        | Prim.Bank(key, partials) ->
            let shown = partials |> List.map formatPartial |> String.concat "; "
            $"bank {formatKey key} [{shown}]"
        | Prim.Delay(key, seconds) -> $"delay {formatKey key} {formatReal64 seconds} seconds"

    /// <summary>
    /// Formats one node of a patch with its index and its sources.
    /// </summary>
    /// <param name="index">The index of the node.</param>
    /// <param name="node">The node.</param>
    /// <returns>The line.</returns>
    let private nodeLine index node =
        let prefix = $"{string index}: {formatPrim node.Prim}"

        match node.Sources with
        | [] -> prefix
        | sources ->
            let shown = sources |> List.map (fun source -> source.ToString(CultureInfo.InvariantCulture)) |> String.concat ", "
            $"{prefix} <- {shown}"

    /// <summary>
    /// The text form of a patch, fixed by `PrintTests`.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The text, lines separated by a line feed and none after the last.</returns>
    let patch patch =
        Pass.run
            { Start = fun inputs -> inputs, []
              Visit = fun (inputs, lines) index node -> inputs, nodeLine index node :: lines
              Finish = fun (inputs, lines) outputs ->
                  let shown = outputs |> List.map (fun output -> output.ToString(CultureInfo.InvariantCulture)) |> String.concat " "
                  let header = $"patch inputs {inputs.ToString(CultureInfo.InvariantCulture)} outputs [{shown}]"
                  String.concat "\n" (header :: (lines |> List.rev)) }
            patch
