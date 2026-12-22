module internal Fonia.Instruments.Synthesis

open System
open Fonia.Instruments.Circuit
open Fonia.Instruments.Waves

/// <summary>The filter envelope level of a voice at a time.</summary>
/// <param name="spec">The voice.</param>
/// <param name="t">The time in seconds from the note start.</param>
/// <returns>The level from nothing to one.</returns>
let filterEnvelopeLevel spec t =
    match spec.FilterEnvAttack <= 0.0 && spec.FilterEnvDecay <= 0.0 with
    | true -> 0.0
    | false ->
        let risen =
            match spec.FilterEnvAttack with
            | 0.0 -> 1.0
            | attack -> Math.Min(1.0, t / attack)
        match spec.FilterEnvDecay with
        | 0.0 -> risen
        | decay -> spec.FilterEnvSustain + (risen - spec.FilterEnvSustain) * Math.Exp(-(Math.Max(0.0, t - spec.FilterEnvAttack)) / decay)

/// <summary>The amplifier envelope level of a voice at a time.</summary>
/// <param name="spec">The voice.</param>
/// <param name="duration">The held length in seconds.</param>
/// <param name="t">The time in seconds from the note start.</param>
/// <returns>The level from nothing to one.</returns>
let ampEnvelopeLevel spec duration t =
    let decayTau = match spec.Decay with | 0.0 -> 1.0e-9 | decay -> decay
    let releaseTau = match spec.Release with | 0.0 -> 1.0e-9 | release -> release
    let levelBeforeRelease time =
        match time <= spec.Attack with
        | true -> match spec.Attack with | 0.0 -> 1.0 | attack -> 1.0 - Math.Exp(-5.0 * time / attack)
        | false -> spec.Sustain + (1.0 - spec.Sustain) * Math.Exp(-5.0 * (time - spec.Attack) / decayTau)
    match t <= duration with
    | true -> levelBeforeRelease t
    | false -> levelBeforeRelease duration * Math.Exp(-5.0 * (t - duration) / releaseTau)

/// <summary>The state of a state-variable filter.</summary>
type FilterState =
    {
        /// The first integrator.
        First: float
        /// The second integrator.
        Second: float
    }

/// <summary>One step of a state-variable low-pass filter.</summary>
/// <param name="cutoff">The cut-off in hertz.</param>
/// <param name="resonance">The resonance as a quality factor.</param>
/// <param name="input">The input sample.</param>
/// <param name="state">The state.</param>
/// <returns>The next state and the low-pass output.</returns>
let filterStep cutoff resonance input state =
    let g = Math.Tan(Math.PI * cutoff / sampleRate)
    let damping = 1.0 / resonance
    let a1 = 1.0 / (1.0 + g * (g + damping))
    let a2 = g * a1
    let a3 = g * a2
    let v3 = input - state.Second
    let v1 = a1 * state.First + a2 * v3
    let v2 = state.Second + a2 * state.First + a3 * v3
    ({ First = 2.0 * v1 - state.First; Second = 2.0 * v2 - state.Second }, v2)

/// <summary>Applies a state-variable low-pass filter with a cut-off at each sample.</summary>
/// <param name="cutoffs">The cut-off of each sample.</param>
/// <param name="resonance">The resonance as a quality factor.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
let applyLowPass cutoffs resonance samples =
    let step state (input, cutoff) =
        let next, output = filterStep cutoff resonance input state
        (output, next)
    Array.mapFold step { First = 0.0; Second = 0.0 } (Array.zip samples cutoffs) |> fst

/// <summary>The mono layers of a subtractive voice: every oscillator slot's unison copies, each with its level and place.</summary>
/// <param name="spec">The subtractive voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="seed">The seed of the note's drift and phase.</param>
/// <returns>The samples, level and place of each unison copy.</returns>
let subtractiveSources spec midi duration _ seed =
    let count = int ((duration + spec.Release) * sampleRate) + 2
    let frequency = midiHz midi
    let slop voice =
        match spec.SlopCents with
        | 0.0 -> 0.0
        | _ -> (unitOf (nextSeed (seed * uint64 (voice + 1))) * 2.0 - 1.0) * spec.SlopCents
    let spreadOffset voice voices =
        match voices <= 1 with
        | true -> 0.0
        | false -> (float voice / float (voices - 1)) * 2.0 - 1.0
    spec.Oscillators
    |> List.collect (fun oscillator ->
        let tuning = float (oscillator.Octave * 12 + oscillator.Semitone) * 100.0 + oscillator.DetuneCents
        [ 0 .. max 0 (oscillator.Unison - 1) ]
        |> List.map (fun voice ->
            let offset = spreadOffset voice oscillator.Unison
            let detune = tuning + offset * oscillator.UnisonCents / 2.0 + slop voice
            let sourceFrequency = frequency * detuneRatio detune
            let pan = clamp -1.0 1.0 (oscillator.Pan + offset * spec.StereoSpread)
            let level = oscillator.Level / Math.Sqrt(float oscillator.Unison)
            let startPhase =
                match oscillator.PhaseStart with
                | Some phase -> phase
                | None -> unitOf (nextSeed (seed ^^^ uint64 (voice * 7919 + 1)))
            let samples =
                match oscillator.Shape with
                | Pulse duty when oscillator.PwmDepth > 0.0 ->
                    let frequencyArray = sourceFrequencies sourceFrequency count spec.VibratoRate spec.VibratoCents spec.VibratoDelay spec.PitchDropCents spec.PitchDropSeconds
                    let (Fonia.Kernels.Phase.Phase startSteps) = Fonia.Kernels.Phase.ofSteps (uint32 (startPhase * 4294967296.0))
                    let increments =
                        Array.map (fun frequency ->
                            let (Fonia.Kernels.Phase.Phase increment) = Fonia.Primitives.PhaseIncrement.ofSignal engineRate frequency
                            increment) frequencyArray
                    let phases = Array.scan (fun steps increment -> steps + increment) startSteps increments
                    Array.mapi (fun index frequency ->
                        let t = float index / sampleRate
                        let dutyNow = clamp 0.02 0.98 (duty * (1.0 + oscillator.PwmDepth * Math.Sin(tau * oscillator.PwmRate * t)))
                        let dutySteps = uint32 (dutyNow * 4294967296.0)
                        Fonia.Render.AdditiveTables.valueAt tableBank (Fonia.Primitives.AdditiveShape.AdditivePulse dutySteps) (float frequency) (Array.get phases index) |> float) frequencyArray
                | _ when spec.VibratoCents = 0.0 && spec.PitchDropCents = 0.0 ->
                    engineHeldSourceSamples oscillator.Shape sourceFrequency startPhase count
                | _ ->
                    engineSourceSamples oscillator.Shape sourceFrequency startPhase count spec.VibratoRate spec.VibratoCents spec.VibratoDelay spec.PitchDropCents spec.PitchDropSeconds
            (samples, level, pan)))

/// <summary>The sub, noise, filter, drive and amplifier envelope applied to the summed oscillator layers of a subtractive voice.</summary>
/// <param name="spec">The subtractive voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the noise.</param>
/// <param name="dryChannels">The summed oscillator layers, one array per channel.</param>
/// <returns>The finished channels.</returns>
let finishSubtractive spec midi duration velocity seed dryChannels =
    let count = int ((duration + spec.Release) * sampleRate) + 2
    let frequency = midiHz midi
    let sub =
        match spec.SubLevel > 0.0 && spec.SubOctaves > 0.0 with
        | false -> Array.create count 0.0
        | true ->
            let subFrequency = frequency / (2.0 ** spec.SubOctaves)
            let frequencies = ReadOnlyMemory<float32>(Array.create count (float32 subFrequency))
            let samples = Array.zeroCreate count
            Fonia.Primitives.SineOscillator.fillDrivenLanes engineRate frequencies Fonia.Kernels.Phase.zero (Span<float32>(samples)) |> ignore
            samples |> Array.map (fun x -> float x * spec.SubLevel)
    let noise =
        match spec.NoiseLevel with
        | 0.0 -> Array.create count 0.0
        | _ -> noiseArray (seed ^^^ 0x9E37UL) count |> Array.map (fun x -> x * spec.NoiseLevel)
    let cutoffs =
        [| 0 .. count - 1 |]
        |> Array.map (fun index ->
            let t = float index / sampleRate
            let tracking = 2.0 ** (spec.KeyTrack * float (midi - 60) / 12.0)
            let envelope = filterEnvelopeLevel spec t
            let opening = 2.0 ** (spec.FilterEnvAmount * envelope / 12.0)
            let velocityLift = 0.75 + 0.5 * velocity
            clamp 30.0 18000.0 (spec.Cutoff * tracking * opening * velocityLift))
    let envelope =
        [| 0 .. count - 1 |]
        |> Array.map (fun index -> ampEnvelopeLevel spec duration (float index / sampleRate) * velocity)
    dryChannels
    |> Array.map (fun dry ->
        dry
        |> Array.map2 (+) sub
        |> Array.map2 (+) noise
        |> applyLowPass cutoffs spec.Resonance
        |> Array.map (fun x -> Math.Tanh(x * spec.Drive))
        |> Array.map2 (fun x gain -> x * gain) envelope)

/// <summary>Renders one note of a subtractive voice to a placed stereo arrangement of its unison copies.</summary>
/// <param name="spec">The subtractive voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the note's drift and phase.</param>
/// <returns>The two channels.</returns>
let renderSubtractiveNote spec midi duration velocity seed =
    let count = int ((duration + spec.Release) * sampleRate) + 2
    let sources = subtractiveSources spec midi duration velocity seed
    let empty = Array.create count 0.0
    let (leftDry, rightDry) =
        sources
        |> List.fold (fun (left, right) (samples, level, pan) ->
            let leftGain, rightGain = panGains pan
            let leftAdd = samples |> Array.map (fun x -> x * level * leftGain)
            let rightAdd = samples |> Array.map (fun x -> x * level * rightGain)
            (Array.map2 (+) left leftAdd, Array.map2 (+) right rightAdd)) (empty, empty)
    finishSubtractive spec midi duration velocity seed [| leftDry; rightDry |]

/// <summary>Reads a delay line at a fractional delay, silent before the start.</summary>
/// <param name="samples">The samples.</param>
/// <param name="delay">The delay in samples.</param>
/// <returns>The delayed samples.</returns>
let readDelay samples delay =
    let count = Array.length samples
    [| 0 .. count - 1 |]
    |> Array.map (fun index ->
        let position = float index - delay
        match position < 0.0 with
        | true -> 0.0
        | false ->
            let whole = int (Math.Floor position)
            let fraction = position - float whole
            match whole + 1 < count with
            | true -> samples[whole] * (1.0 - fraction) + samples[whole + 1] * fraction
            | false -> samples[whole])

/// <summary>A chorus over a mono signal: the dry signal plus a slowly swept delay.</summary>
/// <param name="depth">The delay depth in seconds.</param>
/// <param name="rate">The rate in hertz.</param>
/// <param name="amount">The mix from nothing to one.</param>
/// <param name="phaseOffset">The phase offset of the sweep.</param>
/// <param name="samples">The samples.</param>
/// <returns>The chorused samples.</returns>
let chorus depth rate amount phaseOffset samples =
    let count = Array.length samples
    let wet =
        [| 0 .. count - 1 |]
        |> Array.map (fun index ->
            let t = float index / sampleRate
            let delay = depth * sampleRate * (1.0 + Math.Sin(tau * rate * t + phaseOffset))
            let position = float index - delay
            match position < 0.0 with
            | true -> 0.0
            | false ->
                let whole = int (Math.Floor position)
                let fraction = position - float whole
                match whole + 1 < count with
                | true -> samples[whole] * (1.0 - fraction) + samples[whole + 1] * fraction
                | false -> samples[whole])
    Array.map2 (fun dry delayed -> dry + amount * delayed) samples wet

/// <summary>A multi-tap echo over a signal.</summary>
/// <param name="amount">The mix from nothing to one.</param>
/// <param name="time">The base delay time in seconds.</param>
/// <param name="samples">The samples.</param>
/// <returns>The echoed samples.</returns>
let echo amount time samples =
    let count = Array.length samples
    let taps = [ (time, 0.5); (time * 2.0, 0.25); (time * 3.0, 0.125) ]
    let wet =
        taps
        |> List.fold (fun acc (delay, gain) ->
            let delayed = readDelay samples (delay * sampleRate)
            Array.map2 (fun held fresh -> held + gain * fresh) acc delayed) (Array.create count 0.0)
    Array.map2 (fun dry held -> dry + amount * held) samples wet

/// <summary>A light room over a signal, as a cloud of decaying early reflections.</summary>
/// <param name="amount">The mix from nothing to one.</param>
/// <param name="seed">The seed of the reflection cloud.</param>
/// <param name="samples">The samples.</param>
/// <returns>The reverberant samples.</returns>
let reverb amount seed samples =
    let count = Array.length samples
    let taps =
        [| 0 .. 31 |]
        |> Array.map (fun index ->
            let delay = 0.008 + unitOf (nextSeed (seed * uint64 (index + 1))) * 0.5
            let gain = Math.Exp(-2.5 * float index / 32.0) * 0.4
            (delay, gain))
    let wet =
        taps
        |> Array.fold (fun acc (delay, gain) ->
            let delayed = readDelay samples (delay * sampleRate)
            Array.map2 (fun held fresh -> held + gain * fresh) acc delayed) (Array.create count 0.0)
    Array.map2 (fun dry held -> dry + amount * held) samples wet

/// <summary>A long room over a signal, as a cloud of reflections that lingers for seconds.</summary>
/// <param name="amount">The mix from nothing to one.</param>
/// <param name="seed">The seed of the reflection cloud.</param>
/// <param name="samples">The samples.</param>
/// <returns>The reverberant samples.</returns>
let longReverb amount seed samples =
    let count = Array.length samples
    let taps =
        [| 0 .. 47 |]
        |> Array.map (fun index ->
            let delay = 0.02 + unitOf (nextSeed (seed * uint64 (index + 1))) * 1.8
            let gain = Math.Exp(-1.4 * float index / 48.0) * 0.5
            (delay, gain))
    let wet =
        taps
        |> Array.fold (fun acc (delay, gain) ->
            let delayed = readDelay samples (delay * sampleRate)
            Array.map2 (fun held fresh -> held + gain * fresh) acc delayed) (Array.create count 0.0)
    Array.map2 (fun dry held -> dry + amount * held) samples wet

/// <summary>Applies the subtractive voice's effects to a mixed phrase.</summary>
/// <param name="spec">The subtractive voice.</param>
/// <param name="left">The left channel.</param>
/// <param name="right">The right channel.</param>
/// <returns>The two channels with chorus, delay and room applied.</returns>
let applySubtractiveEffects spec left right =
    let leftChorused = match spec.ChorusAmount with | 0.0 -> left | _ -> chorus spec.ChorusDepth spec.ChorusRate spec.ChorusAmount 0.0 left
    let rightChorused = match spec.ChorusAmount with | 0.0 -> right | _ -> chorus spec.ChorusDepth spec.ChorusRate spec.ChorusAmount Math.PI right
    let leftDelayed = match spec.DelayAmount with | 0.0 -> leftChorused | _ -> echo spec.DelayAmount spec.DelayTime leftChorused
    let rightDelayed = match spec.DelayAmount with | 0.0 -> rightChorused | _ -> echo spec.DelayAmount spec.DelayTime rightChorused
    let leftReverbed = match spec.ReverbAmount with | 0.0 -> leftDelayed | _ -> reverb spec.ReverbAmount 0x51EDUL leftDelayed
    let rightReverbed = match spec.ReverbAmount with | 0.0 -> rightDelayed | _ -> reverb spec.ReverbAmount 0x51EEUL rightDelayed
    (leftReverbed, rightReverbed)

/// <summary>Renders one note of a modal voice to stereo samples.</summary>
/// <param name="voice">The modal voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the strike.</param>
/// <returns>The two channels.</returns>
/// <remarks>The modes are struck sines that each decay sixty decibels over their own seconds; the strike is a short
/// low-passed noise burst. No oscillator and no filter: the timbre is the modes' frequencies and decays alone.</remarks>
let renderModalNote voice midi duration velocity seed =
    let frequency = midiHz midi
    let count = int ((duration + 1.2) * sampleRate) + 2
    let modes =
        voice.Modes
        |> List.fold (fun acc mode ->
            let modeFrequency = frequency * mode.Ratio
            let decayTau = mode.DecaySeconds / Math.Log(1000.0)
            let ringing =
                Array.init count (fun index ->
                    let t = float index / sampleRate
                    mode.Gain * Math.Sin(tau * modeFrequency * t) * Math.Exp(-t / decayTau))
            Array.map2 (+) acc ringing) (Array.create count 0.0)
    let strike =
        match voice.StrikeNoise with
        | 0.0 -> Array.create count 0.0
        | _ ->
            let cutoffs = Array.create count voice.StrikeBrightness
            noiseArray (seed ^^^ 0x51EDUL) count
            |> Array.mapi (fun index x -> x * voice.StrikeNoise * Math.Exp(-float index / (voice.StrikeDecay * sampleRate)))
            |> applyLowPass cutoffs 0.7
    let attack =
        Array.init count (fun index ->
            let t = float index / sampleRate
            match voice.Attack <= 0.0 with
            | true -> 1.0
            | false -> 1.0 - Math.Exp(-5.0 * t / voice.Attack))
    modes
    |> Array.map2 (+) strike
    |> Array.map (fun x -> Math.Tanh(x * voice.Drive))
    |> Array.mapi (fun index x -> x * attack[index] * velocity)
    |> fun samples -> [| samples; samples |]

/// <summary>Renders one note of a string voice to stereo samples.</summary>
/// <param name="voice">The string voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the excitation.</param>
/// <returns>The two channels.</returns>
/// <remarks>The pluck is the Karplus-Strong delay line: a noise burst circulated through an averaging low-pass with a
/// damping gain (Karplus and Strong, 1983), warmed by an output low-pass. The decay and brightness come from the loop
/// itself, not from a filter envelope.</remarks>
let renderStringNote voice midi duration velocity seed =
    let frequency = midiHz midi
    let count = int ((duration + 0.8) * sampleRate) + 2
    let lineLength = max 2 (int (Math.Round(sampleRate / frequency)))
    let excitation = noiseArray seed lineLength
    let step line index =
        let position = index % lineLength
        let current = Array.get line position
        let ahead = Array.get line ((position + 1) % lineLength)
        let written = voice.Damping * 0.5 * (current + ahead)
        let nextLine = line |> Array.mapi (fun slot value -> match slot = position with | true -> written | false -> value)
        (current, nextLine)
    let (plucked, _) = Array.mapFold step excitation [| 0 .. count - 1 |]
    let cutoffs = Array.create count voice.Tone
    let warm = applyLowPass cutoffs 0.7 plucked
    let attackSamples = max 1 (int (0.001 * sampleRate))
    let envelope =
        Array.init count (fun index ->
            match index < attackSamples with
            | true -> float index / float attackSamples
            | false -> 1.0)
    warm
    |> Array.mapi (fun index x -> Math.Tanh(x * voice.Drive) * envelope[index] * velocity)
    |> fun samples -> [| samples; samples |]

/// <summary>Renders one note of an additive voice to stereo samples.</summary>
/// <param name="voice">The additive voice.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the note's start phase.</param>
/// <returns>The two channels.</returns>
/// <remarks>Each partial is a sine at a harmonic of the note with its own attack, so the harmonic content sweeps in over
/// the note with no filter anywhere; partials alternate left and right for a wide image.</remarks>
let renderAdditiveNote voice midi duration velocity seed =
    let frequency = midiHz midi
    let count = int ((duration + voice.AmpRelease) * sampleRate) + 2
    let releaseTau = match voice.AmpRelease with | 0.0 -> 1.0e-9 | release -> release
    let phases = phasesOf (unitOf seed) frequency count voice.VibratoRate voice.VibratoDepth voice.VibratoDelay 0.0 0.01
    let partialLevel partial t =
        match partial.FadeInSeconds <= 0.0 with
        | true -> 1.0
        | false -> 1.0 - Math.Exp(-5.0 * t / partial.FadeInSeconds)
    let (left, right) =
        voice.Partials
        |> List.mapi (fun position partial ->
            let pan = match position % 2 with | 0 -> -0.45 | _ -> 0.45
            let (leftGain, rightGain) = panGains pan
            let samples =
                Array.init count (fun index ->
                    let t = float index / sampleRate
                    partial.Level * Math.Sin(tau * float partial.Harmonic * phases[index]) * partialLevel partial t)
            (samples |> Array.map (fun x -> x * leftGain), samples |> Array.map (fun x -> x * rightGain)))
        |> List.fold (fun (accLeft, accRight) (leftAdd, rightAdd) ->
            (Array.map2 (+) accLeft leftAdd, Array.map2 (+) accRight rightAdd)) (Array.create count 0.0, Array.create count 0.0)
    let envelope =
        Array.init count (fun index ->
            let t = float index / sampleRate
            let attack = match voice.Attack <= 0.0 with | true -> 1.0 | false -> 1.0 - Math.Exp(-5.0 * t / voice.Attack)
            match t <= duration with
            | true -> attack
            | false -> attack * Math.Exp(-5.0 * (t - duration) / releaseTau))
    [| left |> Array.mapi (fun index x -> Math.Tanh(x * voice.Drive) * envelope[index] * velocity)
       right |> Array.mapi (fun index x -> Math.Tanh(x * voice.Drive) * envelope[index] * velocity) |]

/// <summary>The state of a biquad.</summary>
type BiquadState =
    {
        /// The input one sample back.
        PastInput: float
        /// The input two samples back.
        OlderInput: float
        /// The output one sample back.
        PastOutput: float
        /// The output two samples back.
        OlderOutput: float
    }

/// <summary>One step of a biquad with its normalised coefficients.</summary>
/// <param name="feedForward">The input coefficients, three of them.</param>
/// <param name="feedBack">The output coefficients, two of them.</param>
/// <param name="input">The input sample.</param>
/// <param name="state">The state.</param>
/// <returns>The next state and the output.</returns>
let biquadStep feedForward feedBack input state =
    let (b0, b1, b2) = feedForward
    let (a1, a2) = feedBack
    let output = b0 * input + b1 * state.PastInput + b2 * state.OlderInput - a1 * state.PastOutput - a2 * state.OlderOutput
    ({ PastInput = input; OlderInput = state.PastInput; PastOutput = output; OlderOutput = state.PastOutput }, output)

/// <summary>The coefficients of a constant-skirt high-pass biquad.</summary>
/// <param name="cutOff">The cut-off frequency in hertz.</param>
/// <param name="quality">The quality factor.</param>
/// <returns>The normalised coefficients.</returns>
let highPassCoefficients cutOff quality =
    let w0 = tau * cutOff / sampleRate
    let alpha = Math.Sin w0 / (2.0 * quality)
    let cosW0 = Math.Cos w0
    let b0 = (1.0 + cosW0) / 2.0
    let b1 = -(1.0 + cosW0)
    let b2 = (1.0 + cosW0) / 2.0
    let a0 = 1.0 + alpha
    let a1 = -2.0 * cosW0
    let a2 = 1.0 - alpha
    ((b0 / a0, b1 / a0, b2 / a0), (a1 / a0, a2 / a0))

/// <summary>Runs a biquad over samples.</summary>
/// <param name="coefficients">The coefficients.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
let runBiquad coefficients samples =
    let step state input =
        let next, output = biquadStep (fst coefficients) (snd coefficients) input state
        (output, next)
    Array.mapFold step { PastInput = 0.0; OlderInput = 0.0; PastOutput = 0.0; OlderOutput = 0.0 } samples |> fst

/// <summary>Renders a noise texture to stereo samples.</summary>
/// <param name="voice">The noise voice.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the noise.</param>
/// <returns>The two channels.</returns>
/// <remarks>Two decorrelated noise streams pass through a low-pass whose cut-off breathes slowly; no oscillator at all.</remarks>
let renderNoiseNote voice _ duration velocity seed =
    let count = int ((duration + voice.ReleaseSeconds) * sampleRate) + 2
    let releaseTau = match voice.ReleaseSeconds with | 0.0 -> 1.0e-9 | release -> release
    let movingCutoffs =
        Array.init count (fun index ->
            let t = float index / sampleRate
            let centre = (voice.BandLow + voice.BandHigh) / 2.0
            let swing = (voice.BandHigh - voice.BandLow) / 2.0 * voice.MovementDepth
            clamp 200.0 16000.0 (centre + swing * Math.Sin(tau * voice.Movement * t)))
    let envelope =
        Array.init count (fun index ->
            let t = float index / sampleRate
            let attack = match voice.Attack <= 0.0 with | true -> 1.0 | false -> 1.0 - Math.Exp(-5.0 * t / voice.Attack)
            match t <= duration with
            | true -> attack
            | false -> attack * Math.Exp(-5.0 * (t - duration) / releaseTau))
    let shape samples =
        samples
        |> runBiquad (highPassCoefficients voice.LowCut 0.7)
        |> applyLowPass movingCutoffs 0.7
        |> Array.mapi (fun index x -> x * envelope[index] * velocity)
    [| shape (noiseArray seed count); shape (noiseArray (seed + 1UL) count) |]

/// <summary>The seconds of tail a percussion hit leaves, its noise decay and reverb ring included.</summary>
/// <param name="noiseDecay">The seconds the noise burst decays over.</param>
/// <param name="reverbAmount">The reverb mix of the hit, from nothing to one.</param>
/// <returns>The tail in seconds.</returns>
let percussionTail noiseDecay reverbAmount =
    let reverbTail = match reverbAmount with | 0.0 -> 0.0 | _ -> 1.8
    max 0.7 (noiseDecay + reverbTail + 0.2)

/// <summary>Renders one percussion hit to stereo samples.</summary>
/// <param name="voice">The percussion voice.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the noise.</param>
/// <returns>The two channels.</returns>
/// <remarks>The hit is a fast-decaying noise burst through a low-pass and an optional high-pass, summed with a pitched body
/// that drops and decays; the two channels hold decorrelated noise bursts, and a reverb wash spreads the tail.</remarks>
let renderPercussionNote voice _ duration velocity seed =
    let count = int ((duration + percussionTail voice.NoiseDecay voice.ReverbAmount) * sampleRate) + 2
    let burst burstSeed =
        let filtered =
            noiseArray (burstSeed ^^^ 0xBEEFUL) count
            |> Array.mapi (fun index x -> x * voice.BurstLevel * Math.Exp(-float index / (voice.NoiseDecay * sampleRate)))
            |> applyLowPass (Array.create count voice.NoiseLowPass) 0.7
        match voice.NoiseHighPass with
        | 0.0 -> filtered
        | highPass -> runBiquad (highPassCoefficients highPass 0.7) filtered
    let tone =
        match voice.ToneLevel with
        | 0.0 -> Array.create count 0.0
        | _ ->
            let partials = partialsOf voice.ToneShape voice.TonePitch
            let phases = phasesOf 0.0 voice.TonePitch count 0.0 0.0 0.0 voice.ToneDropCents voice.ToneDropSeconds
            phases
            |> Array.map (sumAt partials)
            |> Array.mapi (fun index x -> x * voice.ToneLevel * Math.Exp(-float index / (voice.ToneDecay * sampleRate)))
    let finished channelSeed =
        burst channelSeed
        |> Array.map2 (+) tone
        |> Array.map (fun x -> Math.Tanh(x * voice.Drive) * velocity)
        |> fun dry -> match voice.ReverbAmount with | 0.0 -> dry | amount -> longReverb amount channelSeed dry
    [| finished seed; finished (seed ^^^ 0x5EEDUL) |]

/// <summary>Renders one riser sweep to stereo samples.</summary>
/// <param name="voice">The riser voice.</param>
/// <param name="midi">The MIDI note number the sweep starts from.</param>
/// <param name="duration">The seconds the sweep climbs over.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the noise.</param>
/// <returns>The two channels.</returns>
/// <remarks>The saw's pitch climbs exponentially over the note while the filter opens and the noise swells in; a mono core,
/// with the reverb tails decorrelated left and right for width.</remarks>
let renderRiserNote voice midi duration velocity seed =
    let count = int ((duration + 2.0) * sampleRate) + 2
    let startHz = midiHz midi
    let riseRatio = 2.0 ** (voice.RiseSemitones / 12.0)
    let sweepAt index = clamp 0.0 1.0 (float index / (duration * sampleRate))
    let frequencies =
        Array.init count (fun index -> float32 (startHz * (2.0 ** (Math.Log2 riseRatio * sweepAt index))))
    let startSteps = Fonia.Kernels.Phase.ofSteps (uint32 (unitOf seed * 4294967296.0))
    let source =
        Fonia.Render.AdditiveTables.renderDriven tableBank Fonia.Primitives.AdditiveShape.AdditiveSaw engineRate frequencies startSteps
        |> Array.map float
    let cutoffs =
        Array.init count (fun index -> voice.FilterStart * (2.0 ** (Math.Log2(voice.FilterEnd / voice.FilterStart) * sweepAt index)))
    let noise =
        noiseArray (seed ^^^ 0x5157UL) count
        |> Array.mapi (fun index x -> x * voice.NoiseLevel * sweepAt index)
    let envelope =
        Array.init count (fun index ->
            let t = float index / sampleRate
            let attack = match t < 0.15 with | true -> t / 0.15 | false -> 1.0
            match t <= duration with
            | true -> attack
            | false -> attack * Math.Exp(-5.0 * (t - duration) / 0.5))
    let core =
        source
        |> Array.map2 (+) noise
        |> applyLowPass cutoffs voice.Resonance
        |> Array.map (fun x -> Math.Tanh(x * voice.Drive))
        |> Array.mapi (fun index x -> x * envelope[index] * velocity)
    let channel channelSeed = match voice.ReverbAmount with | 0.0 -> core | amount -> longReverb amount channelSeed core
    [| channel seed; channel (seed ^^^ 0x5158UL) |]

/// <summary>Renders one note of a preset to its channels.</summary>
/// <param name="architecture">The preset.</param>
/// <param name="midi">The MIDI note number.</param>
/// <param name="duration">The held length in seconds before the release.</param>
/// <param name="velocity">The strength from nothing to one.</param>
/// <param name="seed">The seed of the note's randomness.</param>
/// <returns>The channels.</returns>
let renderPresetNote architecture midi duration velocity seed =
    match architecture with
    | Subtractive voice -> renderSubtractiveNote voice midi duration velocity seed
    | Modal voice -> renderModalNote voice midi duration velocity seed
    | StringPluck voice -> renderStringNote voice midi duration velocity seed
    | AdditiveMorph voice -> renderAdditiveNote voice midi duration velocity seed
    | NoiseTexture voice -> renderNoiseNote voice midi duration velocity seed
    | Percussion voice -> renderPercussionNote voice midi duration velocity seed
    | Riser voice -> renderRiserNote voice midi duration velocity seed

/// <summary>The tail of silence an architecture leaves after its last note.</summary>
/// <param name="architecture">The architecture.</param>
/// <returns>The tail in seconds.</returns>
let tailOf architecture =
    match architecture with
    | Subtractive voice -> voice.Release + 0.3
    | Modal _ -> 1.5
    | StringPluck _ -> 1.2
    | AdditiveMorph voice -> voice.AmpRelease + 0.5
    | NoiseTexture voice -> voice.ReleaseSeconds + 0.5
    | Percussion voice -> percussionTail voice.NoiseDecay voice.ReverbAmount + 0.3
    | Riser _ -> 2.3

/// <summary>The length in seconds of a preset's phrase, its last note and its tail included.</summary>
/// <param name="architecture">The voice.</param>
/// <param name="phrase">The notes.</param>
/// <returns>The length.</returns>
let phraseLength architecture phrase =
    let tail = tailOf architecture
    phrase |> List.fold (fun length played -> Math.Max(length, played.Onset + played.Duration)) 0.0 |> fun last -> last + tail + 0.3

/// <summary>Mixes a preset's phrase of notes into a stereo buffer of a length.</summary>
/// <param name="architecture">The preset.</param>
/// <param name="phrase">The notes.</param>
/// <param name="length">The buffer length in seconds.</param>
/// <returns>The two channels.</returns>
let mixPhrase architecture phrase length =
    let count = int (length * sampleRate)
    let empty = Array.create count 0.0
    let (left, right) =
        phrase
        |> List.fold (fun (left, right) played ->
            let offset = int (played.Onset * sampleRate)
            let rendered = renderPresetNote architecture played.Midi played.Duration played.Velocity (uint64 (played.Midi * 131 + offset))
            let noteLeft = rendered[0]
            let noteRight = rendered[1]
            let addInto target source =
                [| 0 .. count - 1 |]
                |> Array.map (fun index ->
                    match index >= offset && index < offset + Array.length source with
                    | true -> Array.get target index + Array.get source (index - offset)
                    | false -> Array.get target index)
            (addInto left noteLeft, addInto right noteRight)) (empty, empty)
    match architecture with
    | Subtractive voice -> applySubtractiveEffects voice left right
    | _ -> (left, right)

/// <summary>The loudness of a set of channels as an active root mean square.</summary>
/// <param name="channels">The channels.</param>
/// <returns>The active root mean square.</returns>
let activeRms channels =
    let active =
        channels
        |> Array.concat
        |> Array.filter (fun sample -> abs sample > 1.0e-4)
    match Array.length active with
    | 0 -> 0.0
    | count -> Math.Sqrt(Array.sumBy (fun sample -> sample * sample) active / float count)

/// <summary>The peak magnitude of a set of channels.</summary>
/// <param name="channels">The channels.</param>
/// <returns>The peak.</returns>
let peakOf channels =
    channels |> Array.concat |> Array.fold (fun peak sample -> max peak (abs sample)) 0.0

/// <summary>Scales every channel by a gain, held below full scale.</summary>
/// <param name="gain">The gain.</param>
/// <param name="channels">The channels.</param>
/// <returns>The scaled channels.</returns>
let scaleChannels gain channels = channels |> Array.map (Array.map (fun sample -> sample * (1.0 * gain)))
