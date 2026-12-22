module internal Fonia.Instruments.Waves

open System
open Fonia.Instruments.Circuit

let engineRate = Fonia.Instruments.Signal.engineRate

let tableBank = Fonia.Instruments.Signal.tableBank

let sampleRate = Fonia.Instruments.Signal.sampleRate

let tau = 2.0 * Math.PI

/// <summary>The frequency in hertz of a MIDI note number.</summary>
/// <param name="midi">The MIDI note number.</param>
/// <returns>The frequency.</returns>
let midiHz midi = 440.0 * (2.0 ** (float (midi - 69) / 12.0))

/// <summary>The ratio a detune of cents scales a frequency by.</summary>
/// <param name="cents">The detune in cents.</param>
/// <returns>The frequency ratio.</returns>
let detuneRatio cents = 2.0 ** (cents / 1200.0)

/// <summary>Keeps a value between a floor and a ceiling.</summary>
/// <param name="floor">The smallest value.</param>
/// <param name="ceiling">The largest value.</param>
/// <param name="value">The value.</param>
/// <returns>The value held within the bounds.</returns>
let clamp floor ceiling value = min ceiling (max floor value)

/// <summary>The raised-cosine taper of the additive note: one below 0.40 of the rate, none at or above 0.45.</summary>
/// <param name="ratio">The partial's frequency as a fraction of the sample rate.</param>
/// <returns>The taper weight.</returns>
let taperWeight ratio =
    match ratio with
    | _ when ratio <= 0.40 -> 1.0
    | _ when ratio >= 0.45 -> 0.0
    | _ -> 0.5 * (1.0 + Math.Cos(Math.PI * (ratio - 0.40) / 0.05))

/// <summary>The ideal sine coefficient of a saw's partial.</summary>
/// <param name="partial">The partial number, from one.</param>
/// <returns>The coefficient.</returns>
let sawCoefficient partial = -2.0 / (Math.PI * float partial)

/// <summary>The ideal sine coefficient of a triangle's odd partial.</summary>
/// <param name="order">The order m of the partial k = 2m + 1, from zero.</param>
/// <returns>The coefficient.</returns>
let triangleCoefficient order =
    let k = 2 * order + 1
    let sign = match order % 2 with | 0 -> 1.0 | _ -> -1.0
    sign * 8.0 / (Math.PI * Math.PI) / (float k * float k)

/// <summary>The partials of a saw as pairs of angular frequency and tapered coefficient.</summary>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The partials in order.</returns>
let sawPartials frequency =
    let delta = frequency / sampleRate
    let highest = max 1 (int (Math.Floor(0.45 / delta)))
    [| 1 .. highest |]
    |> Array.map (fun k ->
        let angular = tau * float k
        let coefficient = sawCoefficient k * taperWeight (float k * delta)
        (angular, coefficient))

/// <summary>The partials of a triangle as pairs of angular frequency and tapered coefficient.</summary>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The odd partials in order.</returns>
let trianglePartials frequency =
    let delta = frequency / sampleRate
    let highest = max 1 (int (Math.Floor(0.45 / delta)))
    let orders = (highest - 1) / 2
    [| 0 .. orders |]
    |> Array.map (fun m ->
        let k = 2 * m + 1
        let angular = tau * float k
        let coefficient = triangleCoefficient m * taperWeight (float k * delta)
        (angular, coefficient))

/// <summary>The sum of a set of partials at a phase.</summary>
/// <param name="partials">The partials.</param>
/// <param name="phase">The phase in turns.</param>
/// <returns>The sum.</returns>
let sumAt partials phase =
    partials |> Array.fold (fun total (angular, coefficient) -> total + coefficient * Math.Sin(angular * phase)) 0.0

/// <summary>A pulse as two readings of the saw sum plus its mean, at a phase and a duty.</summary>
/// <param name="partials">The saw partials.</param>
/// <param name="phase">The phase in turns.</param>
/// <param name="duty">The duty as a fraction of the period.</param>
/// <returns>The pulse value.</returns>
let pulseAt partials phase duty =
    let rising = sumAt partials phase
    let mean = 2.0 * duty - 1.0
    let shifted = phase - duty
    let wrapped = shifted - Math.Floor shifted
    let falling = sumAt partials wrapped
    -rising + falling + mean

/// <summary>The partials of a shape.</summary>
/// <param name="shape">The shape.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The partials.</returns>
let partialsOf shape frequency =
    match shape with
    | Sine -> [| (tau, 1.0) |]
    | Saw -> sawPartials frequency
    | Pulse _ -> sawPartials frequency
    | Triangle -> trianglePartials frequency

/// <summary>Advances a splitmix-style seed, returning the next value and the next seed.</summary>
/// <param name="seed">The seed.</param>
/// <returns>The next value and seed.</returns>
let nextSeed seed =
    let stepped = seed + 0x9E3779B97F4A7C15UL
    let mixed = (stepped ^^^ (stepped >>> 30)) * 0xBF58476D1CE4E5B9UL
    let mixed = (mixed ^^^ (mixed >>> 27)) * 0x94D049BB133111EBUL
    mixed ^^^ (mixed >>> 31)

/// <summary>The number in the unit interval a seed reads as.</summary>
/// <param name="seed">The seed.</param>
/// <returns>The number from nothing to one.</returns>
let unitOf seed = float (seed >>> 11) / 9007199254740992.0

/// <summary>A white noise array in the interval from minus one to one.</summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let noiseArray seed count =
    [| 0 .. count - 1 |]
    |> Array.scan (fun state _ -> nextSeed state) seed
    |> Array.take count
    |> Array.map (fun state -> unitOf state * 2.0 - 1.0)

/// <summary>The phase of each sample of a source, from its start phase and its moving frequency.</summary>
/// <param name="startPhase">The phase at the first sample, in turns.</param>
/// <param name="frequency">The base frequency in hertz.</param>
/// <param name="count">The number of samples.</param>
/// <param name="vibratoRate">The vibrato rate in hertz.</param>
/// <param name="vibratoCents">The vibrato depth in cents.</param>
/// <param name="vibratoDelay">The seconds before the vibrato enters.</param>
/// <param name="dropCents">The onset pitch drop in cents.</param>
/// <param name="dropSeconds">The seconds the onset pitch drop falls over.</param>
/// <returns>The phases.</returns>
let phasesOf startPhase frequency count vibratoRate vibratoCents vibratoDelay dropCents dropSeconds =
    let advance index =
        let t = float index / sampleRate
        let vibrato =
            match vibratoCents with
            | 0.0 -> 1.0
            | _ ->
                let depth =
                    match t < vibratoDelay with
                    | true -> 0.0
                    | false -> vibratoCents * (1.0 - Math.Exp(-(t - vibratoDelay) / 0.25))
                2.0 ** (depth / 1200.0 * Math.Sin(tau * vibratoRate * t))
        let drop =
            match dropCents with
            | 0.0 -> 1.0
            | _ -> 2.0 ** (dropCents / 1200.0 * Math.Exp(-t / dropSeconds))
        frequency * vibrato * drop / sampleRate
    [| 0 .. count - 1 |]
    |> Array.scan (fun phase index -> phase + advance index) startPhase
    |> Array.take count

/// <summary>The per-sample frequencies in hertz of a source, with the vibrato and the onset drop applied.</summary>
/// <param name="sourceFrequency">The base frequency in hertz.</param>
/// <param name="count">The number of samples.</param>
/// <param name="vibratoRate">The vibrato rate in hertz.</param>
/// <param name="vibratoCents">The vibrato depth in cents.</param>
/// <param name="vibratoDelay">The seconds before the vibrato enters.</param>
/// <param name="dropCents">The onset pitch drop in cents.</param>
/// <param name="dropSeconds">The seconds the onset pitch drop falls over.</param>
/// <returns>The frequency of each sample in hertz.</returns>
let sourceFrequencies sourceFrequency count vibratoRate vibratoCents vibratoDelay dropCents dropSeconds =
    Array.init count (fun index ->
        let t = float index / sampleRate
        let vibrato =
            match vibratoCents with
            | 0.0 -> 1.0
            | _ ->
                let depth =
                    match t < vibratoDelay with
                    | true -> 0.0
                    | false -> vibratoCents * (1.0 - Math.Exp(-(t - vibratoDelay) / 0.25))
                2.0 ** (depth / 1200.0 * Math.Sin(tau * vibratoRate * t))
        let drop =
            match dropCents with
            | 0.0 -> 1.0
            | _ -> 2.0 ** (dropCents / 1200.0 * Math.Exp(-t / dropSeconds))
        float32 (sourceFrequency * vibrato * drop))

/// <summary>The samples of one oscillator source, by the engine's additive lane kernel.</summary>
/// <param name="shape">The shape.</param>
/// <param name="sourceFrequency">The base frequency in hertz.</param>
/// <param name="startPhase">The start phase in turns.</param>
/// <param name="count">The number of samples.</param>
/// <param name="vibratoRate">The vibrato rate in hertz.</param>
/// <param name="vibratoCents">The vibrato depth in cents.</param>
/// <param name="vibratoDelay">The seconds before the vibrato enters.</param>
/// <param name="dropCents">The onset pitch drop in cents.</param>
/// <param name="dropSeconds">The seconds the onset pitch drop falls over.</param>
/// <returns>The samples.</returns>
let engineSourceSamples shape sourceFrequency startPhase count vibratoRate vibratoCents vibratoDelay dropCents dropSeconds =
    let frequencyArray = sourceFrequencies sourceFrequency count vibratoRate vibratoCents vibratoDelay dropCents dropSeconds
    let frequencies = ReadOnlyMemory<float32>(frequencyArray)
    let startSteps = Fonia.Kernels.Phase.ofSteps (uint32 (startPhase * 4294967296.0))
    match shape with
    | Sine ->
        let samples = Array.zeroCreate count
        Fonia.Primitives.SineOscillator.fillDrivenLanes engineRate frequencies startSteps (Span<float32>(samples)) |> ignore
        samples |> Array.map float
    | Saw -> Fonia.Render.AdditiveTables.renderDriven tableBank Fonia.Primitives.AdditiveShape.AdditiveSaw engineRate frequencyArray startSteps |> Array.map float
    | Triangle -> Fonia.Render.AdditiveTables.renderDriven tableBank Fonia.Primitives.AdditiveShape.AdditiveTriangle engineRate frequencyArray startSteps |> Array.map float
    | Pulse duty -> Fonia.Render.AdditiveTables.renderDriven tableBank (Fonia.Primitives.AdditiveShape.AdditivePulse (uint32 (duty * 4294967296.0))) engineRate frequencyArray startSteps |> Array.map float

/// <summary>The samples of one held oscillator source, by the engine's additive lane kernel with the partial list cached.</summary>
/// <param name="shape">The shape.</param>
/// <param name="sourceFrequency">The held frequency in hertz.</param>
/// <param name="startPhase">The start phase in turns.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let engineHeldSourceSamples shape sourceFrequency startPhase count =
    let startSteps = Fonia.Kernels.Phase.ofSteps (uint32 (startPhase * 4294967296.0))
    match shape with
    | Sine ->
        let samples = Array.zeroCreate count
        Fonia.Primitives.SineOscillator.fillLanes (Fonia.Primitives.Pitch.held engineRate (sourceFrequency * 1.0<Fonia.Primitives.hertz>)) startSteps 0L<Fonia.Primitives.sample> (Span<float32>(samples)) |> ignore
        samples |> Array.map float
    | Saw -> Fonia.Render.AdditiveTables.renderHeld tableBank Fonia.Primitives.AdditiveShape.AdditiveSaw engineRate sourceFrequency startSteps count |> Array.map float
    | Triangle -> Fonia.Render.AdditiveTables.renderHeld tableBank Fonia.Primitives.AdditiveShape.AdditiveTriangle engineRate sourceFrequency startSteps count |> Array.map float
    | Pulse duty -> Fonia.Render.AdditiveTables.renderHeld tableBank (Fonia.Primitives.AdditiveShape.AdditivePulse (uint32 (duty * 4294967296.0))) engineRate sourceFrequency startSteps count |> Array.map float

/// <summary>The equal-power gains of a stereo place.</summary>
/// <param name="pan">The place from minus one to one.</param>
/// <returns>The left and right gains.</returns>
let panGains pan =
    let angle = (pan + 1.0) * Math.PI / 4.0
    (Math.Cos angle, Math.Sin angle)
