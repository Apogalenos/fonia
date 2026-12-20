module Fonia.Primitives.Tests.ShapeSpectra

open System
open System.Numerics
open Fonia.Analysis

/// <summary>
/// A shape of the shapes set, by its ideal Fourier series.
/// </summary>
type Wave =
    | SawWave
    | PulseWave of threshold: uint32
    | TriangleWave

/// <summary>
/// The turns of a whole number of steps, exactly reduced to one period first.
/// </summary>
/// <param name="harmonic">The harmonic, a positive whole number below 2^31.</param>
/// <param name="steps">The steps of a phase.</param>
/// <returns>The harmonic times the phase, in turns, modulo one.</returns>
let private turnsOf harmonic steps = float (uint32 ((uint64 harmonic * uint64 steps) % 4294967296UL)) / 4294967296.0

/// <summary>
/// The ideal series of a wave as one complex number per harmonic: the wave is the real part of the sum of c e^(2 pi i k t)
/// over the harmonics k, with c the cosine part less i times the sine part of tools/oracles/sets/shapes.md.
/// </summary>
/// <param name="wave">The wave.</param>
/// <param name="harmonic">The harmonic, from 1.</param>
/// <returns>The complex coefficient of the harmonic.</returns>
let ideal wave harmonic =
    let k = float harmonic

    match wave with
    | SawWave -> Complex(0.0, 2.0 / (Math.PI * k))
    | TriangleWave ->
        let sign = match (harmonic - 1) / 2 % 2 with 0 -> 1.0 | _ -> -1.0
        match harmonic % 2 with
        | 0 -> Complex.Zero
        | _ -> Complex(0.0, -(8.0 / (Math.PI * Math.PI)) * sign / (k * k))
    | PulseWave threshold ->
        let turns = turnsOf harmonic threshold
        Complex(2.0 * sin (2.0 * Math.PI * turns) / (Math.PI * k), -(2.0 * (1.0 - cos (2.0 * Math.PI * turns)) / (Math.PI * k)))

/// <summary>
/// The harmonic a kernel gives when it samples the series smoothed by the triangular kernel of half-width one increment,
/// as the polynomial residual does exactly: every harmonic of the ideal series is multiplied by the square of the sinc
/// function at its frequency times the increment, and the sampling folds every harmonic above half the rate onto the
/// harmonics below it.
/// </summary>
/// <param name="wave">The wave.</param>
/// <param name="period">The number of samples in a period, a power of two, so that the increment is one period over it.</param>
/// <param name="start">The steps of the phase of the first sample.</param>
/// <param name="harmonic">The harmonic below half the rate, from 1 to half the period less one.</param>
/// <returns>The complex amplitude, c e^(2 pi i k t0) summed over the series, that a transform of whole periods reads.</returns>
/// <remarks>
/// With dt = 1/N the smoothing multiplies harmonic k' by (sin(pi k' dt) / (pi k' dt))^2, the transform of the triangular
/// kernel of half-width dt. A harmonic k' = mN + k and a harmonic k' = mN - k land on the bin k (the second as the complex
/// conjugate), and sin(pi k'/N) is plus or minus sin(pi k/N), so the factor is (N sin(pi k/N) / (pi k'))^2. The sum over
/// m converges as m to the power minus 3; it is taken to m = 4000, whose tail is below 1e-13 of the first term. The
/// derivation, and the proof that the polynomial residual is the sampled smoothing, are in the derivation of P2.S11.
/// </remarks>
let predicted wave period start harmonic =
    let n = float period
    let factor folded = (n * sin (Math.PI * float harmonic / n) / (Math.PI * float folded)) ** 2.0

    let term folded sign =
        let c = ideal wave folded
        let turns = 2.0 * Math.PI * turnsOf folded start
        let rotated = c * Complex(cos turns, sin turns) * factor folded
        match sign with
        | 1 -> rotated
        | _ -> Complex.Conjugate rotated

    seq {
        for m in 0..4000 do
            yield term (m * period + harmonic) 1

            match m with
            | 0 -> ()
            | _ -> yield term (m * period - harmonic) -1
    }
    |> Seq.fold (+) Complex.Zero

/// <summary>
/// The harmonics of whole periods of a signal: the one-sided complex amplitude of every bin, as 2 X[k] / n.
/// </summary>
/// <param name="values">The samples, as many as a power of two.</param>
/// <returns>The amplitudes of bins 0 to n/2.</returns>
let amplitudes values =
    let count =
        match PointCount.create (Array.length values) with
        | Ok count -> count
        | Error error -> failwith $"the length of the signal is refused: %A{error}"

    let block = Block.init count (fun index -> Complex(Array.item index values, 0.0))
    let transform = Block.points (Fourier.forward block)
    Array.init (Array.length values / 2 + 1) (fun bin -> transform[bin] * (2.0 / float (Array.length values)))
