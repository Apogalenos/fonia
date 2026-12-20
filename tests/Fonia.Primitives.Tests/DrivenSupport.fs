module Fonia.Primitives.Tests.DrivenSupport

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.ShapeSupport

/// <summary>
/// One oscillator with a driven pitch, with what it needs beside the frequencies.
/// </summary>
type Driven =
    | DrivenSine
    | DrivenOperator of index: float32 * modulation: float32[]
    | DrivenSaw
    | DrivenPulse of Duty
    | DrivenTriangle

/// <summary>
/// The oscillator that has the same shape with a held or gliding pitch, for the comparison of the two.
/// </summary>
type Steady =
    | SteadySine
    | SteadyOperator of index: float32 * modulation: float32[]
    | SteadySaw
    | SteadyPulse of Duty
    | SteadyTriangle

/// <summary>
/// The oscillator of a driven shape with a held or gliding pitch.
/// </summary>
/// <param name="driven">The driven shape.</param>
/// <returns>The steady shape with the same extras.</returns>
let steadyOf driven =
    match driven with
    | DrivenSine -> SteadySine
    | DrivenOperator(index, modulation) -> SteadyOperator(index, modulation)
    | DrivenSaw -> SteadySaw
    | DrivenPulse duty -> SteadyPulse duty
    | DrivenTriangle -> SteadyTriangle

/// <summary>
/// A duty of a pulse that must be valid.
/// </summary>
/// <param name="threshold">The threshold in steps.</param>
/// <returns>The duty.</returns>
let dutyOf threshold =
    match Duty.ofThreshold threshold with
    | Ok duty -> duty
    | Error error -> failwith $"a duty of the test is refused: %A{error}"

/// <summary>
/// The modulating block of the operator cases, a hand made cycle of small whole fractions.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <returns>The block.</returns>
let modulationOf length =
    Array.init length (fun position -> float32 (position % 23 - 11) / 7.0f)

/// <summary>
/// The block a driven oscillator writes and the phase it leaves, by one form.
/// </summary>
/// <param name="driven">The shape.</param>
/// <param name="form">By numbers or by lanes.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="frequencies">The frequency of each sample, as the signal holds it.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <returns>The block, written over a block of a marker value, and the phase of the sample after the last.</returns>
let drivenBlock driven form rate frequencies phase =
    let size = Array.length frequencies
    let target = Array.create size -99.0f
    let memory = ReadOnlyMemory<float32> frequencies
    let span = Span<float32> target

    let next =
        match driven, form with
        | DrivenSine, ByNumbers -> SineOscillator.fillDrivenNumbers rate memory phase span
        | DrivenSine, ByLanes -> SineOscillator.fillDrivenLanes rate memory phase span
        | DrivenOperator(index, modulation), ByNumbers ->
            PhaseModulation.fillDrivenNumbers rate memory index phase (ReadOnlySpan<float32>(modulation, 0, size)) span
        | DrivenOperator(index, modulation), ByLanes ->
            PhaseModulation.fillDrivenLanes rate memory index phase (ReadOnlySpan<float32>(modulation, 0, size)) span
        | DrivenSaw, ByNumbers -> Saw.fillDrivenNumbers rate memory phase span
        | DrivenSaw, ByLanes -> Saw.fillDrivenLanes rate memory phase span
        | DrivenPulse duty, ByNumbers -> Pulse.fillDrivenNumbers duty rate memory phase span
        | DrivenPulse duty, ByLanes -> Pulse.fillDrivenLanes duty rate memory phase span
        | DrivenTriangle, ByNumbers -> Triangle.fillDrivenNumbers rate memory phase span
        | DrivenTriangle, ByLanes -> Triangle.fillDrivenLanes rate memory phase span

    target, next

/// <summary>
/// The block a steady oscillator writes and the phase it leaves, by one form.
/// </summary>
/// <param name="steady">The shape.</param>
/// <param name="form">By numbers or by lanes.</param>
/// <param name="pitch">The held or gliding pitch.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <param name="length">The number of samples.</param>
/// <returns>The block and the phase of the sample after the last.</returns>
let steadyBlock steady form pitch phase length =
    let target = Array.create length -99.0f
    let span = Span<float32> target
    let clock = 0L<sample>

    let next =
        match steady, form with
        | SteadySine, ByNumbers -> SineOscillator.fillNumbers pitch phase clock span
        | SteadySine, ByLanes -> SineOscillator.fillLanes pitch phase clock span
        | SteadyOperator(index, modulation), ByNumbers ->
            PhaseModulation.fillNumbers pitch index phase clock (ReadOnlySpan<float32>(modulation, 0, length)) span
        | SteadyOperator(index, modulation), ByLanes ->
            PhaseModulation.fillLanes pitch index phase clock (ReadOnlySpan<float32>(modulation, 0, length)) span
        | SteadySaw, ByNumbers -> Saw.fillNumbers pitch phase clock span
        | SteadySaw, ByLanes -> Saw.fillLanes pitch phase clock span
        | SteadyPulse duty, ByNumbers -> Pulse.fillNumbers duty pitch phase clock span
        | SteadyPulse duty, ByLanes -> Pulse.fillLanes duty pitch phase clock span
        | SteadyTriangle, ByNumbers -> Triangle.fillNumbers pitch phase clock span
        | SteadyTriangle, ByLanes -> Triangle.fillLanes pitch phase clock span

    target, next

/// <summary>
/// The five driven shapes for blocks of one length, the duty a threshold of a fifth of a turn.
/// </summary>
/// <param name="length">The length the operator's modulation must have.</param>
/// <returns>The five shapes.</returns>
let allDriven length =
    [ DrivenSine
      DrivenOperator(3.7f, modulationOf length)
      DrivenSaw
      DrivenPulse(dutyOf 858993459u)
      DrivenTriangle ]

/// <summary>
/// The bit patterns of a block, for comparison that does not trust floating point equality.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The bit pattern of each sample.</returns>
let bitsOf block =
    block |> Array.map BitConverter.SingleToUInt32Bits

/// <summary>
/// The same shape for a part of a longer block, the operator's modulation cut to the part.
/// </summary>
/// <param name="driven">The shape.</param>
/// <param name="first">The index of the part's first sample.</param>
/// <param name="length">The number of samples of the part.</param>
/// <returns>The shape for the part.</returns>
let sliceOf driven first length =
    match driven with
    | DrivenOperator(index, modulation) -> DrivenOperator(index, Array.sub modulation first length)
    | other -> other
