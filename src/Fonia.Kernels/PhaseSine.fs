namespace Fonia.Kernels

open System.Runtime.Intrinsics

module internal PhaseReduction =

    let private stepsPerTurn = System.BitConverter.UInt32BitsToSingle 0x2F800000u

    /// <summary>
    /// The sine of one phase: the sine or the cosine of the remainder from the nearest quarter turn, with the sign the
    /// quarter gives.
    /// </summary>
    /// <param name="shift">The steps added to the phase before the sine is taken.</param>
    /// <param name="sineOf">The coefficients of the sine of the remainder, in turns.</param>
    /// <param name="cosineOf">The coefficients of the cosine of the remainder, in turns.</param>
    /// <param name="steps">The steps of the phase, before the shift.</param>
    /// <returns>The sine of the shifted phase.</returns>
    let number shift sineOf cosineOf steps =
        let phase = Phase.add (Phase.ofSteps shift) (Phase.ofSteps steps)
        let remainder = float32 (Phase.offsetFromNearestQuadrant phase) * stepsPerTurn

        match Phase.nearestQuadrant phase with
        | First -> Horner.odd sineOf remainder
        | Second -> Horner.even cosineOf remainder
        | Third -> -(Horner.odd sineOf remainder)
        | Fourth -> -(Horner.even cosineOf remainder)

    /// <summary>
    /// The sine of four phases: both kernels of the remainder, then the one each quarter needs and the sign it gives.
    /// </summary>
    /// <param name="shift">The steps added to every phase before the sine is taken, in every lane.</param>
    /// <param name="sineOf">The coefficients of the sine of the remainder, in every lane.</param>
    /// <param name="cosineOf">The coefficients of the cosine of the remainder, in every lane.</param>
    /// <param name="steps">The steps of four phases, before the shift.</param>
    /// <returns>The sines of the shifted phases, each as number gives it.</returns>
    let lanes shift sineOf cosineOf steps =
        let shifted = steps + shift
        let quarter = Vector128.ShiftRightLogical(shifted + Vector128.Create 0x20000000u, 30)
        let offset = shifted - Vector128.ShiftLeft(quarter, 30)
        let remainder = Vector128.ConvertToSingle(offset.AsInt32()) * Vector128.Create stepsPerTurn
        let sine = Horner.odd sineOf remainder
        let cosine = Horner.even cosineOf remainder
        let oddQuarter = Vector128.Equals(quarter &&& Vector128.Create 1u, Vector128.Create 1u)
        let chosen = Vector128.ConditionalSelect(oddQuarter.AsSingle(), cosine, sine)
        let sign = Vector128.ShiftLeft(Vector128.ShiftRightLogical(quarter, 1), 31)
        (chosen.AsUInt32() ^^^ sign).AsSingle()

/// <summary>
/// The sine of a phase, or the cosine, as a body applied to a block of phases.
/// </summary>
/// <remarks>
/// The cosine of a phase is the sine of the phase a quarter of a period on, an exact integer addition, so the one
/// reduction serves both and the cosine has no kernel of its own for the whole period.
/// </remarks>
[<Struct>]
type PhaseWave =
    {
        /// The steps added to the phase before the sine is taken: zero for the sine, a quarter of a period for the cosine.
        Shift: uint32
        /// The same steps in every lane of a vector.
        ShiftOfLanes: Vector128<uint32>
        /// The sine of the remainder, in turns, as numbers.
        SineOfNumber: OddDegreeSeven<float32>
        /// The cosine of the remainder, in turns, as numbers.
        CosineOfNumber: EvenDegreeEight<float32>
        /// The sine of the remainder, in turns, in every lane.
        SineOfLanes: OddDegreeSeven<Vector128<float32>>
        /// The cosine of the remainder, in turns, in every lane.
        CosineOfLanes: EvenDegreeEight<Vector128<float32>>
    }

    interface IPhaseBody with
        /// <summary>The wave at the phase of the given steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The value.</returns>
        member wave.Number steps = PhaseReduction.number wave.Shift wave.SineOfNumber wave.CosineOfNumber steps
        /// <summary>The wave at four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The values.</returns>
        member wave.Lanes steps = PhaseReduction.lanes wave.ShiftOfLanes wave.SineOfLanes wave.CosineOfLanes steps

module PhaseSine =

    let sine =
        { Shift = 0u
          ShiftOfLanes = Vector128.Zero
          SineOfNumber = Sine.turns.OddNumbers
          CosineOfNumber = Cosine.turns.EvenNumbers
          SineOfLanes = Sine.turns.OddLanes
          CosineOfLanes = Cosine.turns.EvenLanes }

    let cosine =
        { sine with
            Shift = 0x40000000u
            ShiftOfLanes = Vector128.Create 0x40000000u }

    /// <summary>
    /// The sine or the cosine of one phase.
    /// </summary>
    /// <param name="wave">PhaseSine.sine or PhaseSine.cosine.</param>
    /// <param name="phase">The phase.</param>
    /// <returns>The value of the wave at the phase.</returns>
    let number wave phase =
        let (Phase.Phase steps) = phase
        PhaseReduction.number wave.Shift wave.SineOfNumber wave.CosineOfNumber steps

    /// <summary>
    /// The sine or the cosine of four phases.
    /// </summary>
    /// <param name="wave">PhaseSine.sine or PhaseSine.cosine.</param>
    /// <param name="steps">The steps of four phases.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes wave steps = PhaseReduction.lanes wave.ShiftOfLanes wave.SineOfLanes wave.CosineOfLanes steps
