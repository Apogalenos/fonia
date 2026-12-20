namespace Fonia.Kernels

open System.Runtime.Intrinsics

/// <summary>
/// One resonance of a bank: where it sounds, how long it rings and how loud it is.
/// </summary>
type ModeSpecification =
    {
        /// <summary>The frequency in hertz, above zero and below half the rate.</summary>
        ResonanceFrequency: float32
        /// <summary>The seconds the resonance takes to fall by sixty decibels, from a thousandth of a second to twenty seconds.</summary>
        ResonanceDecaySeconds: float32
        /// <summary>What the resonance's ringing is multiplied by in the sum; any finite number, a negative one inverts it.</summary>
        ResonanceGain: float32
    }

/// <summary>
/// Why a bank cannot be made.
/// </summary>
type ModalFault =
    | NoModes
    | TooManyModes of count: int * most: int
    | ModeFrequencyOutsideRange of mode: int * hertz: float32 * greatest: float32
    | ModeDecayOutsideRange of mode: int * seconds: float32
    | ModeGainNotFinite of mode: int
    | StateDoesNotFit of expected: int * given: int

/// <summary>
/// A bank of resonators: the pole and the gain of each, made once from what was asked.
/// </summary>
type ModalBank =
    private
        {
            /// <summary>The real part of each pole, the radius times the cosine of its angle.</summary>
            PoleReal: float32[]
            /// <summary>The imaginary part of each pole, the radius times the sine of its angle.</summary>
            PoleImaginary: float32[]
            /// <summary>The gain of each mode.</summary>
            Gains: float32[]
        }

/// <summary>
/// The state of a bank: the real and imaginary part of the ringing of each mode.
/// </summary>
[<NoEquality; NoComparison>]
type ModalState =
    private
        {
            /// <summary>The real part of each mode's ringing.</summary>
            Real: float32[]
            /// <summary>The imaginary part of each mode's ringing.</summary>
            Imaginary: float32[]
        }

module ModalBank =

    let mostModes = 4096

    /// <summary>
    /// The faults of one mode's specification.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="index">The place of the mode in the bank.</param>
    /// <param name="mode">The specification.</param>
    /// <returns>The faults, none when the mode is accepted; a number that is not a number is outside every range.</returns>
    let private faultsOf rate index mode =
        [ match mode.ResonanceFrequency > 0.0f && mode.ResonanceFrequency < rate / 2.0f with
          | true -> ()
          | false -> ModeFrequencyOutsideRange(index, mode.ResonanceFrequency, rate / 2.0f)
          match mode.ResonanceDecaySeconds >= 0.001f && mode.ResonanceDecaySeconds <= 20.0f with
          | true -> ()
          | false -> ModeDecayOutsideRange(index, mode.ResonanceDecaySeconds)
          match System.Single.IsFinite mode.ResonanceGain with
          | true -> ()
          | false -> ModeGainNotFinite index ]

    /// <summary>
    /// The pole of a mode: the radius that makes the ringing fall by sixty decibels in the seconds given, times the cosine and the sine of the angle that a turn of the frequency makes in one sample.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="mode">The specification, accepted.</param>
    /// <returns>The real and the imaginary part of the pole.</returns>
    /// <remarks>
    /// The radius is ten to the power of minus three over the decay in samples, by the engine's power-of-two kernel and the binary logarithm of ten; the angle is the engine's phase of 2 to the 32 steps a turn, rounded to the nearest step, read by the engine's sine and cosine of a phase; nothing is the platform's. The radius is a single-precision number near one, so a decay of twenty seconds has it within a part in two hundred of what was asked of the decay's length; a decay of three seconds within a part in two thousand.
    /// </remarks>
    let private poleOf rate mode =
        let steps = uint32 (floor (float mode.ResonanceFrequency / float rate * 4294967296.0 + 0.5))
        let phase = Phase.ofSteps steps
        let radius = PowerOfTwo.number (float32 ((-3.0 / (float mode.ResonanceDecaySeconds * float rate)) * 3.321928094887362))
        radius * PhaseSine.number PhaseSine.cosine phase, radius * PhaseSine.number PhaseSine.sine phase

    /// <summary>
    /// A bank of resonators.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="modes">The modes, in the order in which their ringing is summed.</param>
    /// <returns>The bank, or every fault of every mode.</returns>
    let create rate modes =
        let count = List.length modes

        let faults =
            modes
            |> List.indexed
            |> List.collect (fun (index, mode) -> faultsOf rate index mode)

        match count, faults with
        | 0, _ -> Error [ NoModes ]
        | _, _ when count > mostModes -> Error [ TooManyModes(count, mostModes) ]
        | _, [] ->
            let poles = modes |> List.map (poleOf rate) |> Array.ofList

            Ok
                { PoleReal = Array.map fst poles
                  PoleImaginary = Array.map snd poles
                  Gains = modes |> List.map _.ResonanceGain |> Array.ofList }
        | _, found -> Error found

    /// <summary>
    /// The number of modes of a bank.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <returns>The count.</returns>
    let size bank = Array.length bank.Gains

    /// <summary>
    /// The state of a bank that is not ringing.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <returns>The state.</returns>
    let silent bank =
        { Real = Array.zeroCreate (size bank)
          Imaginary = Array.zeroCreate (size bank) }

    /// <summary>
    /// What a state carries, so that a host that keeps its state in numbers can store it.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The real and the imaginary parts of the ringing of each mode.</returns>
    /// <remarks>
    /// The arrays are the state's own, not copies: they must be read and never written.
    /// </remarks>
    let parts state = state.Real, state.Imaginary

    /// <summary>
    /// The state that carries what `parts` gave.
    /// </summary>
    /// <param name="bank">The bank the state is for.</param>
    /// <param name="real">The real parts, which the state now owns.</param>
    /// <param name="imaginary">The imaginary parts, which the state now owns.</param>
    /// <returns>The state, or the fault of a count that is not the bank's.</returns>
    let restore bank real imaginary =
        match Array.length real = size bank, Array.length imaginary = size bank with
        | true, true -> Ok { Real = real; Imaginary = imaginary }
        | false, _ -> Error(StateDoesNotFit(size bank, Array.length real))
        | true, false -> Error(StateDoesNotFit(size bank, Array.length imaginary))

    /// <summary>
    /// Whether two states are the same in every number, bit for bit.
    /// </summary>
    /// <param name="first">The first state.</param>
    /// <param name="second">The second state.</param>
    /// <returns>True when they are equal.</returns>
    let equal first second =
        let same left right = System.BitConverter.SingleToUInt32Bits left = System.BitConverter.SingleToUInt32Bits right

        Array.length first.Real = Array.length second.Real
        && Array.forall2 same first.Real second.Real
        && Array.forall2 same first.Imaginary second.Imaginary

    /// <summary>
    /// The block a bank rings in answer to an input, and the state after it, one mode at a time.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <param name="input">The input block.</param>
    /// <param name="state">The state before the block, which is not changed.</param>
    /// <returns>The block and the state after it, or the fault of a state that is not the bank's.</returns>
    /// <remarks>
    /// For each sample and each mode k, in single precision and in this order: the new real part is the pole's real part times the old real part minus the pole's imaginary part times the old imaginary part, plus the input; the new imaginary part is the pole's imaginary part times the old real part plus the pole's real part times the old imaginary part; each is set to zero when its magnitude is below the cut-off. The mode's output is its gain times the new real part. The sample is the outputs summed from mode zero to the last, left to right, the first output being the start of the sum (no zero is added to it). Resonators: the complex one-pole form, whose ringing falls by exactly the radius at each sample when nothing drives it (Gordon and Smith 1985, recalled to be confirmed; not read).
    /// </remarks>
    let fill bank input state =
        let poleReal = bank.PoleReal
        let poleImaginary = bank.PoleImaginary
        let gains = bank.Gains
        let nextReal = Array.copy state.Real
        let nextImaginary = Array.copy state.Imaginary
        let block = Array.zeroCreate (Array.length input)
        let count = Array.length gains

        let stepMode x index =
            let a = poleReal[index]
            let b = poleImaginary[index]
            let re = nextReal[index]
            let im = nextImaginary[index]
            let newRe = CutOff.scalar ((a * re - b * im) + x)
            let newIm = CutOff.scalar (b * re + a * im)
            Array.set nextReal index newRe
            Array.set nextImaginary index newIm
            gains[index] * newRe

        let rec sumModes x index total =
            if index < count then
                sumModes x (index + 1) (total + stepMode x index)
            else
                total

        let rec fillSamples index =
            if index < block.Length then
                let first = stepMode input[index] 0
                Array.set block index (sumModes input[index] 1 first)
                fillSamples (index + 1)

        fillSamples 0
        block, { Real = nextReal; Imaginary = nextImaginary }

    /// <summary>
    /// The same as `fill`, four modes at a time in the lanes of a vector.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <param name="input">The input block.</param>
    /// <param name="state">The state before the block, which is not changed.</param>
    /// <returns>The block and the state after it, equal to what `fill` gives bit for bit.</returns>
    /// <remarks>
    /// Each lane does what `fill` does for its mode; the outputs of the modes are then added to the sum one at a time in the order of the modes, the lanes of a group from the first to the last, so that the sum is `fill`'s. A group of fewer than four modes at the end adds only the modes that exist.
    /// </remarks>
    let fillVector bank input state =
        let poleReal = bank.PoleReal
        let poleImaginary = bank.PoleImaginary
        let gains = bank.Gains
        let nextReal = Array.copy state.Real
        let nextImaginary = Array.copy state.Imaginary
        let block = Array.zeroCreate (Array.length input)
        let count = Array.length gains

        let stepMode x index =
            let a = poleReal[index]
            let b = poleImaginary[index]
            let re = nextReal[index]
            let im = nextImaginary[index]
            let newRe = CutOff.scalar ((a * re - b * im) + x)
            let newIm = CutOff.scalar (b * re + a * im)
            Array.set nextReal index newRe
            Array.set nextImaginary index newIm
            gains[index] * newRe

        let vectorGroup index x =
            let a = Vector128.Create(poleReal, index)
            let b = Vector128.Create(poleImaginary, index)
            let g = Vector128.Create(gains, index)
            let re = Vector128.Create(nextReal, index)
            let im = Vector128.Create(nextImaginary, index)
            let xv = Vector128.Create(float32 x)
            let newRe = CutOff.vector ((a * re - b * im) + xv)
            let newIm = CutOff.vector (b * re + a * im)
            newRe.CopyTo(nextReal, index)
            newIm.CopyTo(nextImaginary, index)
            g * newRe

        let rec addLanes outputs lane total =
            if lane < 4 then
                addLanes outputs (lane + 1) (total + Vector128.GetElement(outputs, lane))
            else
                total

        let rec groups x index total =
            match count - index with
            | remaining when remaining >= 4 ->
                groups x (index + 4) (addLanes (vectorGroup index x) 0 total)
            | remaining when remaining > 0 ->
                groups x (index + 1) (total + stepMode x index)
            | _ ->
                total

        let renderSample x =
            match count >= 4 with
            | true ->
                let outputs = vectorGroup 0 x
                groups x 4 (addLanes outputs 1 (Vector128.GetElement(outputs, 0)))
            | false ->
                groups x 1 (stepMode x 0)

        let rec fillSamples index =
            if index < block.Length then
                Array.set block index (renderSample input[index])
                fillSamples (index + 1)

        fillSamples 0
        block, { Real = nextReal; Imaginary = nextImaginary }
