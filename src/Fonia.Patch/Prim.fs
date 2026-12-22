namespace Fonia.Patch

open System
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// What a number is for, within the primitive that holds it.
/// </summary>
type Role =
    | Level
    | Factor
    | Depth
    | ModulationIndex
    | Frequency
    | FrequencyFrom
    | FrequencyTo
    | LevelFrom
    | LevelTo
    | ValueFrom
    | ValueTo
    | OctaveSpan
    | StartSteps
    | AudioInput

/// <summary>
/// A single-precision number held by its bit pattern, so that equality, ordering and hashing are those of the bits.
/// </summary>
/// <remarks>
/// Minus zero and plus zero are two values; every not-a-number is the one quiet not-a-number, so that a patch has one
/// written form (docs/spec/patch-encoding.md).
/// </remarks>
[<Struct>]
type Real32 =
    private
        {
            /// The IEEE 754 binary32 bit pattern.
            Pattern: uint32
        }

module Real32 =

    /// <summary>
    /// The value of a number.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The number held by its bits, any not-a-number as the quiet one.</returns>
    let ofNumber number =
        match Single.IsNaN number with
        | true -> { Pattern = 0x7FC00000u }
        | false -> { Pattern = BitConverter.SingleToUInt32Bits number }

    /// <summary>
    /// The number of a value, for matching in place of an accessor.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The number.</returns>
    let (|Real32|) real = BitConverter.UInt32BitsToSingle real.Pattern

    /// <summary>
    /// The bit pattern of a value.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The IEEE 754 binary32 bits.</returns>
    let bits real = real.Pattern

/// <summary>
/// A double-precision number held by its bit pattern, so that equality, ordering and hashing are those of the bits.
/// </summary>
/// <remarks>
/// Minus zero and plus zero are two values; every not-a-number is the one quiet not-a-number.
/// </remarks>
[<Struct>]
type Real64 =
    private
        {
            /// The IEEE 754 binary64 bit pattern.
            Pattern: uint64
        }

module Real64 =

    /// <summary>
    /// The value of a number.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The number held by its bits, any not-a-number as the quiet one.</returns>
    let ofNumber number =
        match Double.IsNaN number with
        | true -> { Pattern = 0x7FF8000000000000UL }
        | false -> { Pattern = BitConverter.DoubleToUInt64Bits number }

    /// <summary>
    /// The number of a value, for matching in place of an accessor.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The number.</returns>
    let (|Real64|) real = BitConverter.UInt64BitsToDouble real.Pattern

    /// <summary>
    /// The bit pattern of a value.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The IEEE 754 binary64 bits.</returns>
    let bits real = real.Pattern

/// <summary>
/// The name that a node which owns memory is given by whoever builds the patch.
/// </summary>
/// <remarks>
/// A key is the identity of a node that must never be shared (ADR-0001 rule 3). Whoever builds a patch names each such
/// node; the operators give a later copy of a name already taken in the patch the next copy number, so that no two nodes
/// of a table hold one key. Any string is a name: a null string is the empty name.
/// </remarks>
type NodeKey =
    private
        {
            /// The name given by the builder.
            Name: string
            /// Zero for the name as given, one more for each later copy of it in one patch.
            Copy: int
        }

module NodeKey =

    /// <summary>
    /// The key of a name.
    /// </summary>
    /// <param name="name">The name, in any characters; null is taken as the empty name.</param>
    /// <returns>The key of the first copy of the name.</returns>
    let named name =
        { Name = Option.ofObj name |> Option.defaultValue String.Empty
          Copy = 0 }

    /// <summary>
    /// The name and the copy number of a key, for matching in place of an accessor.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <returns>The name and the copy number.</returns>
    let (|NodeKey|) key = key.Name, key.Copy

    /// <summary>
    /// The key of the next copy of the same name.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <returns>The key with the copy number one higher.</returns>
    let nextCopy key = { key with Copy = key.Copy + 1 }

    /// <summary>
    /// The key of a part of a named thing.
    /// </summary>
    /// <param name="key">The key of the whole.</param>
    /// <param name="part">The number of the part.</param>
    /// <returns>The key whose name is the name of the whole, a slash and the part's number, at the whole's copy.</returns>
    let part key part = { key with Name = $"{key.Name}/{part}" }

/// <summary>
/// Why a delay length is refused.
/// </summary>
type DelayLengthError = LengthBelowOne of length: int

/// <summary>
/// The length of a delay in samples: a whole number of at least one.
/// </summary>
/// <remarks>
/// The one maker checks it, so a delay that cannot read what it has just written cannot be built, and a recursion
/// through a delay has no loop without delay (ADR-0001 rule 5).
/// </remarks>
type DelayLength =
    private
        {
            /// The samples of delay.
            Samples: int
        }

module DelayLength =

    /// <summary>
    /// The one maker of a delay length.
    /// </summary>
    /// <param name="samples">The delay in samples.</param>
    /// <returns>The length; an error for a number below one.</returns>
    let create samples =
        match samples >= 1 with
        | true -> Ok { Samples = samples }
        | false -> Error(LengthBelowOne samples)

    /// <summary>
    /// The samples of a delay length, for matching in place of an accessor.
    /// </summary>
    /// <param name="length">The length.</param>
    /// <returns>The samples, at least one.</returns>
    let (|DelayLength|) length = length.Samples

/// <summary>
/// A value that moves in a straight line between two points of the render's clock, as the specification of a ramp.
/// </summary>
/// <remarks>
/// The clock is in seconds from the first sample. It is not validated here: `compile` converts each point to whole samples
/// by rule R5 (docs/spec/phase-conversions.md) at the render's rate, makes the ramp of Fonia.Primitives from them and reports
/// what the conversion and that maker refuse.
/// </remarks>
type Line =
    {
        /// The time in seconds where the line starts.
        StartTime: Real64
        /// The value at the start.
        StartValue: Real64
        /// The time in seconds where the line ends.
        EndTime: Real64
        /// The value at the end.
        EndValue: Real64
    }

/// <summary>
/// How the frequency of an oscillator or a partial is given, in hertz.
/// </summary>
/// <remarks>
/// A driven tuning takes the frequency from a signal, one more source of the node (the last one), and accumulates the phase
/// (docs/spec/phase-conversions.md, R4). A partial of a bank cannot be driven: `compile` refuses it.
/// </remarks>
[<RequireQualifiedAccess>]
type Tuning =
    | Steady of hertz: Real64
    | Sweeping of line: Line
    | Driven

module Tuning =

    /// <summary>
    /// How many sources a tuning adds to its node.
    /// </summary>
    /// <param name="tuning">The tuning.</param>
    /// <returns>One for a driven tuning, the frequency signal; none for the others.</returns>
    let sources tuning =
        match tuning with
        | Tuning.Steady _
        | Tuning.Sweeping _ -> 0
        | Tuning.Driven -> 1

/// <summary>
/// How the level of a partial is given.
/// </summary>
[<RequireQualifiedAccess>]
type Loudness =
    | Constant of level: Real32
    | Moving of line: Line

/// <summary>
/// One sine of an additive bank, as a specification.
/// </summary>
type PartialSpec =
    {
        /// How its frequency is given.
        Tuning: Tuning
        /// How its level is given.
        Loudness: Loudness
        /// Its phase at the start, in steps of a turn divided by 2^32.
        StartSteps: uint32
    }

/// <summary>
/// The movement of one segment of an envelope, from the value it starts at.
/// </summary>
[<RequireQualifiedAccess>]
type Movement =
    | Straight of startValue: Real64 * endValue: Real64
    | Exponential of startValue: Real64 * octaves: Real64

/// <summary>
/// One segment of an envelope, as a specification.
/// </summary>
/// <remarks>
/// The clock is in seconds from the first sample; `compile` converts it by rule R5 and the plan holds `EnvelopeSegment` in samples.
/// </remarks>
type TimedSegment =
    {
        /// The time in seconds where the segment starts.
        StartTime: Real64
        /// The time in seconds where the segment ends.
        EndTime: Real64
        /// What it does in between.
        Movement: Movement
    }

/// <summary>
/// The response of a biquad as a specification: each case carries exactly the parameters it reads, in plain numbers held by their bits.
/// </summary>
/// <remarks>
/// It is the patch's copy of `BiquadKind`, whose numbers are not held by their bits and so cannot stand in a table that is compared. A value outside
/// its range is carried in the patch and refused by `compile` (ADR-0014 rule 11).
/// </remarks>
[<RequireQualifiedAccess>]
type BiquadResponse =
    | Lowpass of cutOff: Real64 * quality: Real64
    | Highpass of cutOff: Real64 * quality: Real64
    | BandpassSkirt of cutOff: Real64 * quality: Real64
    | BandpassPeak of cutOff: Real64 * quality: Real64
    | Notch of cutOff: Real64 * quality: Real64
    | Allpass of cutOff: Real64 * quality: Real64
    | Peaking of cutOff: Real64 * quality: Real64 * gainDb: Real64
    | Lowshelf of cutOff: Real64 * gainDb: Real64
    | Highshelf of cutOff: Real64 * gainDb: Real64

module BiquadResponse =

    /// <summary>
    /// The response of a kind.
    /// </summary>
    /// <param name="kind">The kind with its plain numbers.</param>
    /// <returns>The response with the same numbers held by their bits.</returns>
    let ofKind kind =
        match kind with
        | BiquadKind.Lowpass(cutOff, quality) -> BiquadResponse.Lowpass(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.Highpass(cutOff, quality) -> BiquadResponse.Highpass(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.BandpassSkirt(cutOff, quality) -> BiquadResponse.BandpassSkirt(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.BandpassPeak(cutOff, quality) -> BiquadResponse.BandpassPeak(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.Notch(cutOff, quality) -> BiquadResponse.Notch(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.Allpass(cutOff, quality) -> BiquadResponse.Allpass(Real64.ofNumber cutOff, Real64.ofNumber quality)
        | BiquadKind.Peaking(cutOff, quality, gainDb) ->
            BiquadResponse.Peaking(Real64.ofNumber cutOff, Real64.ofNumber quality, Real64.ofNumber gainDb)
        | BiquadKind.Lowshelf(cutOff, gainDb) -> BiquadResponse.Lowshelf(Real64.ofNumber cutOff, Real64.ofNumber gainDb)
        | BiquadKind.Highshelf(cutOff, gainDb) -> BiquadResponse.Highshelf(Real64.ofNumber cutOff, Real64.ofNumber gainDb)

    /// <summary>
    /// The kind of a response.
    /// </summary>
    /// <param name="response">The response.</param>
    /// <returns>The kind with plain numbers, for the maker of the coefficients.</returns>
    let toKind response =
        match response with
        | BiquadResponse.Lowpass(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.Lowpass(cutOff, quality)
        | BiquadResponse.Highpass(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.Highpass(cutOff, quality)
        | BiquadResponse.BandpassSkirt(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.BandpassSkirt(cutOff, quality)
        | BiquadResponse.BandpassPeak(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.BandpassPeak(cutOff, quality)
        | BiquadResponse.Notch(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.Notch(cutOff, quality)
        | BiquadResponse.Allpass(Real64.Real64 cutOff, Real64.Real64 quality) -> BiquadKind.Allpass(cutOff, quality)
        | BiquadResponse.Peaking(Real64.Real64 cutOff, Real64.Real64 quality, Real64.Real64 gainDb) ->
            BiquadKind.Peaking(cutOff, quality, gainDb)
        | BiquadResponse.Lowshelf(Real64.Real64 cutOff, Real64.Real64 gainDb) -> BiquadKind.Lowshelf(cutOff, gainDb)
        | BiquadResponse.Highshelf(Real64.Real64 cutOff, Real64.Real64 gainDb) -> BiquadKind.Highshelf(cutOff, gainDb)

/// <summary>
/// The form of a level follower: the smooth decoupled peak detector or the smooth branching one.
/// </summary>
type FollowerForm =
    | Decoupled
    | Branching

/// <summary>
/// The ratio of a compressor's gain curve as a specification: a number, or a limiter.
/// </summary>
/// <remarks>
/// A limiter is a case and never a large number (ADR-0014 rule 8). The number is carried unchecked and `compile` refuses one outside the ratio's range.
/// </remarks>
[<RequireQualifiedAccess>]
type RatioSetting =
    | Finite of ratio: Real32
    | Limiting

module RatioSetting =

    /// <summary>
    /// A finite ratio.
    /// </summary>
    /// <param name="ratio">The ratio.</param>
    /// <returns>The setting that holds it by its bits.</returns>
    let finite ratio = RatioSetting.Finite(Real32.ofNumber ratio)

/// <summary>
/// One resonance of a modal bank as a patch holds it.
/// </summary>
type ModeSetting =
    {
        /// The frequency in hertz.
        ModeFrequency: Real32
        /// The seconds the resonance takes to fall by sixty decibels.
        ModeDecaySeconds: Real32
        /// The gain of the resonance in the sum.
        ModeGain: Real32
    }

/// <summary>
/// The primitives of a patch: one case per primitive of Fonia.Primitives, and the leaves the operators need.
/// </summary>
/// <remarks>
/// Every case holds its own parameters as typed fields and no function. A case that owns memory (an oscillator's phase,
/// a delay's line) holds the key of its node and is never shared; every other case is a pure function of its sources
/// and the clock, and building interns it. The sources of a node are not here but in its `Node`: `Prim.arity` says how
/// many it has. Frequencies are in hertz and every duration and clock is in seconds; the sample rate arrives with the render specification and `compile` converts (rules R5 to R7).
/// </remarks>
[<RequireQualifiedAccess>]
type Prim =
    | Input of port: int
    | Constant of value: Real32
    | Ramp of line: Line
    | Noise of key: NoiseKey
    | Envelope of segments: TimedSegment list
    | Gain of factor: Real32
    | RampedGain of line: Line
    | Multiply
    | Add
    | AmplitudeModulate of depth: Real32
    | Sine of key: NodeKey * tuning: Tuning
    | Operator of key: NodeKey * tuning: Tuning * index: Real32
    | Saw of key: NodeKey * tuning: Tuning
    | Pulse of key: NodeKey * duty: uint32 * tuning: Tuning
    | Triangle of key: NodeKey * tuning: Tuning
    | AdditiveWave of key: NodeKey * shape: AdditiveShape * tuning: Tuning
    | Bank of key: NodeKey * partials: PartialSpec list
    | Delay of key: NodeKey * seconds: Real64
    | StringLoop of key: NodeKey * read: StringRead * loss: Real32 * decay: Real32 * lowest: Real32
    | ShapedString of key: NodeKey * read: StringRead * loss: Real32 * decay: Real32 * lowest: Real32 * drive: Real32
    | BowedString of key: NodeKey * read: StringRead * loss: Real32 * decay: Real32 * lowest: Real32 * place: Real32 * contrast: Real32 * slip: Real32
    | ModalBank of key: NodeKey * modes: ModeSetting list
    | Pickup of key: NodeKey * read: StringRead * position: Real32 * response: PickupResponse * lowest: Real32
    | ModulatedDelay of key: NodeKey * least: Real64 * greatest: Real64
    | Biquad of key: NodeKey * response: BiquadResponse
    | OnePole of key: NodeKey * hertz: Real32
    | StateVariableFilter of key: NodeKey * output: StateVariableOutput * quality: Real64
    | Shaper of curve: ShaperCurve
    | Quantiser of bits: int
    | Hold of key: NodeKey * period: Real64
    | LevelFollower of key: NodeKey * form: FollowerForm * attack: Real32 * release: Real32
    | GainCurve of threshold: Real32 * ratio: RatioSetting * knee: Real32
    | DecibelLevel
    | DecibelGain
    | SampleSource of clip: Clip
    | ParameterPort of name: string * role: Role * defaultValue: Real32
    | Flow of expression: Fonia.Flow.Expression

module Prim =

    /// <summary>
    /// How many signals a primitive reads.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The number of sources a node of this primitive has; an oscillator with a driven tuning has one more, the frequency, after any modulator.</returns>
    let arity prim =
        match prim with
        | Prim.Biquad _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> 1
        | Prim.BowedString _ -> 3
        | Prim.ModulatedDelay _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.Pickup _
        | Prim.StateVariableFilter _ -> 2
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Bank _ -> 0
        | Prim.Sine(_, tuning)
        | Prim.Saw(_, tuning)
        | Prim.Pulse(_, _, tuning)
        | Prim.Triangle(_, tuning)
        | Prim.AdditiveWave(_, _, tuning) -> Tuning.sources tuning
        | Prim.Operator(_, tuning, _) -> 1 + Tuning.sources tuning
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Delay _ -> 1
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _ -> 2

    /// <summary>
    /// Whether a primitive owns memory beside the clock, and so is never shared.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>True for an oscillator with a phase and for a delay.</returns>
    let ownsMemory prim =
        match prim with
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> false
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _ -> true
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _ -> false
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _ -> true

    /// <summary>
    /// Whether the sources of a primitive are read from the past, so that its output does not depend on them at the same
    /// instant and they may stand later in the table.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>True for a delay, whose length is at least one sample.</returns>
    let readsPast prim =
        match prim with
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> false
        | Prim.Delay _ -> true
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _ -> false

    /// <summary>
    /// Whether the source at a position of a primitive is read from the past, so that it may stand later in the table.
    /// </summary>
    /// <param name="position">The position among the primitive's sources.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>True for every source of a delay and for the first source of a modulated delay, the signal that is written into its ring.</returns>
    let readsPastAt position prim =
        readsPast prim || (position = 0 && prim.IsModulatedDelay)

    /// <summary>
    /// The port a primitive reads from outside the patch.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The port's number for an input, none for every other primitive.</returns>
    let portOf prim =
        match prim with
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> None
        | Prim.Input port -> Some port
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _ -> None

    /// <summary>
    /// The key of a primitive that owns memory.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The key, or none for a primitive that owns no memory.</returns>
    let keyOf prim =
        match prim with
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> None
        | Prim.ModulatedDelay(key, _, _)
        | Prim.Biquad(key, _)
        | Prim.OnePole(key, _)
        | Prim.StateVariableFilter(key, _, _)
        | Prim.Hold(key, _)
        | Prim.LevelFollower(key, _, _, _)
        | Prim.StringLoop(key, _, _, _, _)
        | Prim.ShapedString(key, _, _, _, _, _)
        | Prim.BowedString(key, _, _, _, _, _, _, _)
        | Prim.ModalBank(key, _)
        | Prim.Pickup(key, _, _, _, _) -> Some key
        | Prim.Sine(key, _)
        | Prim.Operator(key, _, _)
        | Prim.Saw(key, _)
        | Prim.Pulse(key, _, _)
        | Prim.Triangle(key, _)
        | Prim.AdditiveWave(key, _, _)
        | Prim.Bank(key, _)
        | Prim.Delay(key, _) -> Some key
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _ -> None

    /// <summary>
    /// A primitive with another key.
    /// </summary>
    /// <param name="newKey">The key to give.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The primitive with its key replaced; a primitive that owns no memory is returned as it is.</returns>
    let withKey newKey prim =
        match prim with
        | Prim.ModulatedDelay(_, least, greatest) -> Prim.ModulatedDelay(newKey, least, greatest)
        | Prim.Biquad(_, response) -> Prim.Biquad(newKey, response)
        | Prim.OnePole(_, hertz) -> Prim.OnePole(newKey, hertz)
        | Prim.StateVariableFilter(_, output, quality) -> Prim.StateVariableFilter(newKey, output, quality)
        | Prim.Hold(_, period) -> Prim.Hold(newKey, period)
        | Prim.StringLoop(_, read, loss, decay, lowest) -> Prim.StringLoop(newKey, read, loss, decay, lowest)
        | Prim.ShapedString(_, read, loss, decay, lowest, drive) -> Prim.ShapedString(newKey, read, loss, decay, lowest, drive)
        | Prim.BowedString(_, read, loss, decay, lowest, place, contrast, slip) ->
            Prim.BowedString(newKey, read, loss, decay, lowest, place, contrast, slip)
        | Prim.ModalBank(_, modes) -> Prim.ModalBank(newKey, modes)
        | Prim.Pickup(_, read, position, response, lowest) -> Prim.Pickup(newKey, read, position, response, lowest)
        | Prim.LevelFollower(_, form, attack, release) -> Prim.LevelFollower(newKey, form, attack, release)
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> prim
        | Prim.Sine(_, tuning) -> Prim.Sine(newKey, tuning)
        | Prim.Operator(_, tuning, index) -> Prim.Operator(newKey, tuning, index)
        | Prim.Saw(_, tuning) -> Prim.Saw(newKey, tuning)
        | Prim.Pulse(_, duty, tuning) -> Prim.Pulse(newKey, duty, tuning)
        | Prim.Triangle(_, tuning) -> Prim.Triangle(newKey, tuning)
        | Prim.AdditiveWave(_, shape, tuning) -> Prim.AdditiveWave(newKey, shape, tuning)
        | Prim.Bank(_, partials) -> Prim.Bank(newKey, partials)
        | Prim.Delay(_, length) -> Prim.Delay(newKey, length)
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _ -> prim

    /// <summary>
    /// The rate of a primitive's output: a constant, a ramp read from the clock, or audio (ADR-0013 rule 5).
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The case that names the rate.</returns>
    let (|ConstantRate|RampRate|AudioRate|) prim =
        match prim with
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> AudioRate
        | Prim.Constant _ -> ConstantRate
        | Prim.Ramp _ -> RampRate
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _ -> AudioRate

/// <summary>
/// One node of a table: a primitive applied to the nodes its sources name by index.
/// </summary>
type Node =
    {
        /// What the node computes.
        Prim: Prim
        /// The indices of the nodes it reads, as many as the primitive's arity.
        Sources: int list
    }

module Node =

    /// <summary>
    /// The sources of a node that are read at the same instant, in order.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The sources whose position is not read from the past.</returns>
    let presentSources node =
        node.Sources
        |> List.indexed
        |> List.filter (fun (position, _) -> not (Prim.readsPastAt position node.Prim))
        |> List.map snd

    /// <summary>
    /// The sources of a node that are read from the past, in order.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The sources whose position is read from the past: the signal written into a delay's ring.</returns>
    let pastSources node =
        node.Sources
        |> List.indexed
        |> List.filter (fun (position, _) -> Prim.readsPastAt position node.Prim)
        |> List.map snd

    /// <summary>
    /// A node with a function applied to the sources that are read at the same instant.
    /// </summary>
    /// <param name="rename">The function.</param>
    /// <param name="node">The node.</param>
    /// <returns>The node with those sources renamed and the others as they were.</returns>
    let mapPresent rename node =
        { node with
            Sources =
                node.Sources
                |> List.mapi (fun position source ->
                    match Prim.readsPastAt position node.Prim with
                    | true -> source
                    | false -> rename source) }

    /// <summary>
    /// A node with a function applied to the sources that are read from the past.
    /// </summary>
    /// <param name="rename">The function.</param>
    /// <param name="node">The node.</param>
    /// <returns>The node with those sources renamed and the others as they were.</returns>
    let mapPast rename node =
        { node with
            Sources =
                node.Sources
                |> List.mapi (fun position source ->
                    match Prim.readsPastAt position node.Prim with
                    | true -> rename source
                    | false -> source) }

    /// <summary>
    /// A node with a function applied to every source, those read from the past and those read at the same instant.
    /// </summary>
    /// <param name="rename">The function.</param>
    /// <param name="node">The node.</param>
    /// <returns>The node with every source renamed.</returns>
    let mapAll rename node =
        { node with
            Sources = node.Sources |> List.map rename }
