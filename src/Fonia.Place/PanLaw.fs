namespace Fonia.Place

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The laws that turn a position between two loudspeakers into a gain for each.
/// </summary>
type PanLaw =
    | Linear
    | EqualPower
    | InBetween

/// <summary>
/// Why a number is not a position.
/// </summary>
type PanFault = PanNotANumber

/// <summary>
/// A gain for the left channel and one for the right.
/// </summary>
[<Struct>]
type PanGains =
    {
        /// The gain of the left channel.
        LeftGain: float32
        /// The gain of the right channel.
        RightGain: float32
    }

/// <summary>
/// A position between the left loudspeaker (zero) and the right (one).
/// </summary>
[<Struct>]
type PanPosition =
    private
        {
            /// The position, from zero to one.
            PositionFraction: float32
        }

/// <summary>
/// A pan of the stereo panner, from minus one (left) to one (right).
/// </summary>
type StereoPan =
    private
        {
            /// The pan, from minus one to one.
            PanValue: float32
        }

/// <summary>
/// What each of the two output channels of the stereo panner takes from each of the two input channels.
/// </summary>
type StereoMix =
    {
        /// The share of the left input in the left output.
        LeftFromLeft: float32
        /// The share of the right input in the left output.
        LeftFromRight: float32
        /// The share of the left input in the right output.
        RightFromLeft: float32
        /// The share of the right input in the right output.
        RightFromRight: float32
    }

module PanPosition =

    /// <summary>
    /// Makes a position, holding a number beyond the ends at the end.
    /// </summary>
    /// <param name="fraction">The position.</param>
    /// <returns>The position, or the fault when the number is not a number.</returns>
    /// <remarks>A not-a-number is refused; a number beyond the ends is held at the end, negative zero at positive zero.</remarks>
    let create fraction =
        match fraction with
        | nan when Single.IsNaN nan -> Error PanNotANumber
        | low when low <= 0.0f -> Ok { PositionFraction = 0.0f }
        | high when high >= 1.0f -> Ok { PositionFraction = 1.0f }
        | inside -> Ok { PositionFraction = inside }

    /// <summary>
    /// The position of a pan, for matching in place of an accessor.
    /// </summary>
    /// <param name="position">The position.</param>
    /// <returns>The fraction from zero to one.</returns>
    let (|Fraction|) position = position.PositionFraction

    let centre = { PositionFraction = 0.5f }

module StereoPan =

    /// <summary>
    /// Makes a pan, holding a number beyond the ends at the end.
    /// </summary>
    /// <param name="value">The pan.</param>
    /// <returns>The pan, or the fault when the number is not a number.</returns>
    /// <remarks>A not-a-number is refused; a number beyond the ends is held at the end, and a zero of either sign is stored as positive zero.</remarks>
    let create value =
        match value with
        | nan when Single.IsNaN nan -> Error PanNotANumber
        | low when low <= -1.0f -> Ok { PanValue = -1.0f }
        | high when high >= 1.0f -> Ok { PanValue = 1.0f }
        | zero when zero = 0.0f -> Ok { PanValue = 0.0f }
        | inside -> Ok { PanValue = inside }

    /// <summary>
    /// The value of a pan, for matching in place of an accessor.
    /// </summary>
    /// <param name="pan">The pan.</param>
    /// <returns>The value from minus one to one.</returns>
    let (|Value|) pan = pan.PanValue

module PanLaw =

    /// <summary>
    /// The cosine and sine of x pi over two from the kernels in turns.
    /// </summary>
    /// <param name="x">The position from zero to one.</param>
    /// <returns>The cosine of x pi over two and its sine.</returns>
    let private equalPower x =
        if x <= 0.5f then
            let t = x * 0.25f
            struct (Horner.even Cosine.turns.EvenNumbers t, Horner.odd Sine.turns.OddNumbers t)
        else
            let t = (1.0f - x) * 0.25f
            struct (Horner.odd Sine.turns.OddNumbers t, Horner.even Cosine.turns.EvenNumbers t)

    /// <summary>
    /// The gains of a law at a position.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="position">The position.</param>
    /// <returns>The gain of each channel.</returns>
    /// <remarks>The linear law, the equal-power law and the in-between law. The equal-power law is the Web Audio specification, section 6.3 (https://webaudio.github.io/web-audio-api/); the in-between law is Fonia-defined as the geometric mean of the linear and equal-power gains, minus 4.5 dB at the centre.</remarks>
    let gains law position =
        let (PanPosition.Fraction x) = position

        match law with
        | Linear -> { LeftGain = 1.0f - x; RightGain = x }
        | EqualPower ->
            let struct (cosine, sine) = equalPower x
            { LeftGain = cosine; RightGain = sine }
        | InBetween ->
            let struct (cosine, sine) = equalPower x
            { LeftGain = sqrt ((1.0f - x) * cosine); RightGain = sqrt (x * sine) }

module StereoMix =

    /// <summary>
    /// The mix of a stereo input panned to the left half: the right input joins the left output.
    /// </summary>
    /// <param name="gains">The gains of the law at the position in the left half.</param>
    /// <returns>The mix: the left input stays on the left, the right input is shared by both.</returns>
    let leftHalf gains =
        { LeftFromLeft = 1.0f
          LeftFromRight = gains.LeftGain
          RightFromLeft = 0.0f
          RightFromRight = gains.RightGain }

    /// <summary>
    /// The mix of a stereo input panned to the right half: the left input joins the right output.
    /// </summary>
    /// <param name="gains">The gains of the law at the position in the right half.</param>
    /// <returns>The mix: the right input stays on the right, the left input is shared by both.</returns>
    let rightHalf gains =
        { LeftFromLeft = gains.LeftGain
          LeftFromRight = 0.0f
          RightFromLeft = gains.RightGain
          RightFromRight = 1.0f }

module StereoPanner =

    /// <summary>
    /// The gains of the stereo panner for a mono input.
    /// </summary>
    /// <param name="pan">The pan.</param>
    /// <returns>The gain of each output channel.</returns>
    /// <remarks>The Web Audio specification, section 6.3 (https://webaudio.github.io/web-audio-api/).</remarks>
    let mono pan =
        let (StereoPan.Value value) = pan
        PanLaw.gains EqualPower { PositionFraction = (value + 1.0f) / 2.0f }

    /// <summary>
    /// The mix of the stereo panner for a stereo input.
    /// </summary>
    /// <param name="pan">The pan.</param>
    /// <returns>What each output takes from each input.</returns>
    /// <remarks>The Web Audio specification, section 6.3 (https://webaudio.github.io/web-audio-api/).</remarks>
    let stereo pan =
        let (StereoPan.Value value) = pan

        if value <= 0.0f then
            StereoMix.leftHalf (PanLaw.gains EqualPower { PositionFraction = value + 1.0f })
        else
            StereoMix.rightHalf (PanLaw.gains EqualPower { PositionFraction = value })

module PanBlock =

    /// <summary>
    /// Holds a position at the ends as PanPosition.create holds it.
    /// </summary>
    /// <param name="fraction">The position.</param>
    /// <returns>The position held at zero or one.</returns>
    /// <remarks>A not-a-number is left as it is; the caller refuses it before the block is applied.</remarks>
    let private holdNumber fraction =
        match fraction with
        | low when low <= 0.0f -> 0.0f
        | high when high >= 1.0f -> 1.0f
        | inside -> inside

    /// <summary>
    /// Holds four positions at the ends, each as holdNumber holds it.
    /// </summary>
    /// <param name="fractions">The positions.</param>
    /// <returns>The positions held at zero or one.</returns>
    /// <remarks>A not-a-number is left as it is in its lane; the caller refuses it before the block is applied.</remarks>
    let private holdLanes fractions =
        let atZero = Vector128.ConditionalSelect(Vector128.LessThanOrEqual(fractions, Vector128<float32>.Zero), Vector128<float32>.Zero, fractions)
        Vector128.ConditionalSelect(Vector128.GreaterThanOrEqual(fractions, Vector128.Create 1.0f), Vector128.Create 1.0f, atZero)

    /// <summary>
    /// The cosine and sine of x pi over two by the scalar kernels of PanLaw.gains, as a struct tuple so that nothing is allocated.
    /// </summary>
    /// <param name="x">The held position.</param>
    /// <returns>The cosine and the sine.</returns>
    let private equalPowerNumber x =
        if x <= 0.5f then
            let t = x * 0.25f
            struct (Horner.even Cosine.turns.EvenNumbers t, Horner.odd Sine.turns.OddNumbers t)
        else
            let t = (1.0f - x) * 0.25f
            struct (Horner.odd Sine.turns.OddNumbers t, Horner.even Cosine.turns.EvenNumbers t)

    /// <summary>
    /// The cosine and sine of x pi over two for four lanes, each branch computed and then selected.
    /// </summary>
    /// <param name="x">The held positions.</param>
    /// <returns>The cosines and the sines.</returns>
    let private equalPowerLanes x =
        let low = Vector128.LessThanOrEqual(x, Vector128.Create 0.5f)
        let tLow = x * Vector128.Create 0.25f
        let lowCosine = Horner.even Cosine.turns.EvenLanes tLow
        let lowSine = Horner.odd Sine.turns.OddLanes tLow
        let tHigh = (Vector128.Create 1.0f - x) * Vector128.Create 0.25f
        let highCosine = Horner.odd Sine.turns.OddLanes tHigh
        let highSine = Horner.even Cosine.turns.EvenLanes tHigh
        struct (Vector128.ConditionalSelect(low, lowCosine, highCosine), Vector128.ConditionalSelect(low, lowSine, highSine))

    /// <summary>
    /// The left gain of the linear law as a body over a block.
    /// </summary>
    [<Struct>]
    type private LinearLeftBody =
        | LinearLeftBody

        interface IMapBody with
            /// <summary>The left gain of the linear law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>One minus the held position.</returns>
            member _.Number value = 1.0f - holdNumber value
            /// <summary>The left gain of the linear law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>One minus each held position.</returns>
            member _.Lanes values = Vector128.Create 1.0f - holdLanes values

    /// <summary>
    /// The right gain of the linear law as a body over a block.
    /// </summary>
    [<Struct>]
    type private LinearRightBody =
        | LinearRightBody

        interface IMapBody with
            /// <summary>The right gain of the linear law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>The held position.</returns>
            member _.Number value = holdNumber value
            /// <summary>The right gain of the linear law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>The held positions.</returns>
            member _.Lanes values = holdLanes values

    /// <summary>
    /// The left gain of the equal-power law as a body over a block.
    /// </summary>
    [<Struct>]
    type private EqualPowerLeftBody =
        | EqualPowerLeftBody

        interface IMapBody with
            /// <summary>The left gain of the equal-power law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>The cosine of the held position times pi over two.</returns>
            member _.Number value =
                let x = holdNumber value
                let struct (cosine, _) = equalPowerNumber x
                cosine
            /// <summary>The left gain of the equal-power law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>The cosines of the held positions times pi over two.</returns>
            member _.Lanes values =
                let x = holdLanes values
                let struct (cosine, _) = equalPowerLanes x
                cosine

    /// <summary>
    /// The right gain of the equal-power law as a body over a block.
    /// </summary>
    [<Struct>]
    type private EqualPowerRightBody =
        | EqualPowerRightBody

        interface IMapBody with
            /// <summary>The right gain of the equal-power law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>The sine of the held position times pi over two.</returns>
            member _.Number value =
                let x = holdNumber value
                let struct (_, sine) = equalPowerNumber x
                sine
            /// <summary>The right gain of the equal-power law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>The sines of the held positions times pi over two.</returns>
            member _.Lanes values =
                let x = holdLanes values
                let struct (_, sine) = equalPowerLanes x
                sine

    /// <summary>
    /// The left gain of the in-between law as a body over a block.
    /// </summary>
    [<Struct>]
    type private InBetweenLeftBody =
        | InBetweenLeftBody

        interface IMapBody with
            /// <summary>The left gain of the in-between law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>The square root of one minus the held position times the equal-power cosine.</returns>
            member _.Number value =
                let x = holdNumber value
                let struct (cosine, _) = equalPowerNumber x
                sqrt ((1.0f - x) * cosine)
            /// <summary>The left gain of the in-between law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>The square roots of one minus each held position times the equal-power cosine.</returns>
            member _.Lanes values =
                let x = holdLanes values
                let struct (cosine, _) = equalPowerLanes x
                Vector128.Sqrt((Vector128.Create 1.0f - x) * cosine)

    /// <summary>
    /// The right gain of the in-between law as a body over a block.
    /// </summary>
    [<Struct>]
    type private InBetweenRightBody =
        | InBetweenRightBody

        interface IMapBody with
            /// <summary>The right gain of the in-between law at one position.</summary>
            /// <param name="value">The position.</param>
            /// <returns>The square root of the held position times the equal-power sine.</returns>
            member _.Number value =
                let x = holdNumber value
                let struct (_, sine) = equalPowerNumber x
                sqrt (x * sine)
            /// <summary>The right gain of the in-between law at four positions.</summary>
            /// <param name="values">The positions.</param>
            /// <returns>The square roots of each held position times the equal-power sine.</returns>
            member _.Lanes values =
                let x = holdLanes values
                let struct (_, sine) = equalPowerLanes x
                Vector128.Sqrt(x * sine)

    /// <summary>
    /// The left gain of a law at each position of a block, four positions at a time.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="positions">The positions read.</param>
    /// <param name="target">The block written; it may be the positions themselves.</param>
    /// <remarks>
    /// Each position is held at the ends as PanPosition.create holds it and the result is bit for bit the left gain of
    /// PanLaw.gains at the held position. A not-a-number is a precondition the engine checks and refuses before the block
    /// is applied; this function carries it through the law as the scalar expression does.
    /// </remarks>
    let leftLanes law positions target =
        match law with
        | Linear -> BlockApplication.mapLanes LinearLeftBody positions target
        | EqualPower -> BlockApplication.mapLanes EqualPowerLeftBody positions target
        | InBetween -> BlockApplication.mapLanes InBetweenLeftBody positions target

    /// <summary>
    /// The right gain of a law at each position of a block, four positions at a time.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="positions">The positions read.</param>
    /// <param name="target">The block written; it may be the positions themselves.</param>
    /// <remarks>
    /// Each position is held at the ends as PanPosition.create holds it and the result is bit for bit the right gain of
    /// PanLaw.gains at the held position. A not-a-number is a precondition the engine checks and refuses before the block
    /// is applied; this function carries it through the law as the scalar expression does.
    /// </remarks>
    let rightLanes law positions target =
        match law with
        | Linear -> BlockApplication.mapLanes LinearRightBody positions target
        | EqualPower -> BlockApplication.mapLanes EqualPowerRightBody positions target
        | InBetween -> BlockApplication.mapLanes InBetweenRightBody positions target

    /// <summary>
    /// The left gain of a law at each position of a block, one position at a time.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="positions">The positions read.</param>
    /// <param name="target">The block written; it may be the positions themselves.</param>
    /// <remarks>
    /// Each position is held at the ends as PanPosition.create holds it and the result is bit for bit the left gain of
    /// PanLaw.gains at the held position. A not-a-number is a precondition the engine checks and refuses before the block
    /// is applied; this function carries it through the law as the scalar expression does.
    /// </remarks>
    let leftNumbers law positions target =
        match law with
        | Linear -> BlockApplication.mapNumbers LinearLeftBody positions target
        | EqualPower -> BlockApplication.mapNumbers EqualPowerLeftBody positions target
        | InBetween -> BlockApplication.mapNumbers InBetweenLeftBody positions target

    /// <summary>
    /// The right gain of a law at each position of a block, one position at a time.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="positions">The positions read.</param>
    /// <param name="target">The block written; it may be the positions themselves.</param>
    /// <remarks>
    /// Each position is held at the ends as PanPosition.create holds it and the result is bit for bit the right gain of
    /// PanLaw.gains at the held position. A not-a-number is a precondition the engine checks and refuses before the block
    /// is applied; this function carries it through the law as the scalar expression does.
    /// </remarks>
    let rightNumbers law positions target =
        match law with
        | Linear -> BlockApplication.mapNumbers LinearRightBody positions target
        | EqualPower -> BlockApplication.mapNumbers EqualPowerRightBody positions target
        | InBetween -> BlockApplication.mapNumbers InBetweenRightBody positions target
