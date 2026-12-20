namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// How the frequency of a partial moves: held, or following a ramp of frequency in hertz read from the clock.
/// </summary>
type PartialFrequency =
    | Steady of frequency: float<hertz>
    | Sweeping of frequency: Ramp

/// <summary>
/// How the level of a partial moves: held, or following a ramp read from the clock.
/// </summary>
type PartialLevel =
    | Constant of level: float32
    | Moving of level: Ramp

/// <summary>
/// One sine of a bank.
/// </summary>
type Partial =
    {
        /// How its frequency moves.
        Frequency: PartialFrequency
        /// How its level moves; a negative level is a sine of the opposite sign.
        Level: PartialLevel
        /// Its phase at the start of the bank, before any block.
        StartPhase: Phase
    }

/// <summary>
/// An additive bank: the sample rate and the partials, in the order in which they are summed.
/// </summary>
type Bank =
    {
        /// The sample rate.
        Rate: SampleRate
        /// The partials in order; the order is that of the sum.
        Partials: Partial list
    }

module AdditiveBank =

    /// <summary>
    /// What fixes the level a partial contributes at each sample of a block.
    /// </summary>
    [<Struct>]
    type private Contribution =
        {
            /// How the level moves.
            LevelMoves: PartialLevel
            /// How the frequency moves.
            FrequencyMoves: PartialFrequency
            /// Half the sample rate in hertz, exact.
            Limit: float
            /// The absolute clock of the first sample of the block.
            Clock: int64
        }

    /// <summary>
    /// The level a partial contributes at the clock of an index: its level, or zero where its frequency is at or above half
    /// the rate in magnitude or has no meaning.
    /// </summary>
    /// <param name="contribution">What fixes the level.</param>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The level.</returns>
    let private levelAt contribution index =
        let clock = (contribution.Clock + int64 index) * 1L<sample>

        let frequency =
            match contribution.FrequencyMoves with
            | Steady steady -> steady / 1.0<hertz>
            | Sweeping ramp -> Ramp.valueAt ramp clock

        match abs frequency < contribution.Limit, contribution.LevelMoves with
        | false, _ -> 0.0f
        | true, Constant level -> level
        | true, Moving ramp -> float32 (Ramp.valueAt ramp clock)

    /// <summary>
    /// A body that gives the level a partial contributes over a block generated from the index of each sample.
    /// </summary>
    [<Struct>]
    type private ContributionBody =
        {
            /// What fixes the level.
            Contribution: Contribution
        }

        interface IIndexBody with
            /// <summary>The level at the clock of an index.</summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The level.</returns>
            member body.Number index = levelAt body.Contribution index

            /// <summary>The same level at four consecutive indices.</summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four levels.</returns>
            member body.Lanes first =
                Vector128.Create(levelAt body.Contribution first, levelAt body.Contribution (first + 1), levelAt body.Contribution (first + 2), levelAt body.Contribution (first + 3))

    /// <summary>
    /// A body that is zero at every index, to begin a sum from positive zero.
    /// </summary>
    [<Struct>]
    type private Silence =
        | Silence

        interface IIndexBody with
            /// <summary>Positive zero.</summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>Zero.</returns>
            member _.Number _ = 0.0f
            /// <summary>Positive zero in four lanes.</summary>
            /// <param name="first">The index of the first lane.</param>
            /// <returns>Zeros.</returns>
            member _.Lanes _ = Vector128<float32>.Zero

    /// <summary>
    /// The sum of two blocks as a body.
    /// </summary>
    [<Struct>]
    type private Add =
        | Add

        interface IPairBody with
            /// <summary>The sum of two numbers, rounded once.</summary>
            /// <param name="first">The number of the first block.</param>
            /// <param name="second">The number of the second block.</param>
            /// <returns>The sum.</returns>
            member _.Number(first, second) = first + second
            /// <summary>The sum of four pairs of numbers.</summary>
            /// <param name="first">Four numbers of the first block.</param>
            /// <param name="second">Four numbers of the second block.</param>
            /// <returns>The four sums.</returns>
            member _.Lanes(first, second) = first + second

    /// <summary>
    /// The two forms of filling a block.
    /// </summary>
    type private Form =
        | ByNumbers
        | ByLanes

    /// <summary>
    /// The phases the partials of a bank start from: the first state of the first block.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <returns>One phase for each partial, in the order of the partials.</returns>
    let startPhases bank = bank.Partials |> List.map _.StartPhase

    /// <summary>
    /// Adds one partial to a block: its sine times its contribution, added to what the block holds.
    /// </summary>
    /// <param name="form">The form that fills the block.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="partial">The partial.</param>
    /// <param name="phase">The phase of the partial at the first sample.</param>
    /// <param name="sines">A block the caller owns, as long as the target, overwritten.</param>
    /// <param name="levels">A block the caller owns, as long as the target, overwritten.</param>
    /// <param name="target">The sum so far, to which the partial's term is added.</param>
    /// <returns>The phase of the partial at the sample after the last.</returns>
    let private addPartial form rate clock partial phase (sines: Span<float32>) (levels: Span<float32>) (target: Span<float32>) =
        let pitch =
            match partial.Frequency with
            | Steady frequency -> Pitch.held rate frequency
            | Sweeping ramp -> Pitch.gliding rate ramp

        let (SampleRate.Hertz hertz) = rate

        let contribution =
            { Contribution =
                { LevelMoves = partial.Level
                  FrequencyMoves = partial.Frequency
                  Limit = float hertz / 2.0
                  Clock = clock } }

        let at = clock * 1L<sample>

        match form with
        | ByNumbers ->
            let next = SineOscillator.fillNumbers pitch phase at sines
            BlockApplication.fillNumbers contribution levels
            BlockApplication.zipNumbers Multiply (Span<float32>.op_Implicit sines) (Span<float32>.op_Implicit levels) sines
            BlockApplication.zipNumbers Add (Span<float32>.op_Implicit target) (Span<float32>.op_Implicit sines) target
            next
        | ByLanes ->
            let next = SineOscillator.fillLanes pitch phase at sines
            BlockApplication.fillLanes contribution levels
            BlockApplication.zipLanes Multiply (Span<float32>.op_Implicit sines) (Span<float32>.op_Implicit levels) sines
            BlockApplication.zipLanes Add (Span<float32>.op_Implicit target) (Span<float32>.op_Implicit sines) target
            next

    /// <summary>
    /// Adds every partial to a block in the order of the list, carrying the phases.
    /// </summary>
    /// <param name="form">The form that fills the block.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="partials">The partials not yet added.</param>
    /// <param name="phases">The phases of the partials not yet added; a partial without one starts from its own start phase.</param>
    /// <param name="sines">A block the caller owns, as long as the target.</param>
    /// <param name="levels">A block the caller owns, as long as the target.</param>
    /// <param name="target">The sum so far.</param>
    /// <returns>The phases after the block, in the order of the partials.</returns>
    /// <remarks>
    /// The list is built by recursion that is not a tail call, so that the one list cell of each partial is the whole of what
    /// the block allocates: the depth is the number of partials, one small frame each.
    /// </remarks>
    let rec private addPartials form rate clock partials phases (sines: Span<float32>) (levels: Span<float32>) (target: Span<float32>) =
        match partials with
        | [] -> []
        | partial :: rest ->
            let phase, remaining =
                match phases with
                | [] -> partial.StartPhase, []
                | head :: tail -> head, tail

            let next = addPartial form rate clock partial phase sines levels target
            next :: addPartials form rate clock rest remaining sines levels target

    /// <summary>
    /// Fills a block with the sum of the partials of a bank by one of the two forms.
    /// </summary>
    /// <param name="form">The form that fills the block.</param>
    /// <param name="bank">The bank.</param>
    /// <param name="phases">The phases of the partials at the first sample.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="sines">A block the caller owns.</param>
    /// <param name="levels">A block the caller owns.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phases at the sample after the last.</returns>
    let private fill form bank phases clock (sines: Span<float32>) (levels: Span<float32>) (target: Span<float32>) =
        let count = min (min sines.Length levels.Length) target.Length
        let written = target.Slice(0, count)
        BlockApplication.fillNumbers Silence written
        addPartials form bank.Rate (clock / 1L<sample>) bank.Partials phases (sines.Slice(0, count)) (levels.Slice(0, count)) written

    /// <summary>
    /// Fills a block with the sum of the partials of a bank, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <param name="phases">The phases of the partials at the first sample: the state the previous block returned; a
    /// partial without one starts from its start phase, so the empty list is the state of the first block.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="sines">A block the caller owns, overwritten.</param>
    /// <param name="levels">A block the caller owns, overwritten.</param>
    /// <param name="target">The block written, as many samples as the three spans hold.</param>
    /// <returns>The phase of each partial at the sample after the last: the state for the next block.</returns>
    /// <remarks>
    /// The sum has a fixed order, written here as ADR-0002 rule 4 asks. For each sample the sum begins at positive zero and
    /// the terms of the partials are added one after another in the order of the list of partials: ((0 + t1) + t2) + t3 and
    /// so on. The term of a partial is the sine of its integer phase (the sine oscillator's own unfold, so the phase is the
    /// reference's) times its level at the sample's clock, two float32 operations rounded once each, then the addition.
    /// Nothing depends on the hardware or on how the block is cut.
    /// A partial whose frequency, at the clock of a sample, is at or above half the rate in magnitude, or has no meaning,
    /// contributes exactly zero to that sample; its phase goes on as the oscillator carries it. A partial that sweeps across
    /// the limit therefore steps: its term stops at once, and no smoothing is done here.
    /// </remarks>
    let fillNumbers bank phases clock sines levels target = fill ByNumbers bank phases clock sines levels target

    /// <summary>
    /// Fills a block with the sum of the partials of a bank, four samples at a time.
    /// </summary>
    /// <param name="bank">The bank.</param>
    /// <param name="phases">The phases of the partials at the first sample.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="sines">A block the caller owns, overwritten.</param>
    /// <param name="levels">A block the caller owns, overwritten.</param>
    /// <param name="target">The block written, as many samples as the three spans hold.</param>
    /// <returns>The phases after the block, as fillNumbers gives them.</returns>
    let fillLanes bank phases clock sines levels target = fill ByLanes bank phases clock sines levels target
