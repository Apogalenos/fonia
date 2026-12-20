namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The damping of a state-variable filter whose cut-off moves: one over a quality inside the filter's range, in float32.
/// </summary>
[<Struct>]
type StateVariableDamping =
    private
        {
            /// One over the quality, narrowed as the fixed filter narrows it.
            Reciprocal: float32
        }

module StateVariableDamping =

    /// <summary>
    /// The damping of a quality.
    /// </summary>
    /// <param name="quality">The quality.</param>
    /// <returns>The damping, or the refusal.</returns>
    let create quality =
        if quality >= BiquadCoefficients.leastQuality && quality <= BiquadCoefficients.greatestQuality then
            Ok { Reciprocal = 1.0f / float32 quality }
        else
            Error [ QualityOutsideRange(quality, BiquadCoefficients.leastQuality, BiquadCoefficients.greatestQuality) ]

    /// <summary>
    /// The damping as a number, to match on.
    /// </summary>
    /// <param name="damping">The damping.</param>
    /// <returns>One over the quality, in float32.</returns>
    let (|Damping|) damping = damping.Reciprocal

module MovingStateVariableFilter =

    /// <summary>
    /// The cut-off held within its range.
    /// </summary>
    /// <param name="fraction">The cut-off as a fraction of the sample rate.</param>
    /// <returns>The held cut-off.</returns>
    /// <remarks>
    /// Above the highest fraction the result is the highest fraction, above positive zero it is the value itself, and
    /// positive zero of either sign, anything negative and a not-a-number give positive zero.
    /// </remarks>
    let heldCutOff fraction =
        let highest = float32 BiquadCoefficients.highestCutOffFraction
        match fraction with
        | value when value > highest -> highest
        | value when value > 0.0f -> value
        | _ -> 0.0f

    /// <summary>
    /// The held cut-off turned into a warp, as a body for the application to a block: the scalar form and the lane form give the same bits.
    /// </summary>
    [<Struct>]
    type HeldWarp =
        | HeldWarp

        interface IMapBody with
            /// <summary>The warp of one held cut-off.</summary>
            /// <param name="value">The cut-off as a fraction of the sample rate.</param>
            /// <returns>The tangent of pi times the held cut-off.</returns>
            member _.Number value = Tangent.number (heldCutOff value)
            /// <summary>The warp of four held cut-offs, each lane as Number gives it.</summary>
            /// <param name="values">The four cut-offs as fractions of the sample rate.</param>
            /// <returns>The tangents of pi times the four held cut-offs.</returns>
            member _.Lanes values =
                let highest = float32 BiquadCoefficients.highestCutOffFraction
                let held =
                    Vector128.ConditionalSelect(
                        Vector128.GreaterThan(values, Vector128<float32>.Zero),
                        Vector128.Min(values, Vector128.Create highest),
                        Vector128<float32>.Zero
                    )
                Tangent.lanes held

    /// <summary>
    /// The moving state-variable filter as a controlled recurrence body: its output and damping held to step a state by
    /// one sample under a warp.
    /// </summary>
    [<Struct>]
    type private MovingBody =
        {
            /// The output written.
            Output: StateVariableOutput
            /// The damping, one over the quality.
            Damping: float32
        }

        interface IControlledRecurrenceBody<StateVariableState> with
            /// <summary>Steps the moving state-variable filter by one sample, in float32 and in the trapezoidal order.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The sample read.</param>
            /// <param name="control">The warp of the cut-off at the sample.</param>
            /// <returns>The sample written and the state after it.</returns>
            member body.Step(state, value, control) =
                let g = control
                let k = body.Damping
                let s = g + k
                let m = g * s
                let d = 1.0f + m
                let w1 = 1.0f / d
                let w2 = g * w1
                let w3 = g * w2
                StateVariableFilter.advance body.Output k w1 w2 w3 state value

    /// <summary>
    /// A cut-off in hertz as the fraction of the rate the kernel takes (docs/spec/phase-conversions.md, R8).
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="hertz">The cut-off in hertz.</param>
    /// <returns>The value widened to float64, divided once by the rate and narrowed once to float32; a not-a-number and the infinities keep their kind.</returns>
    /// <remarks>It is the same bits as one float32 division by the rate, which is exact for a rate under 2^24, and as one multiplication by the float64 reciprocal; it is the quotient the cookbook filters make of their cut-off.</remarks>
    let fractionOfHertz rate hertz =
        let (SampleRate.Hertz rendered) = rate

        match Single.IsNaN hertz with
        | true -> hertz
        | false -> float32 (float hertz / float rendered)

    /// <summary>
    /// The cut-off in hertz turned into a warp, as a body for the application to a block: the conversion of R8, then the hold, then the tangent; the scalar form and the lane form give the same bits.
    /// </summary>
    [<Struct>]
    type private HertzWarp =
        {
            /// The rate in hertz, widened to float64.
            Rate: float
        }

        interface IMapBody with
            /// <summary>The warp of one cut-off in hertz.</summary>
            /// <param name="value">The cut-off in hertz.</param>
            /// <returns>The tangent of pi times the held fraction of the rate.</returns>
            member body.Number value = Tangent.number (heldCutOff (float32 (float value / body.Rate)))
            /// <summary>The warp of four cut-offs in hertz, each lane as Number gives it.</summary>
            /// <param name="values">The four cut-offs in hertz.</param>
            /// <returns>The tangents of pi times the four held fractions.</returns>
            member body.Lanes values =
                let rate = Vector128.Create body.Rate
                let lower = Vector128.WidenLower values / rate
                let upper = Vector128.WidenUpper values / rate
                let fractions = Vector128.Narrow(lower, upper)
                let highest = float32 BiquadCoefficients.highestCutOffFraction
                let held =
                    Vector128.ConditionalSelect(
                        Vector128.GreaterThan(fractions, Vector128<float32>.Zero),
                        Vector128.Min(fractions, Vector128.Create highest),
                        Vector128<float32>.Zero
                    )
                Tangent.lanes held

    /// <summary>
    /// Filters a block under a warp of its cut-off block.
    /// </summary>
    /// <param name="warp">The body that turns a cut-off into its warp.</param>
    /// <param name="output">The output written.</param>
    /// <param name="damping">The damping.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="cutOffs">The cut-off of each sample.</param>
    /// <param name="scratch">The block lent for the warp of each sample.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The state after the block.</returns>
    let inline private fillWith warp output damping state (cutOffs: ReadOnlySpan<float32>) (scratch: Span<float32>) (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        let count = min (min cutOffs.Length scratch.Length) (min source.Length target.Length)
        let cutOffSlice = cutOffs.Slice(0, count)
        let scratchSlice = scratch.Slice(0, count)
        let sourceSlice = source.Slice(0, count)
        let targetSlice = target.Slice(0, count)
        BlockApplication.mapLanes warp cutOffSlice scratchSlice
        let (StateVariableDamping.Damping k) = damping
        BlockApplication.controlledRecurrence { Output = output; Damping = k } state (Span<float32>.op_Implicit scratchSlice) sourceSlice targetSlice

    /// <summary>
    /// Filters a block whose cut-off is a block.
    /// </summary>
    /// <param name="output">The output written.</param>
    /// <param name="damping">The damping.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="cutOffs">The cut-off of each sample as a fraction of the rate.</param>
    /// <param name="scratch">The block lent for the warp of each sample.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// The cut-off block is a fraction of the sample rate per sample, so a constant block is the fixed filter's
    /// float32 (cutOff / rate) and the two forms agree bit for bit. Each cut-off is held in [0, 0.45] of the sample rate
    /// sample by sample: a value beyond the edge is held at the edge, and a not-a-number, minus zero and anything below
    /// zero give positive zero, the lowest cut-off. After the call the scratch holds the warp of each sample. As many
    /// samples are processed as the shortest of the four spans holds. ADR-0014 rules 5 and 6; ADR-0010.
    /// </remarks>
    let fill output damping state cutOffs scratch source target =
        fillWith HeldWarp output damping state cutOffs scratch source target

    /// <summary>
    /// Filters a block whose cut-off is a block of hertz.
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="output">The output written.</param>
    /// <param name="damping">The damping.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="cutOffs">The cut-off of each sample in hertz.</param>
    /// <param name="scratch">The block lent for the warp of each sample.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// Each cut-off is converted to a fraction of the rate by R8, held in [0, 0.45] as the kernel holds it, and the rest is the kernel of `fill`: the output is the kernel's fed the fractions the rule gives. The conversion comes before the hold (docs/spec/phase-conversions.md, R8). ADR-0004, addition, rules A and B.
    /// </remarks>
    let fillHertz rate output damping state cutOffs scratch source target =
        let (SampleRate.Hertz rendered) = rate
        fillWith { Rate = float rendered } output damping state cutOffs scratch source target
