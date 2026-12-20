namespace Fonia.Place

open System
open System.Runtime.Intrinsics
open Fonia.Kernels
open Fonia.Primitives

[<Measure>]
type metre

/// <summary>
/// Why a distance between a source and the listener is refused.
/// </summary>
type SeparationFault = SeparationOutsideRange of metres: float32<metre>

/// <summary>
/// Why the parameters of a distance model are refused.
/// </summary>
type AttenuationFault =
    | ReferenceDistanceOutsideRange of metres: float32<metre>
    | MaximumDistanceOutsideRange of metres: float32<metre>
    | RolloffOutsideRange of rolloff: float32

/// <summary>
/// Why the parameters of the low-pass tied to distance are refused.
/// </summary>
type LowPassFault =
    | OpenCutOffOutsideRange of hertz: float<hertz>
    | FloorCutOffOutsideRange of hertz: float<hertz>
    | ReachOutsideRange of metres: float<metre>
    | FalloffOutsideRange of perMetre: float</metre>

/// <summary>
/// The distance from the listener to a source: a finite number of metres, zero or more.
/// </summary>
[<Struct>]
type Separation =
    private
        {
            /// The distance in metres.
            SeparationMetres: float32
        }

/// <summary>
/// The linear model of the Web Audio specification: the gain falls in a line from the reference distance to the greatest.
/// </summary>
type LinearAttenuation =
    private
        {
            /// The reference distance in metres.
            LinearReference: float32
            /// The greatest distance in metres.
            LinearGreatest: float32
            /// The rolloff factor, from zero to one.
            LinearRolloff: float32
        }

/// <summary>
/// The inverse model of the Web Audio specification.
/// </summary>
type InverseAttenuation =
    private
        {
            /// The reference distance in metres.
            InverseReference: float32
            /// The rolloff factor.
            InverseRolloff: float32
        }

/// <summary>
/// The exponential model of the Web Audio specification.
/// </summary>
type ExponentialAttenuation =
    private
        {
            /// The reference distance in metres.
            ExponentialReference: float32
            /// The rolloff factor.
            ExponentialRolloff: float32
        }

/// <summary>
/// One of the three distance models of the Web Audio specification, with its parameters.
/// </summary>
type DistanceModel =
    | LinearModel of LinearAttenuation
    | InverseModel of InverseAttenuation
    | ExponentialModel of ExponentialAttenuation

/// <summary>
/// The law of the low-pass tied to distance: the cut-off falls from the open cut-off as the source moves beyond the reach.
/// </summary>
type DistanceLowPass =
    private
        {
            /// The cut-off of a near source, in hertz.
            OpenCutOff: float
            /// The lowest cut-off the law gives, in hertz.
            FloorCutOff: float
            /// The distance up to which the cut-off stays open, in metres.
            Reach: float
            /// The fall of the cut-off beyond the reach: the cut-off is the open cut-off over one plus this times the metres beyond the reach, per metre.
            Falloff: float
        }

module Separation =

    /// <summary>
    /// Makes a distance.
    /// </summary>
    /// <param name="metres">The distance.</param>
    /// <returns>The distance, or the fault with the number.</returns>
    let create metres =
        if not (System.Single.IsFinite(float32 metres)) || metres < 0.0f<metre> then
            Error(SeparationOutsideRange metres)
        else
            Ok { SeparationMetres = float32 metres + 0.0f }

    /// <summary>
    /// Makes a distance from a length in double that the caller's own geometry gives, holding it below the largest float32.
    /// </summary>
    /// <param name="metres">The length in metres, finite and at least zero.</param>
    /// <returns>The distance, held at 3.0e38 metres, in float32.</returns>
    /// <remarks>
    /// For a length that is a square root of finite sums and so cannot be negative or not finite: no Result to allocate on a path that runs at every sample. A caller that holds numbers from outside uses create.
    /// </remarks>
    let held metres =
        { SeparationMetres = float32 (min metres 3.0e38) + 0.0f }

    /// <summary>
    /// The distance, for matching in place of an accessor.
    /// </summary>
    /// <param name="separation">The distance.</param>
    /// <returns>The metres.</returns>
    let (|Metres|) separation = separation.SeparationMetres

module LinearAttenuation =

    /// <summary>
    /// Makes the linear model.
    /// </summary>
    /// <param name="reference">The reference distance.</param>
    /// <param name="greatest">The greatest distance.</param>
    /// <param name="rolloff">The rolloff factor.</param>
    /// <returns>The model, or the fault with the number.</returns>
    let create reference greatest rolloff =
        match
            System.Single.IsFinite(float32 reference),
            reference >= 0.0f<metre>,
            System.Single.IsFinite(float32 greatest),
            greatest > 0.0f<metre>,
            System.Single.IsFinite rolloff,
            rolloff >= 0.0f,
            rolloff <= 1.0f
        with
        | false, _, _, _, _, _, _
        | _, false, _, _, _, _, _ -> Error(ReferenceDistanceOutsideRange reference)
        | _, _, false, _, _, _, _
        | _, _, _, false, _, _, _ -> Error(MaximumDistanceOutsideRange greatest)
        | _, _, _, _, false, _, _
        | _, _, _, _, _, false, _
        | _, _, _, _, _, _, false -> Error(RolloffOutsideRange rolloff)
        | true, true, true, true, true, true, true ->
            Ok
                { LinearReference = float32 reference + 0.0f
                  LinearGreatest = float32 greatest
                  LinearRolloff = rolloff }

module InverseAttenuation =

    /// <summary>
    /// Makes the inverse model.
    /// </summary>
    /// <param name="reference">The reference distance.</param>
    /// <param name="rolloff">The rolloff factor.</param>
    /// <returns>The model, or the fault with the number.</returns>
    let create reference rolloff =
        match System.Single.IsFinite(float32 reference), reference >= 0.0f<metre>, System.Single.IsFinite rolloff, rolloff >= 0.0f with
        | false, _, _, _
        | _, false, _, _ -> Error(ReferenceDistanceOutsideRange reference)
        | _, _, false, _
        | _, _, _, false -> Error(RolloffOutsideRange rolloff)
        | true, true, true, true ->
            Ok
                { InverseReference = float32 reference + 0.0f
                  InverseRolloff = rolloff }

module ExponentialAttenuation =

    /// <summary>
    /// Makes the exponential model.
    /// </summary>
    /// <param name="reference">The reference distance.</param>
    /// <param name="rolloff">The rolloff factor.</param>
    /// <returns>The model, or the fault with the number.</returns>
    let create reference rolloff =
        match System.Single.IsFinite(float32 reference), reference >= 0.0f<metre>, System.Single.IsFinite rolloff, rolloff >= 0.0f with
        | false, _, _, _
        | _, false, _, _ -> Error(ReferenceDistanceOutsideRange reference)
        | _, _, false, _
        | _, _, _, false -> Error(RolloffOutsideRange rolloff)
        | true, true, true, true ->
            Ok
                { ExponentialReference = float32 reference + 0.0f
                  ExponentialRolloff = rolloff }

module DistanceLowPass =

    /// <summary>
    /// Makes the law of the low-pass tied to distance.
    /// </summary>
    /// <param name="openCutOff">The cut-off of a near source.</param>
    /// <param name="floorCutOff">The lowest cut-off.</param>
    /// <param name="reach">The distance up to which the cut-off stays open.</param>
    /// <param name="falloff">The fall of the cut-off beyond the reach, per metre.</param>
    /// <returns>The law, or the fault with the number.</returns>
    let create openCutOff floorCutOff reach falloff =
        let openValue = openCutOff / 1.0<hertz>
        let floorValue = floorCutOff / 1.0<hertz>
        let reachValue = reach / 1.0<metre>
        let falloffValue = falloff / 1.0<1/metre>

        match
            System.Double.IsFinite openValue,
            openValue > 0.0,
            System.Double.IsFinite floorValue,
            floorValue > 0.0,
            floorValue <= openValue,
            System.Double.IsFinite reachValue,
            reachValue >= 0.0,
            System.Double.IsFinite falloffValue,
            falloffValue >= 0.0
        with
        | false, _, _, _, _, _, _, _, _
        | _, false, _, _, _, _, _, _, _ -> Error(OpenCutOffOutsideRange openCutOff)
        | _, _, false, _, _, _, _, _, _
        | _, _, _, false, _, _, _, _, _
        | _, _, _, _, false, _, _, _, _ -> Error(FloorCutOffOutsideRange floorCutOff)
        | _, _, _, _, _, false, _, _, _
        | _, _, _, _, _, _, false, _, _ -> Error(ReachOutsideRange reach)
        | _, _, _, _, _, _, _, false, _
        | _, _, _, _, _, _, _, _, false -> Error(FalloffOutsideRange falloff)
        | true, true, true, true, true, true, true, true, true ->
            Ok
                { OpenCutOff = openValue
                  FloorCutOff = floorValue
                  Reach = reachValue
                  Falloff = falloffValue }

module Distance =

    /// <summary>
    /// The gain of a distance model at a distance.
    /// </summary>
    /// <param name="model">The model.</param>
    /// <param name="separation">The distance.</param>
    /// <returns>The gain, from zero to one.</returns>
    /// <remarks>
    /// The Web Audio specification, section 6.4 (https://webaudio.github.io/web-audio-api/). A linear model whose
    /// reference distance equals its greatest gives one minus the rolloff at every distance, and its bounds swap when
    /// the reference is above the greatest. An inverse or exponential model whose reference distance is zero gives
    /// zero at every distance. A rolloff of zero gives one at every distance. The exponential model evaluates x^-f as
    /// 2^(-f log2 x); a quotient above the largest float32 is an infinity, whose logarithm is an infinity and the gain zero (a distance of more than 3.4e38 times the reference distance, beyond any scene: stated as the limit of the float32 quotient).
    /// </remarks>
    let gain model separation =
        let (Separation.Metres d) = separation

        match model with
        | LinearModel linear ->
            let lo = min linear.LinearReference linear.LinearGreatest
            let hi = max linear.LinearReference linear.LinearGreatest

            if lo = hi then
                1.0f - linear.LinearRolloff
            else
                let clamped = max (min d hi) lo
                1.0f - (linear.LinearRolloff * (clamped - lo)) / (hi - lo)
        | InverseModel inverse ->
            if inverse.InverseReference = 0.0f then
                0.0f
            else
                inverse.InverseReference
                / (inverse.InverseReference + inverse.InverseRolloff * (max d inverse.InverseReference - inverse.InverseReference))
        | ExponentialModel exponential ->
            match exponential.ExponentialReference = 0.0f, exponential.ExponentialRolloff = 0.0f with
            | true, false -> 0.0f
            | false, true -> 1.0f
            | true, true -> 0.0f
            | false, false ->
                PowerOfTwo.number (
                    -exponential.ExponentialRolloff
                    * BinaryLogarithm.number (max d exponential.ExponentialReference / exponential.ExponentialReference))

    /// <summary>
    /// The cut-off of the low-pass at a distance.
    /// </summary>
    /// <param name="law">The law.</param>
    /// <param name="separation">The distance.</param>
    /// <returns>The cut-off in hertz.</returns>
    /// <remarks>
    /// This law is Fonia's own and follows no named engine; research note A.6 sketches fc(d) = fc0 / (1 + k d). It is
    /// a proposal.
    /// </remarks>
    let cutOff law separation =
        let (Separation.Metres d) = separation
        let beyond = max (float d) law.Reach - law.Reach
        max law.FloorCutOff (law.OpenCutOff / (1.0 + law.Falloff * beyond)) * 1.0<hertz>

module DistanceBlock =

    /// <summary>
    /// The gain of the linear model as a body over a block, with its bounds chosen once.
    /// </summary>
    [<Struct>]
    type private LinearGainBody =
        | EqualBounds of gain: float32
        | ChangingBounds of low: float32 * high: float32 * rolloff: float32

        interface IMapBody with
            /// <summary>The gain of the linear model at one distance.</summary>
            /// <param name="value">The distance.</param>
            /// <returns>The gain.</returns>
            member body.Number value =
                match body with
                | EqualBounds gain -> gain
                | ChangingBounds(low, high, rolloff) ->
                    let d = value + 0.0f
                    let clamped = max (min d high) low
                    1.0f - (rolloff * (clamped - low)) / (high - low)
            /// <summary>The gain of the linear model at four distances.</summary>
            /// <param name="values">The distances.</param>
            /// <returns>The gains.</returns>
            member body.Lanes values =
                match body with
                | EqualBounds gain -> Vector128.Create gain
                | ChangingBounds(low, high, rolloff) ->
                    let d = values + Vector128<float32>.Zero
                    let clamped = Vector128.Max(Vector128.Min(d, Vector128.Create high), Vector128.Create low)
                    Vector128.Create 1.0f - (Vector128.Create rolloff * (clamped - Vector128.Create low)) / Vector128.Create(high - low)

    /// <summary>
    /// The gain of the inverse model as a body over a block, with its degenerate cases chosen once.
    /// </summary>
    [<Struct>]
    type private InverseGainBody =
        | ZeroReference
        | InverseBounds of reference: float32 * rolloff: float32

        interface IMapBody with
            /// <summary>The gain of the inverse model at one distance.</summary>
            /// <param name="value">The distance.</param>
            /// <returns>The gain.</returns>
            member body.Number value =
                match body with
                | ZeroReference -> 0.0f
                | InverseBounds(reference, rolloff) ->
                    let d = value + 0.0f
                    reference / (reference + rolloff * (max d reference - reference))
            /// <summary>The gain of the inverse model at four distances.</summary>
            /// <param name="values">The distances.</param>
            /// <returns>The gains.</returns>
            member body.Lanes values =
                match body with
                | ZeroReference -> Vector128<float32>.Zero
                | InverseBounds(reference, rolloff) ->
                    let d = values + Vector128<float32>.Zero
                    let lifted = Vector128.Max(d, Vector128.Create reference)
                    Vector128.Create reference / (Vector128.Create reference + Vector128.Create rolloff * (lifted - Vector128.Create reference))

    /// <summary>
    /// The gain of the exponential model as a body over a block, with its degenerate cases chosen once.
    /// </summary>
    [<Struct>]
    type private ExponentialGainBody =
        | ZeroExponential
        | UnitExponential
        | PowerExponential of reference: float32 * rolloff: float32

        interface IMapBody with
            /// <summary>The gain of the exponential model at one distance.</summary>
            /// <param name="value">The distance.</param>
            /// <returns>The gain.</returns>
            member body.Number value =
                match body with
                | ZeroExponential -> 0.0f
                | UnitExponential -> 1.0f
                | PowerExponential(reference, rolloff) ->
                    let d = value + 0.0f
                    PowerOfTwo.number (-rolloff * BinaryLogarithm.number (max d reference / reference))
            /// <summary>The gain of the exponential model at four distances.</summary>
            /// <param name="values">The distances.</param>
            /// <returns>The gains.</returns>
            member body.Lanes values =
                match body with
                | ZeroExponential -> Vector128<float32>.Zero
                | UnitExponential -> Vector128.Create 1.0f
                | PowerExponential(reference, rolloff) ->
                    let d = values + Vector128<float32>.Zero
                    let ratio = Vector128.Max(d, Vector128.Create reference) / Vector128.Create reference
                    PowerOfTwo.lanes (Vector128.Create(-rolloff) * BinaryLogarithm.lanes ratio)

    /// <summary>
    /// The body of a linear model, with equal bounds chosen from the constants.
    /// </summary>
    /// <param name="linear">The linear model.</param>
    /// <returns>The body.</returns>
    let private linearBody linear =
        let low = min linear.LinearReference linear.LinearGreatest
        let high = max linear.LinearReference linear.LinearGreatest

        match low = high with
        | true -> EqualBounds(1.0f - linear.LinearRolloff)
        | false -> ChangingBounds(low, high, linear.LinearRolloff)

    /// <summary>
    /// The body of an inverse model, with a zero reference chosen from the constants.
    /// </summary>
    /// <param name="inverse">The inverse model.</param>
    /// <returns>The body.</returns>
    let private inverseBody inverse =
        match inverse.InverseReference = 0.0f with
        | true -> ZeroReference
        | false -> InverseBounds(inverse.InverseReference, inverse.InverseRolloff)

    /// <summary>
    /// The body of an exponential model, with a zero reference and a zero rolloff chosen from the constants.
    /// </summary>
    /// <param name="exponential">The exponential model.</param>
    /// <returns>The body.</returns>
    let private exponentialBody exponential =
        match exponential.ExponentialReference = 0.0f, exponential.ExponentialRolloff = 0.0f with
        | true, false -> ZeroExponential
        | false, true -> UnitExponential
        | true, true -> ZeroExponential
        | false, false -> PowerExponential(exponential.ExponentialReference, exponential.ExponentialRolloff)

    /// <summary>
    /// The gains of a distance model at each distance of a block, four distances at a time.
    /// </summary>
    /// <param name="model">The model.</param>
    /// <param name="distances">The distances read.</param>
    /// <param name="target">The block written; it may be the distances themselves.</param>
    /// <remarks>
    /// Each distance must be finite and at least zero, as Separation.create demands; the engine refuses a distance
    /// outside that range before it gets here. A negative zero is held at positive zero as Separation.create holds it,
    /// and each result is bit for bit Distance.gain at the distance. The degenerate cases of the model are chosen from
    /// its constants once, before the block is written.
    /// </remarks>
    let gainLanes model distances target =
        match model with
        | LinearModel linear -> BlockApplication.mapLanes (linearBody linear) distances target
        | InverseModel inverse -> BlockApplication.mapLanes (inverseBody inverse) distances target
        | ExponentialModel exponential -> BlockApplication.mapLanes (exponentialBody exponential) distances target

    /// <summary>
    /// The gains of a distance model at each distance of a block, one distance at a time.
    /// </summary>
    /// <param name="model">The model.</param>
    /// <param name="distances">The distances read.</param>
    /// <param name="target">The block written; it may be the distances themselves.</param>
    /// <remarks>
    /// Each distance must be finite and at least zero, as Separation.create demands; the engine refuses a distance
    /// outside that range before it gets here. A negative zero is held at positive zero as Separation.create holds it,
    /// and each result is bit for bit Distance.gain at the distance. The degenerate cases of the model are chosen from
    /// its constants once, before the block is written.
    /// </remarks>
    let gainNumbers model distances target =
        match model with
        | LinearModel linear -> BlockApplication.mapNumbers (linearBody linear) distances target
        | InverseModel inverse -> BlockApplication.mapNumbers (inverseBody inverse) distances target
        | ExponentialModel exponential -> BlockApplication.mapNumbers (exponentialBody exponential) distances target
