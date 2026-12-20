namespace Fonia.Engine

open System
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Render

/// <summary>
/// What fills the block of one parameter port: a value that holds, a line from the clock, a flow, or a base with named modulations added to it.
/// </summary>
/// <remarks>
/// A closed union, so that a signal can be added later as one more case with no change to a compiled patch (ADR-0015 rule 1). The clock a source is evaluated at is the clock the caller gives: an instance's own, which runs from its start. A layered source is a foundation, its additive modulations, each a flow, summed in the order of their names (ADR-0018 rule 6), and its ratio modulations, each a flow, multiplied in the order of their names after the sums (S67). Its layers have a private representation and one validating maker (`ParameterSource.layeredWithRatios`): the foundation is never itself layered (its type has no such case), there is at least one modulation of either kind, each list is in the order of the names, and no name is twice in a list or in both lists (a name is one layer, S68). A source is data and compares by content; the storage a flow is evaluated in is lent by the caller (`FlowStore`) and is not part of it.
/// </remarks>
[<RequireQualifiedAccess>]
type ParameterSource =
    | Constant of value: float32
    | Line of ramp: Ramp
    | Flow of flow: FlowSource
    | Layered of layers: Layers

/// <summary>
/// What a layered source is built on: the sources that are not themselves layered.
/// </summary>
and Foundation =
    | Steady of value: float32
    | Sloped of ramp: Ramp
    | Streamed of flow: FlowSource

/// <summary>
/// A foundation, additive modulations and ratio modulations, at least one modulation of either kind, each list in the order of the names, with no name twice and none in both lists.
/// </summary>
/// <remarks>The representation is private to this file: the one maker is `ParameterSource.layeredWithRatios` (`layered` is it with no ratio), and the functions that keep the order and the names distinct build it from a value that already holds them.</remarks>
and Layers =
    private
        {
            /// The foundation, which has no layers of its own.
            LayersUnder: Foundation
            /// The additive modulations by name, in the order of the names, no name twice.
            LayersOver: (LayerName * FlowSource) list
            /// The ratio modulations by name, in the order of the names, no name twice and none of the additive names; with the additive ones, never both empty.
            LayersScaling: (LayerName * FlowSource) list
        }

/// <summary>
/// A flow made ready to be a parameter's source: its plan and the clock of the instance at which the flow started.
/// </summary>
and FlowSource =
    {
        /// The plan, made at the engine's rate from an expression with no FromNow.
        FlowPlan: Fonia.Flow.Plan
        /// The clock of the instance at the event that sent the flow; before it the flow's first value holds.
        FlowStart: int64<sample>
    }

/// <summary>
/// The working storage the evaluation of flows is lent: the slots of one pool and the chunk a modulation is evaluated into.
/// </summary>
/// <remarks>
/// Made once by the caller, with the buffers of a call (`Lent.make`), and never part of a source, of a sounding part or of an engine: nothing that an advance returns can reach it. Each evaluation writes every slot it reads before it reads it and leaves nothing for the next, so one store serves every flow of an engine, one at a time, on the thread that advances it; two threads advance with a store each. The pool has as many slots as the largest plan that `Plan.compile` accepts (`Plan.nodeLimit`).
/// </remarks>
[<NoEquality; NoComparison>]
type FlowStore =
    {
        /// The slots of the evaluation, as many as a plan of the greatest size has nodes.
        StoreScratch: Fonia.Flow.Scratch
        /// The values of one stretch of a modulation, added into the block it modulates.
        StoreChunk: float32[]
    }

/// <summary>
/// Why a flow cannot replace the layer it is sent to.
/// </summary>
type LayerKindFault = KindDiffers of name: LayerName

/// <summary>
/// Why a base and modulations are not a layered source.
/// </summary>
type LayeringFault =
    | BaseAlreadyLayered
    | LayerNameRepeated of name: LayerName

module ParameterSource =

    let private stretchLength = 256

    /// <summary>
    /// The sum of a clock and a duration, clamped above so that it cannot wrap.
    /// </summary>
    /// <param name="sample">The clock.</param>
    /// <param name="duration">The clocks added.</param>
    /// <returns>The sum, or the largest clock when the sum lies beyond it.</returns>
    /// <remarks>
    /// Only the upper bound is clamped: a clock before zero, the one way to fall below the range, is refused by the ramp maker whatever this returns.
    /// </remarks>
    let clampedFinish sample duration =
        let finish = Int128.op_Implicit (sample / 1L<sample>) + Int128.op_Implicit (duration / 1L<sample>)

        match finish > Int128.op_Implicit Int64.MaxValue with
        | true -> Int64.MaxValue
        | false -> int64 finish

    /// <summary>
    /// The value of a flow at a clock of the instance.
    /// </summary>
    /// <param name="flow">The flow.</param>
    /// <param name="clock">The clock.</param>
    /// <returns>The value, by the scalar evaluation, in buffers made for this one value: for an event, never for a block.</returns>
    let private flowValueAt flow clock =
        let held = Array.zeroCreate 1

        Fonia.Flow.Evaluation.fillScalar
            flow.FlowPlan
            (Fonia.Flow.Evaluation.scratch flow.FlowPlan 1)
            (flow.FlowStart / 1L<sample>)
            (clock / 1L<sample>)
            0
            1
            held

        Array.item 0 held

    /// <summary>
    /// The value of a foundation at a clock.
    /// </summary>
    /// <param name="foundation">The foundation.</param>
    /// <param name="clock">The clock the caller gives.</param>
    /// <returns>The value, closed form from the clock: a steady value's own, a slope's rounded once to single precision, a flow's.</returns>
    let private foundationValueAt foundation clock =
        match foundation with
        | Steady value -> value
        | Sloped ramp -> float32 (Ramp.valueAt ramp clock)
        | Streamed flow -> flowValueAt flow clock

    /// <summary>
    /// The value of a source at a clock.
    /// </summary>
    /// <param name="source">The source.</param>
    /// <param name="clock">The clock the caller gives.</param>
    /// <returns>The value, closed form from the clock and never integrated: a constant's own, a line's value rounded once to single precision, a flow's, a base plus its additive modulations in the order of their names, each added once in single precision, times its ratio modulations in the order of their names, each multiplied once (S67).</returns>
    let valueAt source clock =
        match source with
        | ParameterSource.Constant value -> value
        | ParameterSource.Line ramp -> float32 (Ramp.valueAt ramp clock)
        | ParameterSource.Flow flow -> flowValueAt flow clock
        | ParameterSource.Layered { LayersUnder = under; LayersOver = over; LayersScaling = scaling } ->
            let added =
                over |> List.fold (fun total (_, modulation) -> total + flowValueAt modulation clock) (foundationValueAt under clock)

            scaling |> List.fold (fun total (_, ratio) -> total * flowValueAt ratio clock) added

    /// <summary>
    /// The storage flows are evaluated in, made once.
    /// </summary>
    /// <returns>A store with a pool of the slots of the largest plan and a chunk of one stretch.</returns>
    let flowStore () =
        { StoreScratch = Fonia.Flow.Evaluation.pool Fonia.Flow.Plan.nodeLimit stretchLength
          StoreChunk = Array.zeroCreate stretchLength }

    /// <summary>
    /// Adds the values of one modulation into a window of an array, one stretch at a time.
    /// </summary>
    /// <param name="flow">The modulation.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the window's first sample.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    /// <param name="written">The elements already added.</param>
    [<TailCall>]
    let rec private addFlow flow store clock values offset length written =
        match written < length with
        | false -> ()
        | true ->
            let count = min stretchLength (length - written)

            Fonia.Flow.Evaluation.fill
                flow.FlowPlan
                store.StoreScratch
                (flow.FlowStart / 1L<sample>)
                ((clock + int64 written * 1L<sample>) / 1L<sample>)
                0
                count
                store.StoreChunk

            Sum.addLanes
                (ReadOnlySpan<float32>(values, offset + written, count))
                (ReadOnlySpan<float32>(store.StoreChunk, 0, count))
                (Span<float32>(values, offset + written, count))

            addFlow flow store clock values offset length (written + count)

    /// <summary>
    /// Multiplies the values of one ratio modulation into a window of an array, one stretch at a time.
    /// </summary>
    /// <param name="flow">The ratio modulation.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the window's first sample.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    /// <param name="written">The elements already multiplied.</param>
    [<TailCall>]
    let rec private multiplyFlow flow store clock values offset length written =
        match written < length with
        | false -> ()
        | true ->
            let count = min stretchLength (length - written)

            Fonia.Flow.Evaluation.fill
                flow.FlowPlan
                store.StoreScratch
                (flow.FlowStart / 1L<sample>)
                ((clock + int64 written * 1L<sample>) / 1L<sample>)
                0
                count
                store.StoreChunk

            BlockApplication.zipLanes
                Multiply
                (ReadOnlySpan<float32>(values, offset + written, count))
                (ReadOnlySpan<float32>(store.StoreChunk, 0, count))
                (Span<float32>(values, offset + written, count))

            multiplyFlow flow store clock values offset length (written + count)

    /// <summary>
    /// Multiplies each ratio modulation, in the order given, into a window that holds the base and the additions.
    /// </summary>
    /// <param name="ratios">The ratio modulations not yet multiplied, by name, in order.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the window's first sample.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    [<TailCall>]
    let rec private multiplyRatios ratios store clock values offset length =
        match ratios with
        | [] -> ()
        | (_, ratio) :: rest ->
            multiplyFlow ratio store clock values offset length 0
            multiplyRatios rest store clock values offset length

    /// <summary>
    /// Adds each modulation, in the order given, into a window that holds the base.
    /// </summary>
    /// <param name="modulations">The modulations not yet added, by name, in order.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the window's first sample.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    [<TailCall>]
    let rec private addModulations modulations store clock values offset length =
        match modulations with
        | [] -> ()
        | (_, modulation) :: rest ->
            addFlow modulation store clock values offset length 0
            addModulations rest store clock values offset length

    /// <summary>
    /// Fills a window of an array with one value.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    let private fillSteady value values offset length =
        BlockApplication.fillLanes { ConstantFill.Value = value } (Span<float32>(values, offset, length))

    /// <summary>
    /// Fills a window of an array with the values of a line at consecutive clocks.
    /// </summary>
    /// <param name="ramp">The line.</param>
    /// <param name="clock">The clock of the first sample of the window.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    let private fillSloped ramp clock values offset length =
        Ramp.fillLanes ramp clock (Span<float32>(values, offset, length))

    /// <summary>
    /// Fills a window of an array with the values of a flow at consecutive clocks.
    /// </summary>
    /// <param name="flow">The flow.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the first sample of the window.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    let private fillStreamed flow store clock values offset length =
        Fonia.Flow.Evaluation.fill
            flow.FlowPlan
            store.StoreScratch
            (flow.FlowStart / 1L<sample>)
            (clock / 1L<sample>)
            offset
            length
            values

    /// <summary>
    /// Fills a window of an array with the values of a source at consecutive clocks, allocating nothing.
    /// </summary>
    /// <param name="source">The source.</param>
    /// <param name="store">The storage lent.</param>
    /// <param name="clock">The clock of the first sample of the window.</param>
    /// <param name="values">The array.</param>
    /// <param name="offset">The index of the window's first element.</param>
    /// <param name="length">The elements of the window.</param>
    /// <remarks>
    /// The bits are those of `fill` and of `valueAt` sample by sample. A flow is evaluated by its vector kernel straight into the window; a layered source is its foundation filled, then each additive modulation evaluated into its own chunk and added, in the order of the names, then each ratio evaluated into its chunk and multiplied in, in the order of the names. With a store, nothing is allocated.
    /// </remarks>
    let fillBlock source store clock values offset length =
        match source with
        | ParameterSource.Constant value -> fillSteady value values offset length
        | ParameterSource.Line ramp -> fillSloped ramp clock values offset length
        | ParameterSource.Flow flow -> fillStreamed flow store clock values offset length
        | ParameterSource.Layered { LayersUnder = under; LayersOver = over; LayersScaling = scaling } ->
            match under with
            | Steady value -> fillSteady value values offset length
            | Sloped ramp -> fillSloped ramp clock values offset length
            | Streamed flow -> fillStreamed flow store clock values offset length

            addModulations over store clock values offset length
            multiplyRatios scaling store clock values offset length

    /// <summary>
    /// A source from the old source's value at a sample to a target after a duration (ADR-0001 rule 14a).
    /// </summary>
    /// <param name="source">The source in force when the change arrives.</param>
    /// <param name="sample">The clock of the change; it must not be before the clock of the instance's start.</param>
    /// <param name="target">The finite value the new line ends at and holds after.</param>
    /// <param name="duration">The samples the line lasts; zero is a jump at the sample exactly.</param>
    /// <returns>The new source, a line, or the ramp maker's refusal.</returns>
    let retarget source sample (target: float32) duration =
        let finish = clampedFinish sample duration * 1L<sample>

        match source with
        | ParameterSource.Constant value -> Ramp.create sample (float value) finish (float target) |> Result.map ParameterSource.Line
        | ParameterSource.Line running -> Ramp.retarget running sample finish (float target) |> Result.map ParameterSource.Line
        | ParameterSource.Flow flow ->
            Ramp.create sample (float (flowValueAt flow sample)) finish (float target) |> Result.map ParameterSource.Line
        | ParameterSource.Layered layers ->
            let under = layers.LayersUnder

            let moved =
                match under with
                | Steady value -> Ramp.create sample (float value) finish (float target)
                | Sloped running -> Ramp.retarget running sample finish (float target)
                | Streamed flow -> Ramp.create sample (float (flowValueAt flow sample)) finish (float target)

            moved |> Result.map (fun line -> ParameterSource.Layered { layers with LayersUnder = Sloped line })

    /// <summary>
    /// The foundation of a source.
    /// </summary>
    /// <param name="source">The source.</param>
    /// <returns>The foundation: the source itself, as a foundation, when it has no modulation.</returns>
    let private underOf source =
        match source with
        | ParameterSource.Constant value -> Steady value
        | ParameterSource.Line ramp -> Sloped ramp
        | ParameterSource.Flow flow -> Streamed flow
        | ParameterSource.Layered { LayersUnder = under } -> under

    /// <summary>
    /// A foundation with modulations of both kinds already in the order of their names, with no name twice, as one source.
    /// </summary>
    /// <param name="under">The foundation.</param>
    /// <param name="over">The additive modulations.</param>
    /// <param name="scaling">The ratio modulations.</param>
    /// <returns>The foundation as a source when there is no modulation, otherwise the layered source.</returns>
    let private built under over scaling =
        match over, scaling with
        | [], [] ->
            match under with
            | Steady value -> ParameterSource.Constant value
            | Sloped ramp -> ParameterSource.Line ramp
            | Streamed flow -> ParameterSource.Flow flow
        | _ -> ParameterSource.Layered { LayersUnder = under; LayersOver = over; LayersScaling = scaling }

    /// <summary>
    /// A base with named additive and ratio modulations as one source: the base alone when there is no modulation.
    /// </summary>
    /// <param name="baseLayer">The base, which must not itself be layered.</param>
    /// <param name="modulations">The additive modulations by name, in any order.</param>
    /// <param name="ratios">The ratio modulations by name, in any order.</param>
    /// <returns>The source with each kind in the order of its names, or the reason there is none: the base is layered, or a name is there twice, in one kind or in both (the first such name in order).</returns>
    let layeredWithRatios baseLayer modulations ratios =
        let byName list = list |> List.sortBy (fun (LayerName text, _) -> text)
        let ordered = byName modulations
        let scaled = byName ratios

        let repeated =
            byName (ordered @ scaled) |> List.pairwise |> List.tryFind (fun ((first, _), (second, _)) -> first = second)

        match baseLayer, repeated with
        | ParameterSource.Layered _, _ -> Error BaseAlreadyLayered
        | _, Some((name, _), _) -> Error(LayerNameRepeated name)
        | (ParameterSource.Constant _ | ParameterSource.Line _ | ParameterSource.Flow _), None -> Ok(built (underOf baseLayer) ordered scaled)

    /// <summary>
    /// A base with named additive modulations as one source: the base alone when there is no modulation.
    /// </summary>
    /// <param name="baseLayer">The base, which must not itself be layered.</param>
    /// <param name="modulations">The modulations by name, in any order.</param>
    /// <returns>The source with the modulations in the order of their names, or the reason there is none: the base is layered, or a name is there twice (the first such name in order).</returns>
    let layered baseLayer modulations = layeredWithRatios baseLayer modulations []

    /// <summary>
    /// Reads the foundation and the modulations of layers.
    /// </summary>
    /// <param name="layers">The layers.</param>
    /// <returns>The foundation, the additive modulations and the ratio modulations, each by name in the order of their names; never both lists empty.</returns>
    let (|Layering|) { LayersUnder = under; LayersOver = over; LayersScaling = scaling } = struct (under, over, scaling)

    /// <summary>
    /// The additive modulations of a source.
    /// </summary>
    /// <param name="source">The source.</param>
    /// <returns>The modulations by name, in the order of the names; none when the source has none.</returns>
    let modulationsOf source =
        match source with
        | ParameterSource.Layered { LayersOver = over } -> over
        | ParameterSource.Constant _
        | ParameterSource.Line _
        | ParameterSource.Flow _ -> []

    /// <summary>
    /// The ratio modulations of a source.
    /// </summary>
    /// <param name="source">The source.</param>
    /// <returns>The ratio modulations by name, in the order of the names; none when the source has none.</returns>
    let ratiosOf source =
        match source with
        | ParameterSource.Layered { LayersScaling = scaling } -> scaling
        | ParameterSource.Constant _
        | ParameterSource.Line _
        | ParameterSource.Flow _ -> []

    /// <summary>
    /// A list of modulations with one set, in the order of the names.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="flow">The modulation, which takes the place of the one of that name or is added at its place in the order.</param>
    /// <param name="modulations">The modulations, in the order of their names.</param>
    /// <returns>The modulations, in the order of their names, with one of each name.</returns>
    let rec private withModulation name flow modulations =
        match modulations with
        | [] -> [ name, flow ]
        | (held, other) :: rest ->
            let (LayerName ours) = name
            let (LayerName theirs) = held

            match String.CompareOrdinal(ours, theirs) with
            | 0 -> (name, flow) :: rest
            | order when order < 0 -> (name, flow) :: modulations
            | _ -> (held, other) :: withModulation name flow rest

    /// <summary>
    /// Whether a list of modulations holds a name.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="modulations">The modulations.</param>
    /// <returns>True when one has the name.</returns>
    let private holds name modulations =
        modulations |> List.exists (fun (held, _) -> held = name)

    /// <summary>
    /// The value, at a clock, of the layer an event replaces: the base's, one additive modulation's (nought when it is not there yet), one ratio's (one when it is not there yet), or the whole parameter's.
    /// </summary>
    /// <param name="layer">The layer.</param>
    /// <param name="source">The source in force.</param>
    /// <param name="clock">The clock of the event.</param>
    /// <returns>The value that a flow's FromNow is filled with.</returns>
    let layerValueAt layer source clock =
        match layer with
        | Base ->
            match source with
            | ParameterSource.Layered { LayersUnder = under } -> foundationValueAt under clock
            | ParameterSource.Constant _
            | ParameterSource.Line _
            | ParameterSource.Flow _ -> valueAt source clock
        | Modulation name ->
            match modulationsOf source |> List.tryFind (fun (held, _) -> held = name) with
            | Some(_, modulation) -> flowValueAt modulation clock
            | None -> 0.0f
        | Ratio name ->
            match ratiosOf source |> List.tryFind (fun (held, _) -> held = name) with
            | Some(_, ratio) -> flowValueAt ratio clock
            | None -> 1.0f
        | AllLayers -> valueAt source clock

    /// <summary>
    /// The name a flow sent to a layer would use for the other kind of modulation than the one that holds it.
    /// </summary>
    /// <param name="layer">The layer a flow is sent to.</param>
    /// <param name="source">The source in force.</param>
    /// <returns>The name when the layer is an additive modulation whose name is a ratio's, or a ratio whose name is an additive one's (S68); nothing otherwise.</returns>
    let clashingName layer source =
        match layer with
        | Modulation name when holds name (ratiosOf source) -> Some name
        | Ratio name when holds name (modulationsOf source) -> Some name
        | Modulation _
        | Ratio _
        | Base
        | AllLayers -> None

    /// <summary>
    /// The source after a layer is replaced by a flow.
    /// </summary>
    /// <param name="layer">The layer replaced whole.</param>
    /// <param name="flow">The flow that takes its place.</param>
    /// <param name="source">The source in force.</param>
    /// <returns>The source: the base replaced, one modulation replaced or added, or everything, both kinds, replaced by the flow alone; or the refusal when the name is the other kind's.</returns>
    let replaced layer flow source =
        let over = modulationsOf source
        let scaling = ratiosOf source

        match clashingName layer source, layer with
        | Some name, _ -> Error(KindDiffers name)
        | None, Base -> Ok(built (Streamed flow) over scaling)
        | None, Modulation name -> Ok(built (underOf source) (withModulation name flow over) scaling)
        | None, Ratio name -> Ok(built (underOf source) over (withModulation name flow scaling))
        | None, AllLayers -> Ok(ParameterSource.Flow flow)

    /// <summary>
    /// The source with one named modulation, additive or ratio, taken away.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="source">The source.</param>
    /// <returns>The source without it: the remaining layers, the base alone when none remains; or nothing when the source has no such modulation.</returns>
    let withoutModulation name source =
        let over = modulationsOf source
        let scaling = ratiosOf source
        let without modulations = modulations |> List.filter (fun (held, _) -> held <> name)

        match holds name over, holds name scaling with
        | false, false -> None
        | true, _
        | _, true -> Some(built (underOf source) (without over) (without scaling))
