namespace Fonia.Render

open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Why the workspace of a plan cannot be made.
/// </summary>
type WorkspaceFault = EnvelopeRefused of envelope: int * faults: SegmentFault list

/// <summary>
/// What an evaluation of a flow into the workspace did.
/// </summary>
[<Struct>]
type FlowOutcome =
    | FlowWritten
    | NoStorageForFlows

/// <summary>
/// The memory a step is lent: the slots that hold the signals between the steps of one inner block, the envelopes the plan's steps read, and the working storage the plan's flows are evaluated in.
/// </summary>
[<NoEquality; NoComparison>]
type Workspace =
    private
        {
            /// The number of slots.
            SlotCount: int
            /// The samples in a slot.
            SlotLength: int
            /// Every slot, one after the other.
            Slots: float32[]
            /// The envelope of each envelope step, in the order of the steps.
            Envelopes: Envelope list
            /// The working storage the evaluation of the plan's flows is lent; nothing when the plan has no flow step.
            FlowScratch: Fonia.Flow.Scratch voption
        }

module Workspace =

    /// <summary>
    /// The specification of a segment of the plan, as the envelope maker takes it.
    /// </summary>
    /// <param name="segment">The segment of the plan.</param>
    /// <returns>The specification, with its own start value.</returns>
    let private specificationOf segment =
        match segment with
        | { EnvelopeSegment.Movement = Movement.Straight(Real64.Real64 startValue, Real64.Real64 endValue) } ->
            StraightSegment(segment.StartSample, startValue, segment.EndSample, endValue)
        | { EnvelopeSegment.Movement = Movement.Exponential(Real64.Real64 startValue, Real64.Real64 octaves) } ->
            ExponentialSegment(segment.StartSample, startValue, segment.EndSample, octaves)

    /// <summary>
    /// The envelope of each envelope step of a plan, made once.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The envelopes in the order of the steps, or the faults of the first segments the maker refuses.</returns>
    /// <remarks>
    /// `compile` has checked the segments, so a refusal here is unreachable for a plan; it stays a value so that no exception is
    /// needed. The envelopes are made here and not in the step so that a step allocates none: they are read only.
    /// </remarks>
    let private envelopesOf plan =
        Plan.envelopeSegments plan
        |> List.indexed
        |> List.fold
            (fun made (index, segments) ->
                made
                |> Result.bind (fun envelopes ->
                    segments
                    |> List.map specificationOf
                    |> Envelope.ofSegments
                    |> Result.map (fun envelope -> envelope :: envelopes)
                    |> Result.mapError (fun faults -> EnvelopeRefused(index, faults))))
            (Ok [])
        |> Result.map List.rev

    /// <summary>
    /// A workspace for a plan whose every sample is a stated value.
    /// </summary>
    /// <param name="value">The value of every sample.</param>
    /// <param name="plan">The plan.</param>
    /// <returns>The workspace, or the faults of the first envelope that cannot be made.</returns>
    let filledWith value plan =
        envelopesOf plan
        |> Result.map (fun envelopes ->
            { SlotCount = Plan.slotCount plan
              SlotLength = Plan.slotLength plan
              Slots = Array.create (Plan.slotCount plan * Plan.slotLength plan) value
              Envelopes = envelopes
              FlowScratch =
                match Plan.flowNodes plan with
                | 0 -> ValueNone
                | nodes -> ValueSome(Fonia.Flow.Evaluation.pool nodes (Plan.slotLength plan)) })

    /// <summary>
    /// A workspace for a plan, its samples zero.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The workspace, or the faults of the first envelope that cannot be made.</returns>
    /// <remarks>
    /// What a workspace holds before a step means nothing: a step writes every slot whole before it reads it (ADR-0013 rule 1).
    /// </remarks>
    let make plan = filledWith 0.0f plan

    /// <summary>
    /// The number of slots.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The slot count.</returns>
    let slotCount workspace = workspace.SlotCount

    /// <summary>
    /// The number of samples in a slot.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The slot length.</returns>
    let slotLength workspace = workspace.SlotLength

    /// <summary>
    /// A copy of one slot.
    /// </summary>
    /// <param name="index">The slot.</param>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The samples of the slot.</returns>
    let slotContents index workspace =
        Array.sub workspace.Slots (index * workspace.SlotLength) workspace.SlotLength

    /// <summary>
    /// The number of envelopes the workspace holds.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The count.</returns>
    let envelopeCount workspace = List.length workspace.Envelopes

    /// <summary>
    /// The envelopes of the plan's envelope steps, in the order of the steps.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The envelopes.</returns>
    let internal envelopes workspace = workspace.Envelopes

    /// <summary>
    /// A slot of the workspace as a block to be written.
    /// </summary>
    /// <param name="index">The slot.</param>
    /// <param name="length">The samples of the inner block, at most the slot length.</param>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The first samples of the slot.</returns>
    let internal written index length workspace =
        System.Span(workspace.Slots, index * workspace.SlotLength, length)

    /// <summary>
    /// A slot of the workspace as a block to be read.
    /// </summary>
    /// <param name="index">The slot.</param>
    /// <param name="length">The samples of the inner block, at most the slot length.</param>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The first samples of the slot.</returns>
    let internal read index length workspace =
        System.ReadOnlySpan(workspace.Slots, index * workspace.SlotLength, length)

    /// <summary>
    /// A slot of the workspace as a block to be read from a struct body.
    /// </summary>
    /// <param name="index">The slot.</param>
    /// <param name="length">The samples of the inner block, at most the slot length.</param>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The first samples of the slot.</returns>
    let internal readMemory index length workspace =
        System.ReadOnlyMemory(workspace.Slots, index * workspace.SlotLength, length)

    /// <summary>
    /// The number of slots of working storage the workspace lends to the evaluation of flows.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <returns>The count of slots, as many as the flow of most nodes of the plan has; none for a plan with no flow.</returns>
    let flowSlotCount workspace =
        match workspace.FlowScratch with
        | ValueSome scratch -> Fonia.Flow.Evaluation.slots scratch
        | ValueNone -> 0

    /// <summary>
    /// Evaluates a flow into a slot of the workspace for the samples of one inner block.
    /// </summary>
    /// <param name="plan">The plan of the flow.</param>
    /// <param name="clock">The clock of the inner block's first sample; the flow starts at the clock zero, the sound's own.</param>
    /// <param name="index">The slot written.</param>
    /// <param name="length">The samples of the inner block, at most the slot length.</param>
    /// <param name="workspace">The workspace, whose working storage for flows is used and whose slot is written.</param>
    /// <returns>That the slot was written, or that the workspace holds no storage for flows and nothing was written.</returns>
    /// <remarks>
    /// The write is the flow evaluation's own (`Evaluation.fill`, which allocates nothing and writes only the lent slot and the lent working storage); this function only names them.
    /// </remarks>
    let internal evaluateFlow plan clock index length workspace =
        match workspace.FlowScratch with
        | ValueSome scratch ->
            Fonia.Flow.Evaluation.fill plan scratch 0L (clock / 1L<sample>) (index * workspace.SlotLength) length workspace.Slots
            FlowWritten
        | ValueNone -> NoStorageForFlows
