namespace Fonia.Engine

open System
open Fonia.Kernels
open Fonia.Patch
open Fonia.Place
open Fonia.Primitives
open Fonia.Render

/// <summary>
/// Why a call is refused or stops.
/// </summary>
type AdvanceFault =
    | SpanRefused of fault: SpanRefused
    | CallBeyondLent of count: int * capacity: int
    | BlocksBeyondLent of needed: int * held: int
    | StoreRefused of fault: StoreFault
    | OutputTooShort of needed: int * held: int
    | NothingLentFor of key: DefinitionKey
    | DefinitionMissing of key: DefinitionKey
    | StartFailed of instance: InstanceId * faults: SoundingRefusal list
    | ChangeFailed of instance: InstanceId * fault: SoundingRefusal
    | TableFailed of fault: Refusal
    | StretchFailed of instance: InstanceId * fault: StretchFault
    | BusesBeyondLent of needed: int * held: int
    | BusStartFailed of bus: BusName * faults: SoundingRefusal list
    | BusChangeFailed of bus: BusName * fault: SoundingRefusal
    | BusStretchFailed of bus: BusName * fault: StretchFault
    | BusMissing of bus: BusName

/// <summary>
/// Why the lent buffers are not made.
/// </summary>
type LentRefused =
    | CallLengthBelowOne of length: int
    | BlocksBelowOne of blocks: int
    | StoresRefused of fault: StoreFault
    | WorkspaceRefused of key: DefinitionKey * fault: WorkspaceFault

/// <summary>
/// The workspace and the port blocks of one definition, made apart from the buffers of a call.
/// </summary>
/// <remarks>Made by Lent.lane, on any thread, and put among the buffers by Lent.admit; until then nothing uses it.</remarks>
[<NoEquality; NoComparison>]
type Lane =
    {
        /// <summary>The definition the lane is for.</summary>
        LaneKey: DefinitionKey
        /// <summary>The workspace a plan of it is stepped in.</summary>
        LaneWorkspace: Workspace
        /// <summary>The blocks its parameter values are written to.</summary>
        LanePorts: PortBlocks
    }

/// <summary>
/// The buffers a caller lends to every call: laid out once from the engine's definitions and the longest call.
/// </summary>
/// <remarks>
/// Made by Lent.make from an engine and the most samples a call may have. It serves every engine moved from that one by Advance.advance; a definition added to the engine by Engine.admit needs its lane added here by Lent.admit, and an engine made from definitions that include a plan the buffers were not made for needs buffers made again.
/// </remarks>
[<NoEquality; NoComparison>]
type Lent =
    private
        {
            /// <summary>The most samples a call may have.</summary>
            CallCapacity: int
            /// <summary>The main destination.</summary>
            Destination: float32[]
            /// <summary>The first output of the instance being rendered.</summary>
            FirstScratch: float32[]
            /// <summary>The second output of the instance being rendered.</summary>
            SecondScratch: float32[]
            /// <summary>The values of a level's line.</summary>
            LevelScratch: float32[]
            /// <summary>The storage the evaluation of flows works in: one for the engine, as large as the largest plan.</summary>
            Flows: FlowStore
            /// <summary>The workspace and the port blocks of each plan.</summary>
            Lanes: Map<DefinitionKey, Workspace * PortBlocks>
            /// <summary>The sum of what is routed to each bus, one block of the call's length for each of the most buses the engine may have.</summary>
            BusSums: float32[][]
            /// <summary>The stores a call publishes its dry voices to, one for each range of a call: none for an engine that delivers only the mix.</summary>
            Stores: DryStore[]
        }

/// <summary>
/// One stage of a stretch.
/// </summary>
type Stage =
    | MixInstances
    | CarryToOutput

/// <summary>
/// The part of a call a stretch's stages work on: its first sample, its length and the block of the call's output it fills.
/// </summary>
type Segment =
    {
        /// <summary>The engine's sample of the first sample of the segment.</summary>
        SegmentFrom: int64<sample>
        /// <summary>The number of samples, at most the lent call capacity.</summary>
        SegmentLength: int
        /// <summary>The part of the caller's output the segment's samples are carried to.</summary>
        SegmentOutput: Memory<float32>
        /// <summary>The store the segment's bed and dry voices are published to; nothing for an engine that delivers only the mix.</summary>
        SegmentStore: DryStore voption
    }

module Lent =

    /// <summary>
    /// Makes the lane of one definition.
    /// </summary>
    /// <param name="callLength">The most samples a call may have, the same as the buffers it will join.</param>
    /// <param name="definition">The definition.</param>
    /// <returns>The lane, or why its workspace is not made.</returns>
    let lane callLength definition =
        Workspace.make definition.Compiled
        |> Result.mapError (fun fault -> WorkspaceRefused(definition.Named, fault))
        |> Result.map (fun workspace ->
            { LaneKey = definition.Named
              LaneWorkspace = workspace
              LanePorts = PortBlocks.defaults callLength definition.Compiled })

    /// <summary>
    /// Makes the buffers for an engine.
    /// </summary>
    /// <param name="callLength">The most samples a call may have, at least one.</param>
    /// <param name="maxBlocks">The most ranges a call may have (one store each), at least one; an engine that delivers only the mix lends no store whatever the number.</param>
    /// <param name="engine">The engine, whose definitions say what is laid out.</param>
    /// <returns>The buffers, or why they are not made.</returns>
    let make callLength maxBlocks engine =
        let laneOf lanes definition =
            lanes
            |> Result.bind (fun held ->
                lane callLength definition
                |> Result.map (fun made -> Map.add made.LaneKey (made.LaneWorkspace, made.LanePorts) held))

        let storesOf () =
            let count =
                match engine.EngineDelivery with
                | MixedOnly -> 0
                | WithVoices -> maxBlocks

            let add made () =
                made
                |> Result.bind (fun held ->
                    DryStore.make (VoiceTable.slotCount engine.EngineTable) callLength
                    |> Result.mapError StoresRefused
                    |> Result.map (fun store -> store :: held))

            List.replicate count () |> List.fold add (Ok []) |> Result.map Array.ofList

        match callLength < 1, maxBlocks < 1 with
        | true, _ -> Error(CallLengthBelowOne callLength)
        | false, true -> Error(BlocksBelowOne maxBlocks)
        | false, false ->
            Definitions.toList engine.EngineDefinitions
            |> List.fold laneOf (Ok Map.empty)
            |> Result.bind (fun lanes ->
                storesOf ()
                |> Result.map (fun stores ->
                    { CallCapacity = callLength
                      Destination = Array.zeroCreate<float32> callLength
                      FirstScratch = Array.zeroCreate<float32> callLength
                      SecondScratch = Array.zeroCreate<float32> callLength
                      LevelScratch = Array.zeroCreate<float32> callLength
                      Flows = ParameterSource.flowStore ()
                      Lanes = lanes
                      BusSums = Array.init (Buses.capacity engine.EngineStanding.StandingBuses) (fun _ -> Array.zeroCreate<float32> callLength)
                      Stores = stores }))

    /// <summary>
    /// The most samples a call may have.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <returns>The count.</returns>
    let callCapacity lent = lent.CallCapacity

    /// <summary>
    /// The buffers with lanes added.
    /// </summary>
    /// <param name="lanes">The lanes, made for the same call length as the buffers; a lane for a key the buffers hold replaces it, which no admission does.</param>
    /// <param name="lent">The buffers.</param>
    /// <returns>Buffers holding the lanes too; the arrays of the buffers are the same arrays, so the buffers the caller held are still good for every definition they were made for.</returns>
    /// <remarks>Allocates the nodes of one map addition for each lane, once.</remarks>
    let admit lanes lent =
        { lent with
            Lanes =
                lanes
                |> List.fold (fun held made -> Map.add made.LaneKey (made.LaneWorkspace, made.LanePorts) held) lent.Lanes }

    /// <summary>
    /// The number of bus sums lent.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <returns>The most buses an engine may have for the buffers to serve it.</returns>
    let busesLent lent = Array.length lent.BusSums

    /// <summary>
    /// The number of stores a call may publish to: the most ranges a call may have.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <returns>The count; zero for an engine that delivers only the mix.</returns>
    let blocksLent lent = Array.length lent.Stores

    /// <summary>
    /// The same buffers with at most a given number of stores: a call over them has no more ranges than that.
    /// </summary>
    /// <param name="blocks">The most stores the call may publish to; below zero is none.</param>
    /// <param name="lent">The buffers.</param>
    /// <returns>Buffers whose stores are the first of the stores lent, the same stores and not copies; a caller that can queue only so many blocks lends the call that many.</returns>
    /// <remarks>It allocates the record and the array of the stores it keeps, and nothing that grows with the call.</remarks>
    let limited blocks lent =
        match blocks >= Array.length lent.Stores with
        | true -> lent
        | false -> { lent with Stores = Array.sub lent.Stores 0 (max 0 blocks) }

    /// <summary>
    /// The stores of the buffers, in the order a call fills them.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <returns>The stores, which the caller reads after a call and never writes: those with frames above zero were published by the call, in order.</returns>
    let stores lent = lent.Stores

    /// <summary>
    /// The store that publishes the range with a number in a call.
    /// </summary>
    /// <param name="index">The number of the range in the call, from zero.</param>
    /// <param name="lent">The buffers.</param>
    /// <returns>The store, or nothing when none is lent for it (an engine that delivers only the mix lends none).</returns>
    let storeAt index lent =
        match index >= 0 && index < Array.length lent.Stores with
        | true -> ValueSome lent.Stores[index]
        | false -> ValueNone

    /// <summary>
    /// Empties every store, so that what a call did not publish reads as not published.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    let clearStores lent =
        for store in lent.Stores do
            DryStore.clear store

module Stages =

    let all = [ MixInstances; CarryToOutput ]

    /// <summary>
    /// Adds the first scratch block into the sum of a destination: the main mix, or a bus's sum.
    /// </summary>
    /// <param name="lent">The buffers, whose first scratch block holds the samples to add.</param>
    /// <param name="count">The samples to add.</param>
    /// <param name="buses">The buses, which tell the slot of a bus's sum.</param>
    /// <param name="destination">Where the block is added.</param>
    /// <returns>Nothing when it was added; the name of the bus when the destination is a bus that does not exist, which is a defect.</returns>
    let private addInto lent count buses destination =
        match destination with
        | Main ->
            Sum.addLanes
                (ReadOnlySpan<float32>(lent.Destination, 0, count))
                (ReadOnlySpan<float32>(lent.FirstScratch, 0, count))
                (Span<float32>(lent.Destination, 0, count))

            ValueNone
        | Bus name ->
            match Buses.slotOf name buses with
            | ValueNone -> ValueSome name
            | ValueSome slot ->
                let sums = lent.BusSums[slot]

                Sum.addLanes
                    (ReadOnlySpan<float32>(sums, 0, count))
                    (ReadOnlySpan<float32>(lent.FirstScratch, 0, count))
                    (Span<float32>(sums, 0, count))

                ValueNone

    /// <summary>
    /// Publishes a placed instance's dry voice: its slot of the store gets its generation, begin, ramp and the samples just rendered, copied.
    /// </summary>
    /// <param name="lent">The buffers, whose first scratch block holds the instance's samples.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table the segment is rendered from.</param>
    /// <param name="one">The instance before the segment.</param>
    /// <param name="sounding">Its state after the segment.</param>
    /// <param name="ramp">The ramp of its place.</param>
    /// <param name="store">The store of the segment.</param>
    /// <returns>The instance after the segment, or the fault.</returns>
    let private publish lent segment table one sounding ramp store =
        match VoiceTable.slotIndexOf one.Identity table with
        | ValueNone -> Error(TableFailed(UnknownInstance one.Identity))
        | ValueSome slot ->
            match DryStore.voice slot one.Generation (one.StartedAt / 1L<sample>) ramp store with
            | Error fault -> Error(StoreRefused fault)
            | Ok() ->
                BlockApplication.mapLanes
                    CopyFill
                    (ReadOnlySpan<float32>(lent.FirstScratch, 0, segment.SegmentLength))
                    (DryStore.dryToWrite slot store)

                Ok { one with State = sounding }

    /// <summary>
    /// Renders one instance's segment into the lent scratch block and, when the instance has no place, adds it into the destination, which is the bed; when it has a place, publishes it dry to the segment's store instead.
    /// </summary>
    /// <remarks>An instance with a place is the dry voice of a source in the world: it is rendered, so that its state advances, and left out of the bed, for the late stage to place (ADR-0017 rule 2); it is copied, with its level and its fade and no gain of any kind, to its slot of the store.</remarks>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table the segment is rendered from.</param>
    /// <param name="buses">The buses, which tell the slot a bus's sum has.</param>
    /// <param name="one">The instance, whose clock is the segment's first sample minus its start.</param>
    /// <returns>The instance after the segment, or the fault.</returns>
    let private renderOne lent segment table buses one =
        match Map.tryFind one.DefinedBy lent.Lanes with
        | None -> Error(NothingLentFor one.DefinedBy)
        | Some(workspace, ports) ->
            let count = segment.SegmentLength
            let first = Span<float32>(lent.FirstScratch, 0, count)

            let second =
                match List.length (Plan.outputs one.Plan) > 1 with
                | true -> Span<float32>(lent.SecondScratch, 0, count)
                | false -> Span<float32>()

            let levels = Span<float32>(lent.LevelScratch, 0, count)
            let clock = segment.SegmentFrom - one.StartedAt

            match Sounding.render workspace ports lent.Flows levels clock first second one.State with
            | Error fault -> Error(StretchFailed(one.Identity, fault))
            | Ok sounding ->
                match Sounding.place sounding, segment.SegmentStore with
                | Some ramp, ValueSome store -> publish lent segment table one sounding ramp store
                | Some _, ValueNone -> Ok { one with State = sounding }
                | None, _ ->
                    match addInto lent count buses one.Destination with
                    | ValueNone -> Ok { one with State = sounding }
                    | ValueSome missing -> Error(BusMissing missing)

    /// <summary>
    /// Renders each instance in the order of mixing and adds each one that has no place into the destination, which starts as positive zero.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table the segment is rendered from.</param>
    /// <param name="buses">The buses, which tell the slot of a bus's sum.</param>
    /// <param name="remaining">The instances still to render, in the order of mixing.</param>
    /// <param name="rendered">The instances already rendered, last first.</param>
    /// <returns>Every instance after the segment, or the first fault.</returns>
    [<TailCall>]
    let rec private renderAll lent segment table buses remaining rendered =
        match remaining with
        | [] -> Ok(List.rev rendered)
        | one :: rest ->
            match renderOne lent segment table buses one with
            | Error fault -> Error fault
            | Ok next -> renderAll lent segment table buses rest (next :: rendered)

    let private noBuses = Buses.make 0

    /// <summary>
    /// Carries the main destination to the caller's output, and to the store of the segment when one is lent.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    let private carry lent segment =
        BlockApplication.mapLanes
            CopyFill
            (ReadOnlySpan<float32>(lent.Destination, 0, segment.SegmentLength))
            segment.SegmentOutput.Span

        match segment.SegmentStore with
        | ValueSome store ->
            BlockApplication.mapLanes
                CopyFill
                (ReadOnlySpan<float32>(lent.Destination, 0, segment.SegmentLength))
                (DryStore.bedToWrite store)
        | ValueNone -> ()

    /// <summary>
    /// Runs one stage over a segment of an engine with no bus.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table before the stage.</param>
    /// <param name="stage">The stage.</param>
    /// <returns>The voice table after the stage, or the fault.</returns>
    let private run lent segment table stage =
        match stage with
        | MixInstances ->
            BlockApplication.fillLanes { ConstantFill.Value = 0.0f } (Span<float32>(lent.Destination, 0, segment.SegmentLength))

            renderAll lent segment table noBuses (VoiceTable.instances table) []
            |> Result.map (fun rendered -> VoiceTable.replaceAll rendered table)
        | CarryToOutput ->
            carry lent segment
            Ok table

    /// <summary>
    /// Runs every stage of the list over a segment, each on the table the one before left.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table before the segment.</param>
    /// <returns>The voice table after the segment, or the first fault.</returns>
    let runAll lent segment table =
        all
        |> List.fold (fun outcome stage -> outcome |> Result.bind (fun held -> run lent segment held stage)) (Ok table)

    /// <summary>
    /// Renders one bus's segment: its sum is the value of its audio input, its level is applied, and its output is added to its destination.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="buses">The buses, which tell the slot of a bus's sum.</param>
    /// <param name="one">The bus, whose clock is the segment's first sample minus the sample it was declared at.</param>
    /// <returns>The bus after the segment, or the fault.</returns>
    let private renderBus lent segment buses one =
        match Map.tryFind one.BusEffect lent.Lanes with
        | None -> Error(NothingLentFor one.BusEffect)
        | Some(workspace, ports) ->
            let count = segment.SegmentLength
            let first = Span<float32>(lent.FirstScratch, 0, count)
            let levels = Span<float32>(lent.LevelScratch, 0, count)
            let clock = segment.SegmentFrom - one.BusDeclaredAt

            let stretch = (PortBlocks.written one.BusInput ports).Slice(0, count)
            BlockApplication.mapLanes CopyFill (ReadOnlySpan<float32>(lent.BusSums[one.BusSlot], 0, count)) stretch

            match Sounding.renderFed one.BusInput workspace ports lent.Flows levels clock first (Span<float32>()) one.BusSounding with
            | Error fault -> Error(BusStretchFailed(one.BusNamed, fault))
            | Ok sounding ->
                match addInto lent count buses one.BusOutput with
                | ValueNone -> Ok { one with BusSounding = sounding }
                | ValueSome missing -> Error(BusMissing missing)

    /// <summary>
    /// Renders each bus in the order of evaluation, the latest declared first.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="buses">The buses, which tell the slot of a bus's sum.</param>
    /// <param name="remaining">The buses still to render, the latest declared first.</param>
    /// <param name="rendered">The buses already rendered, last first.</param>
    /// <returns>Every bus after the segment, or the first fault.</returns>
    [<TailCall>]
    let rec private renderBuses lent segment buses remaining rendered =
        match remaining with
        | [] -> Ok rendered
        | one :: rest ->
            match renderBus lent segment buses one with
            | Error fault -> Error fault
            | Ok next -> renderBuses lent segment buses rest (next :: rendered)

    /// <summary>
    /// Empties the sum of each bus, so that what is routed to it is added to positive zero.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="remaining">The buses whose sums are still to empty.</param>
    [<TailCall>]
    let rec private emptySums lent segment remaining =
        match remaining with
        | [] -> ()
        | one :: rest ->
            BlockApplication.fillLanes { ConstantFill.Value = 0.0f } (Span<float32>(lent.BusSums[one.BusSlot], 0, segment.SegmentLength))
            emptySums lent segment rest

    /// <summary>
    /// Runs the stages of a segment of an engine that has buses: the instances are mixed into the main destination and into the sums of their buses, then the buses are rendered from the latest declared to the earliest, each adding its output into its destination, then the main destination is carried to the output.
    /// </summary>
    /// <param name="lent">The buffers.</param>
    /// <param name="segment">The segment.</param>
    /// <param name="table">The voice table before the segment.</param>
    /// <param name="buses">The buses before the segment.</param>
    /// <returns>The voice table and the buses after the segment, or the first fault.</returns>
    let runAllWithBuses lent segment table buses =
        BlockApplication.fillLanes { ConstantFill.Value = 0.0f } (Span<float32>(lent.Destination, 0, segment.SegmentLength))
        emptySums lent segment (Buses.inDeclarationOrder buses)

        match renderAll lent segment table buses (VoiceTable.instances table) [] with
        | Error fault -> Error fault
        | Ok rendered ->
            match renderBuses lent segment buses (Buses.inEvaluationOrder buses) [] with
            | Error fault -> Error fault
            | Ok changed ->
                carry lent segment
                Ok(struct (VoiceTable.replaceAll rendered table, Buses.replaceAll changed buses))
