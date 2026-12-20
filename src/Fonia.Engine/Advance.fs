namespace Fonia.Engine

open System
open Fonia.Patch
open Fonia.Primitives

module Advance =

    /// <summary>
    /// How many ranges a call has begun, and the sample where the first range that no store is lent for begins.
    /// </summary>
    [<Struct>]
    type private Ranges =
        {
            /// <summary>The number of ranges begun.</summary>
            RangeCount: int
            /// <summary>The first sample of the first range beyond the stores lent, or the first sample of the call while none is.</summary>
            RangeFits: int64<sample>
        }

    /// <summary>
    /// What a pass over a call does: planning counts its ranges against the stores lent and writes nothing; rendering renders them and publishes.
    /// </summary>
    [<Struct>]
    type private Pass =
        | Planning of held: int
        | Rendering

    /// <summary>
    /// What a call has made of the engine so far: the table, the version each definition starts with, and what it recorded, last first.
    /// </summary>
    type private Running =
        {
            /// <summary>The voice table.</summary>
            RunTable: VoiceTable<Plan, Sounding>
            /// <summary>The version each definition starts with, and the buses.</summary>
            RunStanding: Standing
            /// <summary>The entries recorded, the latest first.</summary>
            RunEntries: Entry<DefinitionKey, Reason> list
            /// <summary>The ranges begun.</summary>
            RunRanges: Ranges
        }

    /// <summary>
    /// The call being made: its first sample and the caller's output for all of it.
    /// </summary>
    type private Call =
        {
            /// <summary>The first sample of the call.</summary>
            CallFrom: int64<sample>
            /// <summary>The caller's output.</summary>
            CallOutput: Memory<float32>
        }

    /// <summary>
    /// Folds a step that may fail over a list, stopping at the first failure.
    /// </summary>
    /// <param name="step">The step, taking what has been made and the next item.</param>
    /// <param name="state">What has been made.</param>
    /// <param name="items">The items still to take.</param>
    /// <returns>What was made after every item, or the first failure.</returns>
    [<TailCall>]
    let rec private foldResult step state items =
        match items with
        | [] -> Ok state
        | item :: rest ->
            match step state item with
            | Error fault -> Error fault
            | Ok next -> foldResult step next rest

    /// <summary>
    /// Records that an event was refused; nothing else changes.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="reason">The reason.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, with the entry.</returns>
    let private refused landed reason running =
        Ok { running with RunEntries = Entry.Refused(landed, reason) :: running.RunEntries }

    /// <summary>
    /// Records that an event was applied, with a new table.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="table">The voice table after the event.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, with the entry.</returns>
    let private applied landed table running =
        Ok
            { running with
                RunTable = table
                RunEntries = Entry.Applied landed :: running.RunEntries }

    /// <summary>
    /// The reason the voice table's refusal is written as in the journal.
    /// </summary>
    /// <param name="refusal">The table's refusal.</param>
    /// <returns>The reason.</returns>
    let private reasonOfTable refusal =
        match refusal with
        | UnknownInstance _ -> Reason.UnknownInstance
        | DuplicateInstance _ -> Reason.DuplicateIdentity
        | NotSounding _ -> Reason.NotSounding
        | GhostsFull _ -> Reason.GhostsFull

    /// <summary>
    /// The reason a refusal of a change to a sounding part is written as, when it is one an event may bring.
    /// </summary>
    /// <param name="refusal">The refusal.</param>
    /// <returns>The reason; or the refusal itself when it can only come from a defect.</returns>
    let private reasonOfSounding refusal =
        match refusal with
        | UnknownParameter _ -> Ok Reason.UnknownParameter
        | NotDrivable _ -> Ok Reason.NotDrivable
        | ValueNotAllowed _ -> Ok Reason.OutOfRange
        | LineRefused _ -> Ok Reason.OutOfRange
        | LevelNotAllowed _ -> Ok Reason.OutOfRange
        | LevelRefused _ -> Ok Reason.OutOfRange
        | NoPlace -> Ok Reason.Unplaceable
        | PlaceGlideRefused _ -> Ok Reason.OutOfRange
        | WrongUnit _ -> Ok Reason.WrongUnit
        | FlowRefused _ -> Ok Reason.FlowRefused
        | LayerKindDiffers _ -> Ok Reason.LayerKindDiffers
        | UnknownLayer _ -> Ok Reason.UnknownLayer
        | FadeRefused _ -> Error refusal
        | StateRefused _ -> Error refusal

    /// <summary>
    /// Fades the victim of a steal, when it was sounding: a line to zero over the steal's fade from the sample of the start.
    /// </summary>
    /// <param name="before">The table before the start.</param>
    /// <param name="at">The sample of the start.</param>
    /// <param name="steal">What the table recorded of the steal.</param>
    /// <param name="table">The table after the start.</param>
    /// <returns>The table with the victim's level fading; a victim that was already releasing keeps its own line.</returns>
    let private fadeVictim before at steal table =
        match VoiceTable.find steal.Victim before, VoiceTable.find steal.Victim table with
        | Some { Life = Sounding } as sounding, Some stolen ->
            let started = sounding.Value.StartedAt
            let duration = ReleasePolicy.duration (VoiceTable.stealFade table)

            Sounding.fade (at - started) duration stolen.State
            |> Result.mapError (fun fault -> ChangeFailed(steal.Victim, fault))
            |> Result.map (fun faded -> VoiceTable.replaceAll [ { stolen with State = faded } ] table)
        | Some { Life = Releasing _ }, Some _ -> Ok table
        | Some { Life = Stolen _ }, Some _ -> Ok table
        | None, _ -> Error(TableFailed(UnknownInstance steal.Victim))
        | Some _, None -> Error(TableFailed(UnknownInstance steal.Victim))

    /// <summary>
    /// Makes the sounding part of a start: the arguments tested in the order of their names, then the place, when there is one.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="arguments">The arguments.</param>
    /// <param name="place">The point the instance starts at, when the event gives one.</param>
    /// <returns>The sounding part, or every refusal in order.</returns>
    let private soundingOf plan arguments place =
        match Sounding.start plan arguments, place with
        | Error refusals, _ -> Error refusals
        | Ok sounding, None -> Ok sounding
        | Ok sounding, Some point -> Ok(Sounding.placeAtStart point sounding)

    /// <summary>
    /// Applies a start: the definition found, the identity free, a place refused in an engine that delivers only the mix, the sounding part made (which tests the arguments in the order of their names), the instance entered, a steal journalled after the start's entry.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="landed">The event.</param>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="identity">The identity of the new instance.</param>
    /// <param name="arguments">The arguments.</param>
    /// <param name="place">The point the instance starts at, when the event gives one.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyStart engine landed definition identity arguments place running =
        let at = landed.Effective.At

        let found =
            Map.tryFind definition running.RunStanding.StandingCurrent
            |> Option.bind (fun key -> Definitions.find key engine.EngineDefinitions)

        match found with
        | None -> refused landed Reason.UnknownDefinition running
        | Some chosen ->
            match VoiceTable.find identity running.RunTable, place, engine.EngineDelivery with
            | Some _, _, _ -> refused landed Reason.DuplicateIdentity running
            | None, Some _, MixedOnly -> refused landed Reason.Unplaceable running
            | None, Some _, WithVoices
            | None, None, MixedOnly
            | None, None, WithVoices ->
                match soundingOf chosen.Compiled arguments place with
                | Error [] -> Error(StartFailed(identity, []))
                | Error(first :: others) ->
                    match reasonOfSounding first with
                    | Ok reason -> refused landed reason running
                    | Error _ -> Error(StartFailed(identity, first :: others))
                | Ok sounding ->
                    match VoiceTable.start (Instance.start identity chosen at sounding) running.RunTable with
                    | Error refusal -> refused landed (reasonOfTable refusal) running
                    | Ok(table, None) -> applied landed table running
                    | Ok(table, Some steal) ->
                        fadeVictim running.RunTable at steal table
                        |> Result.bind (fun faded ->
                            applied landed faded running
                            |> Result.map (fun made ->
                                { made with RunEntries = Entry.Stole(landed.Effective.Sequence, steal) :: made.RunEntries }))

    /// <summary>
    /// Applies a set or a ramp: the instance found, then the change of the sounding part at the instance's clock, which finds the port and tests the value against the port's role.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="identity">The identity of the instance.</param>
    /// <param name="change">The change, from the instance's clock and the sounding part.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyChange landed identity change running =
        match VoiceTable.find identity running.RunTable with
        | None -> refused landed Reason.UnknownInstance running
        | Some one ->
            match change (landed.Effective.At - one.StartedAt) one.State with
            | Ok changed -> applied landed (VoiceTable.replaceAll [ { one with State = changed } ] running.RunTable) running
            | Error refusal ->
                match reasonOfSounding refusal with
                | Ok reason -> refused landed reason running
                | Error defect -> Error(ChangeFailed(identity, defect))

    /// <summary>
    /// Applies a change of the level of a bus: the bus found, then the change of its sounding part at the bus's clock.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="bus">The name of the bus.</param>
    /// <param name="change">The change, from the bus's clock and its sounding part.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyBusChange landed bus change running =
        match Buses.find bus running.RunStanding.StandingBuses with
        | None -> refused landed Reason.UnknownBus running
        | Some one ->
            match change (landed.Effective.At - one.BusDeclaredAt) one.BusSounding with
            | Ok changed ->
                Ok
                    { running with
                        RunStanding =
                            { running.RunStanding with
                                StandingBuses = Buses.replaceAll [ { one with BusSounding = changed } ] running.RunStanding.StandingBuses }
                        RunEntries = Entry.Applied landed :: running.RunEntries }
            | Error refusal ->
                match reasonOfSounding refusal with
                | Ok reason -> refused landed reason running
                | Error defect -> Error(BusChangeFailed(bus, defect))

    /// <summary>
    /// Applies a change of the level of an instance or of a bus.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="target">The instance or the bus.</param>
    /// <param name="change">The change, from the clock of the instance or of the bus and its sounding part.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyLevelChange landed target change running =
        match target with
        | TargetInstance identity -> applyChange landed identity change running
        | TargetBus bus -> applyBusChange landed bus change running

    /// <summary>
    /// Applies a flow sent to a layer of a parameter: the instance found, the stamp checked against the instance's own definition and revision, then the sounding part's change at the instance's clock, which finds the port, checks its unit and fills the moves from now once.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="identity">The identity of the instance.</param>
    /// <param name="parameter">The port's name.</param>
    /// <param name="layer">The layer replaced.</param>
    /// <param name="expression">The flow's expression.</param>
    /// <param name="kind">The unit the flow was written in.</param>
    /// <param name="stamp">The definition and revision the flow was written for.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault; the journal's entry holds the filled expression.</returns>
    let private applyFlow landed identity parameter layer expression kind stamp running =
        match VoiceTable.find identity running.RunTable with
        | None -> refused landed Reason.UnknownInstance running
        | Some one ->
            match stamp with
            | Unstamped -> refused landed Reason.RevisionMissing running
            | Stamped(definition, revision) when definition <> one.DefinedBy.Id || revision <> one.DefinedBy.Version ->
                refused landed Reason.RevisionDiffers running
            | Stamped _ ->
                match Sounding.sendFlow parameter layer expression kind (landed.Effective.At - one.StartedAt) one.State with
                | Ok(changed, filled) ->
                    let sent = SendFlow(identity, parameter, layer, filled, kind, stamp)
                    let recorded = { landed with Effective = { landed.Effective with Event = sent } }
                    applied recorded (VoiceTable.replaceAll [ { one with State = changed } ] running.RunTable) running
                | Error refusal ->
                    match reasonOfSounding refusal with
                    | Ok reason -> refused landed reason running
                    | Error defect -> Error(ChangeFailed(identity, defect))

    /// <summary>
    /// Applies a release: the instance's own definition's policy gives the fade and the removal sample.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="landed">The event.</param>
    /// <param name="identity">The identity of the instance.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyRelease engine landed identity running =
        let at = landed.Effective.At

        match VoiceTable.find identity running.RunTable with
        | None -> refused landed Reason.UnknownInstance running
        | Some one ->
            match Definitions.find one.DefinedBy engine.EngineDefinitions with
            | None -> Error(DefinitionMissing one.DefinedBy)
            | Some owner ->
                match VoiceTable.release identity at owner.Release running.RunTable with
                | Error refusal -> refused landed (reasonOfTable refusal) running
                | Ok table ->
                    match VoiceTable.find identity table, Sounding.fade (at - one.StartedAt) (ReleasePolicy.duration owner.Release) one.State with
                    | _, Error fault -> Error(ChangeFailed(identity, fault))
                    | None, Ok _ -> Error(TableFailed(UnknownInstance identity))
                    | Some releasing, Ok faded -> applied landed (VoiceTable.replaceAll [ { releasing with State = faded } ] table) running

    /// <summary>
    /// Applies a replace: the version it names, of the definition it names, becomes what later starts take.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="landed">The event.</param>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="key">The version that takes its place.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made.</returns>
    let private applyReplace engine landed definition key running =
        let known =
            Map.containsKey definition running.RunStanding.StandingCurrent
            && key.Id = definition
            && Definitions.find key engine.EngineDefinitions |> Option.isSome

        match known with
        | false -> refused landed Reason.UnknownDefinition running
        | true ->
            Ok
                { running with
                    RunStanding = { running.RunStanding with StandingCurrent = Map.add definition key running.RunStanding.StandingCurrent }
                    RunEntries = Entry.Applied landed :: running.RunEntries }

    /// <summary>
    /// Whether a bus may take a new route or a new bus delivering to it.
    /// </summary>
    /// <param name="destination">The destination.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>Nothing when the main mix or an open bus; otherwise the reason the destination is refused.</returns>
    let private destinationRefusal destination buses =
        match destination with
        | Main -> None
        | Bus name ->
            match Buses.find name buses with
            | None -> Some Reason.UnknownBus
            | Some { BusPhase = Closing _ } -> Some Reason.BusNotSounding
            | Some { BusPhase = Open } -> None

    /// <summary>
    /// Applies a declaration of a bus: the effect's definition found and fit for a bus, the name free, the output the main mix or an open bus declared before, a slot free, the sounding part made.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="landed">The event.</param>
    /// <param name="bus">The name of the bus.</param>
    /// <param name="effect">The identity of the effect's definition, of which the version a start would take is the effect.</param>
    /// <param name="output">Where the bus's output is added.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyDeclare engine landed bus effect output running =
        let found =
            Map.tryFind effect running.RunStanding.StandingCurrent
            |> Option.bind (fun key -> Definitions.find key engine.EngineDefinitions)

        match found with
        | None -> refused landed Reason.UnknownDefinition running
        | Some chosen ->
            match BusEffect.inputOf chosen.Compiled with
            | None -> refused landed Reason.NotABusEffect running
            | Some input ->
                match Buses.find bus running.RunStanding.StandingBuses, destinationRefusal output running.RunStanding.StandingBuses, Buses.freeSlot running.RunStanding.StandingBuses with
                | Some _, _, _ -> refused landed Reason.DuplicateBus running
                | None, Some reason, _ -> refused landed reason running
                | None, None, None -> refused landed Reason.BusesFull running
                | None, None, Some slot ->
                    match Sounding.start chosen.Compiled Map.empty with
                    | Error faults -> Error(BusStartFailed(bus, faults))
                    | Ok sounding ->
                        let made =
                            { BusNamed = bus
                              BusEffect = chosen.Named
                              BusSlot = slot
                              BusOutput = output
                              BusPhase = Open
                              BusDeclaredAt = landed.Effective.At
                              BusInput = input
                              BusSounding = sounding }

                        Ok
                            { running with
                                RunStanding = { running.RunStanding with StandingBuses = Buses.add made running.RunStanding.StandingBuses }
                                RunEntries = Entry.Applied landed :: running.RunEntries }

    /// <summary>
    /// Applies a route: the instance found, a place kept when the destination is a bus, the destination an open bus or the main mix.
    /// </summary>
    /// <param name="landed">The event.</param>
    /// <param name="identity">The identity of the instance.</param>
    /// <param name="destination">Where its samples are added from now on.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyRoute landed identity destination running =
        match VoiceTable.find identity running.RunTable with
        | None -> refused landed Reason.UnknownInstance running
        | Some one ->
            let placed = destination <> Main && (Sounding.place one.State).IsSome

            match placed, destinationRefusal destination running.RunStanding.StandingBuses with
            | true, _ -> refused landed Reason.RoutedPlaced running
            | false, Some reason -> refused landed reason running
            | false, None ->
                applied landed (VoiceTable.replaceAll [ { one with Destination = destination } ] running.RunTable) running

    /// <summary>
    /// Applies a removal of a bus: the bus found and open, nothing routed to it, its level faded by its effect's release policy, its removal sample set.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="landed">The event.</param>
    /// <param name="bus">The name of the bus.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyRemove engine landed bus running =
        let at = landed.Effective.At

        match Buses.find bus running.RunStanding.StandingBuses with
        | None -> refused landed Reason.UnknownBus running
        | Some { BusPhase = Closing _ } -> refused landed Reason.BusNotSounding running
        | Some one ->
            let routed = VoiceTable.instances running.RunTable |> List.exists (fun each -> each.Destination = Bus bus)

            match routed || Buses.isDeliveredTo bus running.RunStanding.StandingBuses, Definitions.find one.BusEffect engine.EngineDefinitions with
            | true, _ -> refused landed Reason.BusInUse running
            | false, None -> Error(DefinitionMissing one.BusEffect)
            | false, Some owner ->
                match Sounding.fade (at - one.BusDeclaredAt) (ReleasePolicy.duration owner.Release) one.BusSounding with
                | Error fault -> Error(BusChangeFailed(bus, fault))
                | Ok faded ->
                    let closing =
                        { one with
                            BusPhase = Closing(ReleasePolicy.removalSample owner.Release at)
                            BusSounding = faded }

                    Ok
                        { running with
                            RunStanding = { running.RunStanding with StandingBuses = Buses.replaceAll [ closing ] running.RunStanding.StandingBuses }
                            RunEntries = Entry.Applied landed :: running.RunEntries }

    /// <summary>
    /// Applies one event at its effective sample.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <param name="landed">The event.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private applyEvent engine running landed =
        match landed.Effective.Event with
        | StartInstance(definition, identity, arguments) -> applyStart engine landed definition identity arguments None running
        | StartPlaced(definition, identity, arguments, place) ->
            applyStart engine landed definition identity arguments (Some place) running
        | SetPlace(identity, place) -> applyChange landed identity (fun _ sounding -> Sounding.setPlace place sounding) running
        | RampPlace(identity, place, duration) ->
            applyChange landed identity (fun _ sounding -> Sounding.glidePlace landed.Effective.At duration place sounding) running
        | SetParameter(identity, parameter, value) -> applyChange landed identity (Sounding.set parameter value) running
        | RampParameter(identity, parameter, target, duration) ->
            applyChange landed identity (fun clock sounding -> Sounding.ramp parameter target clock duration sounding) running
        | SendFlow(identity, parameter, layer, expression, kind, stamp) ->
            applyFlow landed identity parameter layer expression kind stamp running
        | DeclareBus(bus, effect, output) -> applyDeclare engine landed bus effect output running
        | RouteInstance(identity, destination) -> applyRoute landed identity destination running
        | RemoveBus bus -> applyRemove engine landed bus running
        | RemoveModulation(identity, parameter, name) ->
            applyChange landed identity (fun _ sounding -> Sounding.removeModulation parameter name sounding) running
        | ReleaseInstance identity -> applyRelease engine landed identity running
        | ReplaceDefinition(definition, key) -> applyReplace engine landed definition key running
        | WithdrawPending _ -> Ok { running with RunEntries = Entry.Applied landed :: running.RunEntries }
        | SetLevel(target, level) -> applyLevelChange landed target (fun _ sounding -> Sounding.setLevel level sounding) running
        | RampLevel(target, level, duration) ->
            applyLevelChange landed target (fun clock sounding -> Sounding.rampLevel level clock duration sounding) running

    /// <summary>
    /// Begins the next range of a call.
    /// </summary>
    /// <param name="pass">The pass: a planning pass remembers where the stores lent run out.</param>
    /// <param name="at">The first sample of the range.</param>
    /// <param name="ranges">The ranges begun so far.</param>
    /// <returns>The ranges with this one.</returns>
    let private begun pass at ranges =
        let fits =
            match pass with
            | Planning held when ranges.RangeCount = held -> at
            | Planning _ -> ranges.RangeFits
            | Rendering -> ranges.RangeFits

        { RangeCount = ranges.RangeCount + 1
          RangeFits = fits }

    /// <summary>
    /// Starts the store that publishes a range.
    /// </summary>
    /// <param name="store">The store, when one is lent.</param>
    /// <param name="at">The first sample of the range.</param>
    /// <param name="length">The samples of the range.</param>
    /// <returns>Nothing, or the refusal of the store.</returns>
    let private started store at length =
        match store with
        | ValueNone -> Ok()
        | ValueSome held -> Fonia.Place.DryStore.start (at / 1L<sample>) length held |> Result.mapError StoreRefused

    /// <summary>
    /// Makes every removal due at a sample.
    /// </summary>
    /// <param name="removals">The removal samples of the table that fall after the range's first sample.</param>
    /// <param name="at">The sample the range ends at.</param>
    /// <param name="table">The voice table.</param>
    /// <returns>The table without the instances removed at or before the sample; the same table when none is due.</returns>
    let private removedBy removals at table =
        match removals |> List.exists (fun removal -> removal <= at) with
        | true -> VoiceTable.removeDue at table |> fst
        | false -> table

    /// <summary>
    /// Goes through a range of samples, cut at every removal sample inside it: a planning pass counts each cut range and removes what is due; a rendering pass runs the stages for each, with the store that publishes it, and then removes what is due.
    /// </summary>
    /// <param name="pass">The pass.</param>
    /// <param name="lent">The buffers.</param>
    /// <param name="call">The call.</param>
    /// <param name="cursor">The first sample not yet reached.</param>
    /// <param name="ending">The sample after the last of the range.</param>
    /// <param name="table">The voice table.</param>
    /// <param name="ranges">The ranges begun so far.</param>
    /// <returns>The table at the end of the range, with every removal due at or before it made, and the ranges begun; or the fault.</returns>
    /// <remarks>This is the path of an engine that has no bus declared: it is the path of every call before buses were built, and renderRangeWithBuses is its form with buses, kept apart so that a call with no bus allocates exactly what it did.</remarks>
    [<TailCall>]
    let rec private renderRange pass lent call cursor ending table ranges =
        match cursor >= ending with
        | true -> Ok(struct (table, ranges))
        | false ->
            let removals =
                VoiceTable.instances table
                |> List.choose (fun one -> Life.removedAt one.Life)
                |> List.filter (fun at -> at > cursor)

            let next = removals |> List.fold min ending
            let length = int ((next - cursor) / 1L<sample>)
            let counted = begun pass cursor ranges

            match pass with
            | Planning _ -> renderRange pass lent call next ending (removedBy removals next table) counted
            | Rendering ->
                let store = Lent.storeAt ranges.RangeCount lent

                let segment =
                    { SegmentFrom = cursor
                      SegmentLength = length
                      SegmentOutput = call.CallOutput.Slice(int ((cursor - call.CallFrom) / 1L<sample>), length)
                      SegmentStore = store }

                match started store cursor length with
                | Error fault -> Error fault
                | Ok() ->
                    match Stages.runAll lent segment table with
                    | Error fault -> Error fault
                    | Ok rendered -> renderRange pass lent call next ending (removedBy removals next rendered) counted

    /// <summary>
    /// Goes through a range of samples as renderRange does, for an engine that has buses: the cuts include the samples at which buses are removed, the stages are those with buses, and the buses due for removal are removed with the instances.
    /// </summary>
    /// <param name="pass">The pass.</param>
    /// <param name="lent">The buffers.</param>
    /// <param name="call">The call.</param>
    /// <param name="cursor">The first sample not yet reached.</param>
    /// <param name="ending">The sample after the last of the range.</param>
    /// <param name="table">The voice table.</param>
    /// <param name="buses">The buses.</param>
    /// <param name="ranges">The ranges begun so far.</param>
    /// <returns>The table and the buses at the end of the range, with every removal due at or before it made, and the ranges begun; or the fault.</returns>
    [<TailCall>]
    let rec private renderRangeWithBuses pass lent call cursor ending table buses ranges =
        match cursor >= ending with
        | true -> Ok(struct (table, buses, ranges))
        | false ->
            let removals =
                (VoiceTable.instances table |> List.choose (fun one -> Life.removedAt one.Life))
                @ Buses.removalSamples buses
                |> List.filter (fun at -> at > cursor)

            let next = removals |> List.fold min ending
            let length = int ((next - cursor) / 1L<sample>)
            let counted = begun pass cursor ranges

            match pass with
            | Planning _ ->
                renderRangeWithBuses pass lent call next ending (removedBy removals next table) (Buses.removeDue next buses) counted
            | Rendering ->
                let store = Lent.storeAt ranges.RangeCount lent

                let segment =
                    { SegmentFrom = cursor
                      SegmentLength = length
                      SegmentOutput = call.CallOutput.Slice(int ((cursor - call.CallFrom) / 1L<sample>), length)
                      SegmentStore = store }

                match started store cursor length with
                | Error fault -> Error fault
                | Ok() ->
                    match Stages.runAllWithBuses lent segment table buses with
                    | Error fault -> Error fault
                    | Ok(struct (rendered, changed)) ->
                        renderRangeWithBuses
                            pass
                            lent
                            call
                            next
                            ending
                            (removedBy removals next rendered)
                            (Buses.removeDue next changed)
                            counted

    /// <summary>
    /// Takes one stretch: removals are already made, so its events are applied in order, then its samples are gone through.
    /// </summary>
    /// <param name="pass">The pass.</param>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="lent">The buffers.</param>
    /// <param name="call">The call.</param>
    /// <param name="running">What the call has made so far.</param>
    /// <param name="stretch">The stretch.</param>
    /// <returns>What the call has made, or the fault.</returns>
    let private takeStretch pass engine lent call running stretch =
        foldResult (applyEvent engine) running stretch.Applied
        |> Result.bind (fun applying ->
            let ending = stretch.From + stretch.Length

            match Buses.isEmpty applying.RunStanding.StandingBuses with
            | true ->
                match renderRange pass lent call stretch.From ending applying.RunTable applying.RunRanges with
                | Error fault -> Error fault
                | Ok(struct (table, ranges)) ->
                    Ok
                        { applying with
                            RunTable = table
                            RunRanges = ranges }
            | false ->
                let buses = applying.RunStanding.StandingBuses

                match renderRangeWithBuses pass lent call stretch.From ending applying.RunTable buses applying.RunRanges with
                | Error fault -> Error fault
                | Ok(struct (table, changed, ranges)) ->
                    Ok
                        { applying with
                            RunTable = table
                            RunStanding = { applying.RunStanding with StandingBuses = changed }
                            RunRanges = ranges })

    /// <summary>
    /// What a call starts from: the engine's table and versions, no entry and no range.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="call">The call.</param>
    /// <returns>The start.</returns>
    let private startOf engine call =
        { RunTable = engine.EngineTable
          RunStanding = engine.EngineStanding
          RunEntries = []
          RunRanges =
            { RangeCount = 0
              RangeFits = call.CallFrom } }

    /// <summary>
    /// Goes through a call without rendering it: the ranges it would publish against the stores lent.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="lent">The buffers.</param>
    /// <param name="call">The call.</param>
    /// <param name="cuts">The stretches the pending events cut the call into.</param>
    /// <returns>The ranges, or the fault the events would meet.</returns>
    let private planned engine lent call cuts =
        foldResult (takeStretch (Planning(Lent.blocksLent lent)) engine lent call) (startOf engine call) cuts.Stretches
        |> Result.map _.RunRanges

    /// <summary>
    /// Refuses a call that needs more ranges than there are stores.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="lent">The buffers.</param>
    /// <param name="call">The call.</param>
    /// <param name="cuts">The stretches the pending events cut the call into.</param>
    /// <returns>Nothing when the stores lent are enough (an engine that delivers only the mix needs none); otherwise the refusal, or the fault the events would meet.</returns>
    let private provided engine lent call cuts =
        match engine.EngineDelivery with
        | MixedOnly -> Ok()
        | WithVoices ->
            match planned engine lent call cuts with
            | Error fault -> Error fault
            | Ok ranges when ranges.RangeCount > Lent.blocksLent lent ->
                Error(BlocksBeyondLent(ranges.RangeCount, Lent.blocksLent lent))
            | Ok _ -> Ok()

    /// <summary>
    /// Writes the entry of each withdrawal after the entry that applied it.
    /// </summary>
    /// <param name="withdrawn">What each withdrawal of the call dropped.</param>
    /// <param name="entries">The entries of the call, in order.</param>
    /// <returns>The entries with a report after each applied withdrawal: its sequence number and the events it dropped.</returns>
    let private withReports withdrawn entries =
        entries
        |> List.collect (fun entry ->
            match entry with
            | Entry.Applied landed ->
                match withdrawn |> List.tryFind (fun report -> report.By = landed.Effective) with
                | Some report -> [ entry; Entry.Withdrew(landed.Effective.Sequence, report.Dropped) ]
                | None -> [ entry ]
            | Entry.Refused(_, _) -> [ entry ]
            | Entry.Stole(_, _) -> [ entry ]
            | Entry.Admitted _ -> [ entry ]
            | Entry.AdmissionRefused _ -> [ entry ]
            | Entry.Withdrew(_, _) -> [ entry ])

    /// <summary>
    /// The engine and the journal a call ends with.
    /// </summary>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="cuts">The cuts of the call, whose remaining events stay pending.</param>
    /// <param name="span">The span of the call.</param>
    /// <param name="finished">What the call made of the table, the versions and the buses.</param>
    /// <param name="entries">The entries of the call, in order.</param>
    /// <returns>The engine at the end of the span and the journal.</returns>
    let private concluded engine cuts span finished entries =
        { engine with
            EngineTable = finished.RunTable
            EngineStanding = finished.RunStanding
            EnginePending = cuts.Remaining
            EngineClock = Span.endExclusive span },
        { Entries = entries }

    /// <summary>
    /// Moves the engine by a number of samples.
    /// </summary>
    /// <param name="lent">The buffers lent to the call.</param>
    /// <param name="count">The number of samples, zero or more.</param>
    /// <param name="output">The block the samples are written to, at least as long as the count.</param>
    /// <param name="engine">The engine before the call, which is not changed.</param>
    /// <returns>The engine after the call and what the call recorded, or the fault.</returns>
    /// <remarks>
    /// A fold over the stretches that the pending events cut the call into; in each, a fold over the events due at its first sample, then a fold over the fixed list of stages for each range between removals. A call refused for its length, its output or its span writes nothing.
    /// </remarks>
    let advance lent count output engine =
        let first = engine.EngineClock
        let call = { CallFrom = first; CallOutput = output }

        match Span.create first (int64 count * 1L<sample>) with
        | Error fault -> Error(SpanRefused fault)
        | Ok span ->
            match count > Lent.callCapacity lent, call.CallOutput.Length < count, count = 0 with
            | true, _, _ -> Error(CallBeyondLent(count, Lent.callCapacity lent))
            | false, true, _ -> Error(OutputTooShort(count, call.CallOutput.Length))
            | false, false, true ->
                Lent.clearStores lent
                Ok(engine, Journal.empty)
            | false, false, false when Buses.capacity engine.EngineStanding.StandingBuses > Lent.busesLent lent ->
                Error(BusesBeyondLent(Buses.capacity engine.EngineStanding.StandingBuses, Lent.busesLent lent))
            | false, false, false ->
                let struct (cuts, withdrawn) = Pending.cutWithdrawing span engine.EnginePending

                match provided engine lent call cuts with
                | Error fault -> Error fault
                | Ok() ->
                    Lent.clearStores lent

                    match withdrawn with
                    | [] ->
                        foldResult (takeStretch Rendering engine lent call) (startOf engine call) cuts.Stretches
                        |> Result.map (fun finished -> concluded engine cuts span finished (List.rev finished.RunEntries))
                    | _ ->
                        foldResult (takeStretch Rendering engine lent call) (startOf engine call) cuts.Stretches
                        |> Result.map (fun finished -> concluded engine cuts span finished (withReports withdrawn (List.rev finished.RunEntries)))

    /// <summary>
    /// The longest call that the stores lent can hold.
    /// </summary>
    /// <param name="lent">The buffers lent to the call.</param>
    /// <param name="engine">The engine before the call.</param>
    /// <param name="count">The samples the caller would like to call for, at most the lent call capacity.</param>
    /// <returns>The longest count, at most the count asked, that needs no more ranges than the stores lent; or the fault: a count below zero, or beyond the lent call capacity as a call would be. A call of that length is cut where the next range would have no store; an engine that delivers only the mix lends none and needs none.</returns>
    /// <remarks>A pure function of the engine: it goes through the events of the call without rendering, as the refusal of Advance.advance does.</remarks>
    let framesWithin lent engine count =
        let first = engine.EngineClock

        match engine.EngineDelivery, count with
        | _, below when below < 0 -> Error(SpanRefused(NegativeCount(int64 below * 1L<sample>)))
        | _, beyond when beyond > Lent.callCapacity lent -> Error(CallBeyondLent(beyond, Lent.callCapacity lent))
        | MixedOnly, _ -> Ok count
        | WithVoices, 0 -> Ok 0
        | WithVoices, _ ->
            match Span.create first (int64 count * 1L<sample>) with
            | Error fault -> Error(SpanRefused fault)
            | Ok span ->
                let call = { CallFrom = first; CallOutput = Memory<float32>() }

                match planned engine lent call (Pending.cutWithdrawing span engine.EnginePending |> fun struct (cuts, _) -> cuts) with
                | Error fault -> Error fault
                | Ok ranges when ranges.RangeCount <= Lent.blocksLent lent -> Ok count
                | Ok ranges -> Ok(int ((ranges.RangeFits - first) / 1L<sample>))
