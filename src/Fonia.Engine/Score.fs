namespace Fonia.Engine

open System
open Fonia.Primitives
open Fonia.Patch
open Fonia.Place

/// <summary>
/// A moment or a duration as written: on the clock in samples, or in seconds.
/// </summary>
type ScoreTime =
    | OnClock of samples: int64<sample>
    | InSeconds of seconds: float

/// <summary>
/// A place as written: three plain numbers in metres, narrowed once to single precision as a parameter is, not yet known to be a point.
/// </summary>
/// <remarks>The axes are those of Point: the first to the right, the second up, the third towards the viewer, so that straight ahead is minus the third.</remarks>
type WrittenPlace =
    {
        /// <summary>The metres to the right of the origin.</summary>
        PlaceRight: float32
        /// <summary>The metres above the origin.</summary>
        PlaceUp: float32
        /// <summary>The metres towards the viewer from the origin, so that straight ahead is negative.</summary>
        PlaceTowards: float32
    }

/// <summary>
/// What a written event does: a direct event, a parameter ramp whose length is written, or an event of a place whose point is not yet checked.
/// </summary>
type WrittenEvent<'definition> =
    | Direct of event: Event<'definition>
    | RampOver of instance: InstanceId * parameter: ParameterName * target: float32 * lasting: ScoreTime
    | PlacedStart of definition: DefinitionId * instance: InstanceId * arguments: Map<ParameterName, float32> * place: WrittenPlace
    | PlaceMove of instance: InstanceId * place: WrittenPlace
    | PlaceGlide of instance: InstanceId * place: WrittenPlace * lasting: ScoreTime

/// <summary>
/// An event with the time it is for as written, before conversion and sequencing.
/// </summary>
type Timed<'definition> =
    {
        /// <summary>The moment the event is for, as written.</summary>
        When: ScoreTime
        /// <summary>What happens, as written.</summary>
        What: WrittenEvent<'definition>
    }

/// <summary>
/// Which time of a written event was refused.
/// </summary>
type TimeSlot =
    | EventMoment
    | RampLength

/// <summary>
/// Why a written time cannot be a sample.
/// </summary>
type TimeReason =
    | TimeBelowZero
    | TimeNotANumber
    | TimeTooLarge

/// <summary>
/// Why a written time was refused, with the event it was written on and the number as written.
/// </summary>
type TimeRefusal =
    {
        /// <summary>The zero-based index of the event in the written list.</summary>
        EventPosition: int
        /// <summary>Which time of the event was refused.</summary>
        RefusedSlot: TimeSlot
        /// <summary>The offending time as written.</summary>
        RefusedTime: ScoreTime
        /// <summary>Why the time was refused.</summary>
        RefusalReason: TimeReason
    }

/// <summary>
/// Why a written place is not a point, with the event it was written on.
/// </summary>
type PlaceRefusal =
    {
        /// <summary>The zero-based index of the event in the written list.</summary>
        PlacePosition: int
        /// <summary>The coordinate that is not a number or beyond the range of a point.</summary>
        PlaceFault: PointFault
    }

/// <summary>
/// Why an event names a port wrongly, with the sequence number of the event: found where the score is validated, against the definitions, before anything plays.
/// </summary>
type PortRefusal =
    | PortNotDeclared of sequence: int64 * definition: DefinitionKey * parameter: ParameterName
    | PortUnitDiffers of sequence: int64 * parameter: ParameterName * held: Fonia.Flow.UnitKind * given: Fonia.Flow.UnitKind
    | RevisionNotGiven of sequence: int64 * parameter: ParameterName
    | RevisionNotThatOfInstance of sequence: int64 * parameter: ParameterName * given: Stamp * held: DefinitionKey
    | FlowHasNoPlan of sequence: int64 * parameter: ParameterName * fault: Fonia.Flow.PlanError

/// <summary>
/// Why a written event is not an event: a time that cannot be a sample, a place that is not a point, or a port that the definition does not have or has in another unit.
/// </summary>
type EventRefusal =
    | TimeRefused of time: TimeRefusal
    | PlaceRefused of place: PlaceRefusal
    | PortRefused of port: PortRefusal

/// <summary>
/// A definition as a user writes it: a key, how long its release fades and a patch with parameter ports.
/// </summary>
type WrittenDefinition =
    {
        /// <summary>The identity and version the user gave.</summary>
        WrittenKey: DefinitionKey
        /// <summary>The seconds a release fades over.</summary>
        WrittenRelease: float
        /// <summary>The patch, not compiled.</summary>
        WrittenPatch: Patch
    }

/// <summary>
/// Why written definitions do not make the engine's definitions.
/// </summary>
type DefinitionFault =
    | RenderRefused of key: DefinitionKey * faults: RenderSpecificationError list
    | PatchRefused of key: DefinitionKey * faults: CompileError list
    | ReleaseTimeRefused of key: DefinitionKey * fault: ReleaseRefused
    | KeyWrittenTwice of key: DefinitionKey

/// <summary>
/// Why the late stage of a render to a layout is not made, or refuses a block.
/// </summary>
/// <remarks>None of these arises from the settings the render makes itself for a valid rate; each is a value so that nothing throws.</remarks>
type LateStageFault =
    | ListenerClockRefused of fault: ClockFault
    | ListenerAnchorRefused of fault: AnchorFault
    | ListenerMapRefused of fault: ClockMapFault
    | ListenerHistoryRefused of fault: HistoryFault
    | ListenerTrajectoryRefused of fault: TrajectoryFault
    | DistanceRefused of fault: AttenuationFault
    | HeadModelRefused of fault: HeadFault
    | EarFilterRefused of fault: EarFault
    | HeadRendererNotStarted of fault: StartFault
    | HeadWorkspaceNotMade of fault: WorkspaceFault
    | LoudspeakersRefusedBlock of fault: SpeakerFault
    | HeadphonesRefusedBlock of fault: Fonia.Place.RenderFault

/// <summary>
/// Why a written score is not rendered.
/// </summary>
type RenderFault =
    | DefinitionsNotMade of faults: DefinitionFault list
    | EngineNotMade of refused: EngineRefused
    | BusesNotMade of refused: BusCapacityRefused
    | BuffersNotMade of refused: LentRefused
    | LengthBelowZero of length: int
    | EventsRefused of refusals: EventRefusal list
    | CallFailed of fault: AdvanceFault
    | LateStageFailed of fault: LateStageFault

module Score =

    /// <summary>
    /// Narrows a plain number to a single-precision number.
    /// </summary>
    /// <param name="value">The plain number.</param>
    /// <returns>The nearest single-precision number, becoming an infinity beyond the single-precision range.</returns>
    let private narrow value = float32 (value * 1.0)

    /// <summary>Writes a definition.</summary>
    /// <param name="id">The identity, a plain whole number.</param>
    /// <param name="version">The version, a plain whole number.</param>
    /// <param name="release">The seconds a release fades over; it becomes samples by R5 at the rate the definitions are made at.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The written definition.</returns>
    let definition id version release patch =
        { WrittenKey =
            { DefinitionKey.Id = DefinitionId(int64 id)
              Version = version }
          WrittenRelease = release
          WrittenPatch = patch }

    /// <summary>Writes a definition and hands out its typed ports once, beside it.</summary>
    /// <param name="id">The identity, a plain whole number.</param>
    /// <param name="version">The version, a plain whole number: the revision every port handed out is stamped with.</param>
    /// <param name="release">The seconds a release fades over.</param>
    /// <param name="patch">The patch.</param>
    /// <param name="portsOf">Makes the user's record of ports from the definition's key: each field is a `Port.hertz key "name"`, a `Port.seconds`, or a `Port.dimensionless`.</param>
    /// <returns>The written definition and the record of ports, to be used as `Score.sendFlow lead.Pitch voice Base flow`.</returns>
    /// <remarks>
    /// The record is the user's own plain record of `Port` values. That the patch has each port, in that unit, is checked where the score is validated (`Score.validate`) and where an event is applied, with typed refusals.
    /// </remarks>
    let declare id version release patch portsOf =
        let written = definition id version release patch
        written, portsOf written.WrittenKey

    /// <summary>
    /// A clip at the rate of the engine: the clip itself at its own rate, and converted from any other.
    /// </summary>
    /// <param name="rate">The rate of the engine in hertz.</param>
    /// <param name="clip">The clip.</param>
    /// <returns>The clip to compile.</returns>
    /// <remarks>At equal rates nothing is copied or computed, so the samples are the clip's bit for bit. Two rates with no conversion leave the clip as it is, and `compile` refuses it with both rates.</remarks>
    let private atRate rate clip =
        match Clip.rate clip = rate with
        | true -> clip
        | false ->
            match Fonia.Resample.Plan.make Fonia.Resample.Quality.standard (Clip.rate clip) rate with
            | Ok plan ->
                Array.init (Clip.length clip) (fun index -> Clip.sampleAt (int64 index) clip)
                |> Fonia.Resample.Conversion.whole plan
                |> Clip.ofSamples rate
            | Error _ -> clip

    /// <summary>
    /// Makes one engine definition from a written one, reporting every fault of rendering, compiling and release together.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="written">The written definition.</param>
    /// <returns>The definition, or every fault of the definition.</returns>
    let private makeDefinition rate written =
        let key = written.WrittenKey

        let rendered =
            RenderSpecification.create
                { RenderDraft.Patch = written.WrittenPatch |> Patch.mapClips (atRate rate)
                  RateHertz = rate
                  LengthSamples = 0L
                  Moves = []
                  Budgets = Budgets.defaults
                  EngineVersion = RenderSpecification.engineVersion }
            |> Result.mapError (fun errors -> [ RenderRefused(key, errors) ])
            |> Result.bind (Compile.compile >> Result.mapError (fun errors -> [ PatchRefused(key, errors) ]))

        let released =
            SampleRate.create rate
            |> Result.mapError (fun _ -> [])
            |> Result.bind (fun sampleRate ->
                ReleasePolicy.fadeOutSeconds sampleRate written.WrittenRelease
                |> Result.mapError (fun fault -> [ ReleaseTimeRefused(key, fault) ]))

        match rendered, released with
        | Ok compiled, Ok policy ->
            Ok
                { Named = key
                  Release = policy
                  Compiled = compiled }
        | Error renderFaults, Ok _ -> Error renderFaults
        | Ok _, Error releaseFaults -> Error releaseFaults
        | Error renderFaults, Error releaseFaults -> Error(renderFaults @ releaseFaults)

    /// <summary>Makes the engine's definitions from written ones.</summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="written">The written definitions.</param>
    /// <returns>The definitions, or every fault of every definition.</returns>
    let definitions rate written =
        let made = written |> List.map (makeDefinition rate)

        let faults =
            made
            |> List.collect (function
                | Ok _ -> []
                | Error found -> found)

        let table, repeated =
            made
            |> List.choose (function
                | Ok found -> Some found
                | Error _ -> None)
            |> List.fold
                (fun (table, repeated) found ->
                    match Definitions.register found table with
                    | Ok registered -> registered, repeated
                    | Error(KeyTaken key) -> table, KeyWrittenTwice key :: repeated)
                (Definitions.empty, [])

        match faults @ List.rev repeated with
        | [] -> Ok table
        | all -> Error all

    /// <summary>Starts an instance.</summary>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="arguments">Parameter names with their values.</param>
    /// <returns>The event.</returns>
    let start definition instance arguments =
        StartInstance(
            DefinitionId(int64 definition),
            InstanceId(int64 instance),
            arguments
            |> List.map (fun (name, value) -> ParameterName name, narrow value)
            |> Map.ofList
        )

    /// <summary>Sets a parameter.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="parameter">The name.</param>
    /// <param name="value">The value.</param>
    /// <returns>The event.</returns>
    let set instance parameter value =
        SetParameter(InstanceId(int64 instance), ParameterName parameter, narrow value)

    /// <summary>Ramps a parameter.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="parameter">The name.</param>
    /// <param name="target">The value reached.</param>
    /// <param name="duration">The samples the ramp lasts.</param>
    /// <returns>The event.</returns>
    let ramp instance parameter target duration =
        RampParameter(InstanceId(int64 instance), ParameterName parameter, narrow target, duration)

    /// <summary>Sends a flow to a layer of a typed port of a playing instance.</summary>
    /// <param name="port">The port, declared with its unit for a definition and revision.</param>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="layer">The layer the flow replaces whole: the base, one named modulation, or all of them.</param>
    /// <param name="flow">The flow, which must be in the port's unit: the compiler refuses any other.</param>
    /// <returns>The event, which carries the unit's tag and the definition and revision the port was declared for.</returns>
    let sendFlow port instance layer flow =
        SendFlow(
            InstanceId(int64 instance),
            Port.parameter port,
            layer,
            Fonia.Flow.Flow.expressionIn (Port.unitName port) flow,
            Port.unitKind port,
            Port.stamp port
        )

    /// <summary>Sends a ratio to a named ratio layer of a typed port of a playing instance.</summary>
    /// <param name="port">The port, of any unit.</param>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="name">The name of the ratio layer.</param>
    /// <param name="flow">The ratio, a flow with no unit.</param>
    /// <returns>The event, whose unit tag is none whatever the port's.</returns>
    let sendRatio port instance name flow =
        SendFlow(
            InstanceId(int64 instance),
            Port.parameter port,
            Ratio name,
            Fonia.Flow.Flow.expressionIn Fonia.Flow.UnitName.dimensionless flow,
            Fonia.Flow.NoUnit,
            Port.stamp port
        )

    /// <summary>Takes one named modulation, additive or ratio, away from a typed port of a playing instance.</summary>
    /// <param name="port">The port.</param>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="name">The name of the modulation.</param>
    /// <returns>The event.</returns>
    let removeModulation port instance name =
        RemoveModulation(InstanceId(int64 instance), Port.parameter port, name)

    /// <summary>Releases an instance.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <returns>The event.</returns>
    let release instance = ReleaseInstance(InstanceId(int64 instance))

    /// <summary>Replaces a definition by one of its versions.</summary>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="version">The version that takes its place.</param>
    /// <returns>The event.</returns>
    let replace definition version =
        ReplaceDefinition(
            DefinitionId(int64 definition),
            { DefinitionKey.Id = DefinitionId(int64 definition)
              Version = version }
        )

    /// <summary>Declares a bus: an effect applied to the sum of the instances routed to it.</summary>
    /// <param name="bus">The bus's name, which no other bus has.</param>
    /// <param name="effect">The identity of the definition whose plan has one audio input (made with Synth.busInput) and one output.</param>
    /// <param name="output">Where the bus's output is added: the main mix, or a bus declared before.</param>
    /// <returns>The event.</returns>
    let declareBus bus effect output = DeclareBus(BusName bus, DefinitionId(int64 effect), output)

    /// <summary>Routes an instance to a bus, or back to the main mix.</summary>
    /// <param name="instance">The identity of the instance, which has no place.</param>
    /// <param name="destination">Where its samples are added from now on.</param>
    /// <returns>The event.</returns>
    let routeTo instance destination = RouteInstance(InstanceId(int64 instance), destination)

    /// <summary>Removes a bus after it fades, by its effect's release policy.</summary>
    /// <param name="bus">The bus's name.</param>
    /// <returns>The event.</returns>
    let removeBus bus = RemoveBus(BusName bus)

    /// <summary>Gives an event a time on the clock.</summary>
    /// <param name="time">The sample.</param>
    /// <param name="event">The event.</param>
    /// <returns>The written event at that sample.</returns>
    let at time event = { When = OnClock time; What = Direct event }

    /// <summary>Gives an event a time in seconds from the start.</summary>
    /// <param name="seconds">The moment in seconds from the start.</param>
    /// <param name="event">The event.</param>
    /// <returns>The written event at that moment.</returns>
    let atSecond seconds event = { When = InSeconds seconds; What = Direct event }

    /// <summary>Makes a written ramp whose length is written as a time.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="parameter">The name.</param>
    /// <param name="target">The value reached.</param>
    /// <param name="lasting">The length of the ramp as written.</param>
    /// <returns>The written ramp event.</returns>
    let rampOver instance parameter target lasting =
        RampOver(InstanceId(int64 instance), ParameterName parameter, narrow target, lasting)

    /// <summary>Makes a written place from three plain numbers.</summary>
    /// <param name="place">The metres to the right, up and towards the viewer: straight ahead is a negative third number.</param>
    /// <returns>The place, each number narrowed once to single precision.</returns>
    let private placeOf place =
        let right, up, towards = place

        { PlaceRight = narrow right
          PlaceUp = narrow up
          PlaceTowards = narrow towards }

    /// <summary>Starts an instance at a place in the world.</summary>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="place">Where it is, in metres: to the right, up and towards the viewer, so that straight ahead is a negative third number.</param>
    /// <param name="arguments">Parameter names with their values.</param>
    /// <returns>The written event, whose place is checked where the score is scheduled.</returns>
    let startPlaced definition instance place arguments =
        PlacedStart(
            DefinitionId(int64 definition),
            InstanceId(int64 instance),
            arguments
            |> List.map (fun (name, value) -> ParameterName name, narrow value)
            |> Map.ofList,
            placeOf place
        )

    /// <summary>Moves a placed instance to a place at once: a step the score asks for, not a glide.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="place">Where it goes, in metres: to the right, up and towards the viewer.</param>
    /// <returns>The written event, whose place is checked where the score is scheduled.</returns>
    let moveTo instance place = PlaceMove(InstanceId(int64 instance), placeOf place)

    /// <summary>Glides a placed instance from where it is to a place over a length of time.</summary>
    /// <param name="instance">The identity of the instance.</param>
    /// <param name="place">Where it ends, in metres: to the right, up and towards the viewer.</param>
    /// <param name="lasting">How long the glide lasts, in samples or in seconds.</param>
    /// <returns>The written event, whose place is checked where the score is scheduled.</returns>
    let glideTo instance place lasting = PlaceGlide(InstanceId(int64 instance), placeOf place, lasting)

    /// <summary>Gives a written event, such as a place's, a time on the clock.</summary>
    /// <param name="time">The sample.</param>
    /// <param name="written">The written event.</param>
    /// <returns>The written event at that sample.</returns>
    let writtenAt time written = { When = OnClock time; What = written }

    /// <summary>Gives a written event, such as a place's, a time in seconds from the start.</summary>
    /// <param name="seconds">The moment in seconds from the start.</param>
    /// <param name="written">The written event.</param>
    /// <returns>The written event at that moment.</returns>
    let writtenAtSecond seconds written = { When = InSeconds seconds; What = written }

    /// <summary>Places a written event at a written time.</summary>
    /// <param name="time">The moment as written.</param>
    /// <param name="written">What happens, as written.</param>
    /// <returns>The timed written event.</returns>
    let place time written = { When = time; What = written }

    /// <summary>Names why a written time cannot be a sample.</summary>
    /// <param name="fault">The fault of turning seconds into samples.</param>
    /// <returns>The reason the time is refused.</returns>
    let private reasonOf fault =
        match fault with
        | TimeNotNumber -> TimeNotANumber
        | TimeNegative _ -> TimeBelowZero
        | TimeTooLong _ -> TimeTooLarge

    /// <summary>
    /// Both results of an event's parts, or every refusal of either, the first part's first.
    /// </summary>
    /// <param name="first">The first part.</param>
    /// <param name="second">The second part.</param>
    /// <returns>Both parts, or the refusals of the first followed by those of the second.</returns>
    let private together first second =
        match first, second with
        | Ok one, Ok other -> Ok(one, other)
        | Error refused, Ok _ -> Error refused
        | Ok _, Error refused -> Error refused
        | Error one, Error other -> Error(one @ other)

    /// <summary>Converts written events to samples at a rate, reporting every refused time and place in written order.</summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="timed">The events in the order the user wrote them.</param>
    /// <returns>The scheduled events, or every refusal of every event: a time that cannot be a sample, or a place that is not a point, with its position in the list.</returns>
    let schedule rate timed =
        let timeRefused position slot time reason =
            [ TimeRefused
                  { EventPosition = position
                    RefusedSlot = slot
                    RefusedTime = time
                    RefusalReason = reason } ]

        let momentAt position time =
            match time with
            | OnClock samples ->
                if samples < 0L<sample> then
                    Error(timeRefused position EventMoment time TimeBelowZero)
                else
                    Ok samples
            | InSeconds seconds ->
                Duration.samples rate seconds
                |> Result.mapError (fun fault -> timeRefused position EventMoment time (reasonOf fault))

        let rampLengthAt position time =
            match time with
            | OnClock samples -> Ok samples
            | InSeconds seconds ->
                Duration.samples rate seconds
                |> Result.mapError (fun fault -> timeRefused position RampLength time (reasonOf fault))

        let pointAt position place =
            Point.create (float place.PlaceRight) (float place.PlaceUp) (float place.PlaceTowards)
            |> Result.mapError (fun fault -> [ PlaceRefused { PlacePosition = position; PlaceFault = fault } ])

        let converted =
            timed
            |> List.indexed
            |> List.map (fun (position, each) ->
                let moment = momentAt position each.When

                match each.What with
                | Direct event -> moment |> Result.map (fun at -> at, event)
                | RampOver(instance, parameter, target, lasting) ->
                    together moment (rampLengthAt position lasting)
                    |> Result.map (fun (at, duration) -> at, RampParameter(instance, parameter, target, duration))
                | PlacedStart(definition, instance, arguments, place) ->
                    together moment (pointAt position place)
                    |> Result.map (fun (at, point) -> at, StartPlaced(definition, instance, arguments, point))
                | PlaceMove(instance, place) ->
                    together moment (pointAt position place)
                    |> Result.map (fun (at, point) -> at, SetPlace(instance, point))
                | PlaceGlide(instance, place, lasting) ->
                    together (together moment (rampLengthAt position lasting)) (pointAt position place)
                    |> Result.map (fun ((at, duration), point) -> at, RampPlace(instance, point, duration)))

        let refusals =
            converted
            |> List.collect (function
                | Ok _ -> []
                | Error found -> found)

        match refusals with
        | [] ->
            converted
            |> List.choose (function
                | Ok found -> Some found
                | Error _ -> None)
            |> List.sortBy fst
            |> List.mapi (fun position (at, event) ->
                { At = at
                  Sequence = int64 position + 1L
                  Event = event })
            |> Ok
        | all -> Error all

    /// <summary>
    /// The refusals of one event that names a port, against the definition its instance was started from.
    /// </summary>
    /// <param name="sequence">The event's sequence number.</param>
    /// <param name="key">The definition and revision the port is looked for in.</param>
    /// <param name="definitions">The definitions.</param>
    /// <param name="parameter">The port's name.</param>
    /// <param name="flowCheck">What more is checked when a flow is sent: the unit and the stamp the event carries, and its expression.</param>
    /// <returns>The refusals, none when the definition has the port and the check passes.</returns>
    let private portRefusals sequence key definitions parameter flowCheck =
        let (ParameterName text) = parameter

        match Definitions.find key definitions with
        | None -> []
        | Some found ->
            match Plan.ports found.Compiled |> List.tryFind (fun port -> port.PortName = text) with
            | None -> [ PortNotDeclared(sequence, key, parameter) ]
            | Some port -> flowCheck found.Compiled port

    /// <summary>
    /// The refusals of a flow sent to a port: its stamp, its unit, and whether its expression has a plan.
    /// </summary>
    /// <param name="sequence">The event's sequence number.</param>
    /// <param name="key">The definition and revision of the instance.</param>
    /// <param name="parameter">The port's name.</param>
    /// <param name="layer">The layer the flow is sent to: a ratio's unit is none whatever the port's.</param>
    /// <param name="expression">The flow's expression.</param>
    /// <param name="kind">The unit the flow was written in.</param>
    /// <param name="stamp">The definition and revision the flow was written for.</param>
    /// <param name="plan">The plan of the definition.</param>
    /// <param name="port">The port.</param>
    /// <returns>The refusals in the order stamp, unit, plan.</returns>
    let private flowRefusals sequence key parameter layer expression kind stamp plan port =
        let stamped =
            match stamp with
            | Unstamped -> [ RevisionNotGiven(sequence, parameter) ]
            | Stamped(definition, revision) when definition <> key.Id || revision <> key.Version ->
                [ RevisionNotThatOfInstance(sequence, parameter, stamp, key) ]
            | Stamped _ -> []

        let held =
            match layer with
            | Ratio _ -> Fonia.Flow.UnitKind.NoUnit
            | Base
            | Modulation _
            | AllLayers -> Sounding.portUnit plan port

        let united =
            match held = kind with
            | true -> []
            | false -> [ PortUnitDiffers(sequence, parameter, held, kind) ]

        let planned =
            Fonia.Flow.Plan.compile (Plan.rate plan) (Fonia.Flow.Expressions.filled (Fonia.Flow.Number.ofFloat 0.0) expression)
            |> function
                | Ok _ -> []
                | Error fault -> [ FlowHasNoPlan(sequence, parameter, fault) ]

        stamped @ united @ planned

    /// <summary>
    /// Every refusal of the ports the scheduled events name, found in the order of the events: the instance's definition is the revision current when it was started, and a replace changes what later starts take.
    /// </summary>
    /// <param name="watched">Which events have their refusals reported; every event is followed, so that the instances and the revisions are known.</param>
    /// <param name="engine">The engine the score will play on.</param>
    /// <param name="scheduled">The scheduled events, in the order they will be applied.</param>
    /// <returns>The refusals of a start with an argument, a set, a ramp or a flow that names a port its definition has not (or has in another unit, or a flow with no plan or no matching stamp). An event for an instance or a definition the score does not start is left to the engine, which refuses it in the journal.</returns>
    let private validateWatching watched engine scheduled =
        let definitions = engine.EngineDefinitions

        let step (current, instances, found) event =
            let sequence = event.Sequence

            let reported refusals =
                match watched event.Event with
                | true -> refusals
                | false -> []

            let startOf definition identity arguments =
                match Map.tryFind definition current with
                | None -> current, instances, found
                | Some key ->
                    let refusals =
                        arguments
                        |> Map.toList
                        |> List.collect (fun (parameter, _) -> portRefusals sequence key definitions parameter (fun _ _ -> []))

                    current, Map.add identity key instances, found @ reported refusals

            let namedOn identity parameter flowCheck =
                match Map.tryFind identity instances with
                | None -> current, instances, found
                | Some key -> current, instances, found @ reported (portRefusals sequence key definitions parameter (flowCheck key))

            match event.Event with
            | StartInstance(definition, identity, arguments) -> startOf definition identity arguments
            | StartPlaced(definition, identity, arguments, _) -> startOf definition identity arguments
            | SetParameter(identity, parameter, _) -> namedOn identity parameter (fun _ _ _ -> [])
            | RampParameter(identity, parameter, _, _) -> namedOn identity parameter (fun _ _ _ -> [])
            | SendFlow(identity, parameter, layer, expression, kind, stamp) ->
                namedOn identity parameter (fun key plan port -> flowRefusals sequence key parameter layer expression kind stamp plan port)
            | ReplaceDefinition(definition, key) ->
                match Definitions.find key definitions with
                | Some _ -> Map.add definition key current, instances, found
                | None -> current, instances, found
            | ReleaseInstance _
            | DeclareBus _
            | RouteInstance _
            | RemoveBus _
            | SetPlace _
            | RampPlace _
            | WithdrawPending _
            | SetLevel _
            | RampLevel _ -> current, instances, found
            | RemoveModulation(identity, parameter, _) -> namedOn identity parameter (fun _ _ _ -> [])

        let initial = engine.EngineStanding.StandingCurrent, Map.empty, []
        let _, _, refusals = scheduled |> List.fold step initial
        refusals |> List.map PortRefused

    /// <summary>
    /// Every refusal of the ports the scheduled events name, of every kind of event that names one.
    /// </summary>
    /// <param name="engine">The engine the score will play on.</param>
    /// <param name="scheduled">The scheduled events, in the order they will be applied.</param>
    /// <returns>The refusals: a start, a set, a ramp or a flow that names a port its definition has not, a flow in another unit than the port's, with no revision or the wrong one, or with no plan.</returns>
    /// <remarks>
    /// A caller who wants a mistyped name found before anything plays calls this. `render` does not, because the stored score of refusals holds deliberate refusals of unknown parameters in its journal: it validates only the flows it is given.
    /// </remarks>
    let validate engine scheduled = validateWatching (fun _ -> true) engine scheduled

    /// <summary>Converts written events to samples at the engine's rate and validates the flows they send against its definitions.</summary>
    /// <param name="engine">The engine the score will play on.</param>
    /// <param name="timed">The events in the order the user wrote them.</param>
    /// <returns>The scheduled events, or every refusal: times and places first, and when those pass, the flows.</returns>
    let scheduleChecked engine timed =
        schedule engine.EngineRate timed
        |> Result.bind (fun scheduled ->
            let watched event =
                match event with
                | SendFlow _ -> true
                | StartInstance _
                | StartPlaced _
                | SetParameter _
                | RampParameter _
                | ReleaseInstance _
                | ReplaceDefinition _
                | DeclareBus _
                | RouteInstance _
                | RemoveBus _
                | RemoveModulation _
                | SetPlace _
                | RampPlace _
                | WithdrawPending _
                | SetLevel _
                | RampLevel _ -> false

            match validateWatching watched engine scheduled with
            | [] -> Ok scheduled
            | refusals -> Error refusals)

    /// <summary>
    /// The lengths of the calls that render a number of samples: full calls of the given length, then the remainder when it is not zero.
    /// </summary>
    /// <param name="callLength">The samples of each full call, at least one.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The lengths of the calls, in order.</returns>
    let private callLengths callLength length =
        let full = List.replicate (length / callLength) callLength
        let remainder = length % callLength

        if remainder = 0 then full else List.append full [ remainder ]

    /// <summary>
    /// The events a render refused, with the typed reason of each.
    /// </summary>
    /// <param name="journal">The journal `render` returned.</param>
    /// <returns>The refused events as scheduled (their sample, sequence number and content) and the reason of each, in the order they were applied.</returns>
    /// <remarks>
    /// `render` keeps rendering the events it can: an event for a parameter that does not exist, an out-of-range value or a flow of the wrong unit is recorded in the journal and the sound goes on without it. A caller who wants to know looks at this.
    /// </remarks>
    let refusals journal = Journal.refusals journal

    /// <summary>
    /// Renders a written score offline on the engine a function makes from the compiled definitions.
    /// </summary>
    /// <param name="engineOf">Makes the engine from the compiled definitions, or the fault.</param>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="callLength">The samples of each call of advance, at least one.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The written events, in any order, times as written.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The samples and the journal, or the fault.</returns>
    let private renderOn engineOf rate callLength written events length =

        match length < 0 with
        | true -> Error(LengthBelowZero length)
        | false ->
            definitions rate written
            |> Result.mapError DefinitionsNotMade
            |> Result.bind (fun made -> engineOf made)
            |> Result.bind (fun engine ->
                Lent.make callLength 1 engine
                |> Result.mapError BuffersNotMade
                |> Result.bind (fun lent ->
                    scheduleChecked engine events
                    |> Result.mapError EventsRefused
                    |> Result.bind (fun scheduled ->
                        let entered = Engine.enter scheduled engine
                        let output = Array.zeroCreate<float32> length

                        let advanceOne (running, offset, journal) count =
                            Advance.advance lent count (System.Memory<float32>(output, offset, count)) running
                            |> Result.mapError CallFailed
                            |> Result.map (fun (moved, recorded) -> moved, offset + count, Journal.join journal recorded)

                        callLengths callLength length
                        |> List.fold (fun state count -> state |> Result.bind (fun running -> advanceOne running count)) (Ok(entered, 0, Journal.empty))
                        |> Result.map (fun (_, _, journal) -> output, journal))))

    /// <summary>
    /// Renders a written score offline.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the rate by R5 into at least one sample.</param>
    /// <param name="callLength">The samples of each call of advance, at least one; the last call is shorter when the length is no multiple of it.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The written events, in any order, times as written.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The samples and the journal, or the fault, every refused time reported together.</returns>
    /// <remarks>
    /// A refused event does not stop the render: it is in the journal with its reason, and the caller should look at `Score.refusals` of the journal. Any length of call gives the same samples and the same journal: the engine is moved by calls, and a call's cuts do not change what is heard. Offline only; a caller who plays live uses definitions, Engine.create, Engine.enter, Lent.make and Advance.advance itself. Every fault is a value of RenderFault. The output buffer is allocated once and filled by the calls at the platform's edge; it never escapes before the fold ends and nothing else holds it.
    /// </remarks>
    let render rate voices stealFade callLength written events length =
        renderOn (Engine.create rate voices stealFade >> Result.mapError EngineNotMade) rate callLength written events length

    /// <summary>
    /// Renders a written score offline, with room for buses.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="buses">How many buses may exist at once, zero or more.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the rate by R5 into at least one sample.</param>
    /// <param name="callLength">The samples of each call of advance, at least one; the last call is shorter when the length is no multiple of it.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The written events, in any order, times as written; they may declare buses, route instances and remove buses.</param>
    /// <param name="length">The samples to render, zero or more.</param>
    /// <returns>The samples and the journal, or the fault; a bus capacity that the engine refuses is a fault of the engine.</returns>
    /// <remarks>It is `render` on an engine made with `Engine.withBusCapacity`: with no bus declared by the events it gives the samples and the journal of `render`.</remarks>
    let renderWithBuses rate voices buses stealFade callLength written events length =
        renderOn
            (fun made ->
                Engine.create rate voices stealFade made
                |> Result.mapError EngineNotMade
                |> Result.bind (Engine.withBusCapacity buses >> Result.mapError BusesNotMade))
            rate
            callLength
            written
            events
            length


    let listenerAtOrigin = Pose.upright (Point.saturated 0.0 0.0 0.0)

    /// <summary>
    /// A listener who does not move, as the map from a clock of the sample rate and the history of one pose.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="listener">The pose the listener keeps for the whole score.</param>
    /// <returns>The map and the history, or the fault.</returns>
    let private listening rate listener =
        TrackerClock.create "samples" (int64 rate)
        |> Result.mapError ListenerClockRefused
        |> Result.bind (fun clock ->
            match ClockAnchor.create 0L 0L, ClockAnchor.create (int64 rate) (int64 rate) with
            | Ok first, Ok second ->
                ClockMap.fromAnchors clock MapSpan.standard [ first; second ]
                |> Result.mapError ListenerMapRefused
                |> Result.bind (fun map ->
                    PoseHistory.create
                        clock
                        [ { SamplePose = listener
                            SampleClock = clock
                            SampleTicks = 0L
                            SampleKind = Measured
                            SampleLinear = None
                            SampleAngular = None } ]
                    |> Result.mapError ListenerHistoryRefused
                    |> Result.map (fun history -> map, history))
            | Error fault, _ -> Error(ListenerAnchorRefused fault)
            | _, Error fault -> Error(ListenerAnchorRefused fault))

    /// <summary>
    /// What turns the published voices into frames: loudspeakers, or two ears with the states they take turns in.
    /// </summary>
    [<NoEquality; NoComparison>]
    type private Late =
        | Speakers of state: SpeakerState * frames: float32[] * channels: int
        | Ears of before: HeadStateStore * after: HeadStateStore * workspace: HeadWorkspace * left: float32[] * right: float32[]

    /// <summary>
    /// Makes the late stage for a layout, with the settings the render takes: the inverse distance gain of reference one metre and rolloff one, the default head with a far ear at half gain at ninety degrees.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="callLength">The most frames of a block.</param>
    /// <param name="length">The frames of the whole render.</param>
    /// <param name="slots">The slots of the engine's voice table.</param>
    /// <param name="layout">The layout.</param>
    /// <returns>The late stage before any block, or the fault.</returns>
    let private lateFor rate callLength length slots layout =
        InverseAttenuation.create 1.0f<metre> 1.0f
        |> Result.mapError DistanceRefused
        |> Result.bind (fun inverse ->
            match layout with
            | Loudspeakers arrangement ->
                Ok(Speakers(SpeakerRenderer.start (InverseModel inverse) arrangement, Array.zeroCreate<float32> (length * Layout.channelCount layout), Layout.channelCount layout))
            | Headphones ->
                HeadModel.create (HeadModel.defaultRadius ()) (HeadModel.defaultSpeedOfSound ()) (float rate)
                |> Result.mapError HeadModelRefused
                |> Result.bind (fun head ->
                    EarFilter.headShadow 0.5f
                    |> Result.mapError EarFilterRefused
                    |> Result.bind (fun ears ->
                        HeadRenderer.start
                            { SettingHead = head
                              SettingEars = ears
                              SettingAttenuation = InverseModel inverse
                              SettingSlew = HeadRenderer.defaultSlew () }
                            slots
                        |> Result.mapError HeadRendererNotStarted
                        |> Result.bind (fun state ->
                            let before = HeadStateStore.ofState state

                            HeadRenderer.workspaceFor before callLength
                            |> Result.mapError HeadWorkspaceNotMade
                            |> Result.map (fun workspace ->
                                Ears(before, HeadStateStore.spare before, workspace, Array.zeroCreate<float32> length, Array.zeroCreate<float32> length))))))

    /// <summary>
    /// Turns one published block into frames in the late stage's output.
    /// </summary>
    /// <param name="late">The late stage before the block.</param>
    /// <param name="store">The store the engine published the block to.</param>
    /// <param name="trajectory">The listener's trajectory over the block.</param>
    /// <param name="first">The first frame of the block, counted from the start of the render.</param>
    /// <param name="frames">The frames of the block.</param>
    /// <returns>The late stage after the block, or the fault.</returns>
    let private lateBlock late store trajectory first frames =
        match late with
        | Speakers(state, output, channels) ->
            match SpeakerRenderer.renderStore state store trajectory (Span<float32>(output, first * channels, frames * channels)) with
            | Rendered next -> Ok(Speakers(next, output, channels))
            | Refused fault -> Error(LoudspeakersRefusedBlock fault)
        | Ears(before, after, workspace, left, right) ->
            match HeadRenderer.renderStore before after store trajectory workspace (Span<float32>(left, first, frames)) (Span<float32>(right, first, frames)) with
            | Ok() -> Ok(Ears(after, before, workspace, left, right))
            | Error fault -> Error(HeadphonesRefusedBlock fault)

    /// <summary>
    /// The interleaved frames the late stage has written.
    /// </summary>
    /// <param name="late">The late stage after the last block.</param>
    /// <returns>The frames, one value for each channel of each frame.</returns>
    let private framesOf late =
        match late with
        | Speakers(_, output, _) -> output
        | Ears(_, _, _, left, right) -> Array.init (2 * Array.length left) (fun index -> if index % 2 = 0 then Array.item (index / 2) left else Array.item (index / 2) right)

    /// <summary>
    /// Goes through a render a block at a time: asks how many frames the lent store holds, advances the engine by them and turns what it published into frames.
    /// </summary>
    /// <param name="lent">The buffers, with one store.</param>
    /// <param name="callLength">The most frames a call asks for.</param>
    /// <param name="length">The frames of the whole render.</param>
    /// <param name="map">The listener's clock map.</param>
    /// <param name="history">The listener's history.</param>
    /// <param name="bed">The output of the calls, which the late stage does not read: the bed travels in the store.</param>
    /// <param name="engine">The engine before the next call.</param>
    /// <param name="late">The late stage before the next block.</param>
    /// <param name="journal">What the engine has recorded.</param>
    /// <returns>The frames and the journal, or the fault.</returns>
    [<TailCall>]
    let rec private walk lent callLength length map history bed engine late journal =
        let first = int (Engine.clock engine / 1L<sample>)

        match first >= length with
        | true -> Ok(framesOf late, journal)
        | false ->
            match Advance.framesWithin lent engine (min callLength (length - first)) with
            | Error fault -> Error(CallFailed fault)
            | Ok frames ->
                match Advance.advance lent frames (Memory<float32>(bed, 0, frames)) engine, Lent.storeAt 0 lent with
                | Error fault, _ -> Error(CallFailed fault)
                | Ok _, ValueNone -> Error(CallFailed(BlocksBeyondLent(1, Lent.blocksLent lent)))
                | Ok(moved, recorded), ValueSome store ->
                    match Trajectory.over Horizon.standard map history (int64 first) (int64 frames) with
                    | Error fault -> Error(LateStageFailed(ListenerTrajectoryRefused fault))
                    | Ok trajectory ->
                        match lateBlock late store trajectory first frames with
                        | Error fault -> Error(LateStageFailed fault)
                        | Ok next -> walk lent callLength length map history bed moved next (Journal.join journal recorded)

    /// <summary>
    /// Renders a written score offline to the channels of a layout.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the rate by R5 into at least one sample.</param>
    /// <param name="callLength">The most samples of each call of the engine, at least one.</param>
    /// <param name="written">The written definitions.</param>
    /// <param name="events">The written events, in any order, times as written, places as plain numbers in metres.</param>
    /// <param name="length">The frames to render, zero or more.</param>
    /// <param name="layout">The layout: loudspeakers of any arrangement in one plane, or headphones.</param>
    /// <param name="listener">The listener: for loudspeakers only the position is read, the listening point; for headphones the whole pose, which does not change during the score.</param>
    /// <returns>The frames, one value for each channel of the layout of each frame, interleaved in the layout's channel order; and the journal; or the fault, every refused time and place reported together.</returns>
    /// <remarks>
    /// The engine delivers voices: what has a place is published dry with the motion of its source, one block for each range of a call, and the late stage places it on the layout, by vector-base panning with the inverse distance gain (reference one metre, rolloff one) for loudspeakers, by the head renderer (default head, far ear at half gain at ninety degrees) for headphones; what has no place is the bed, a source straight ahead with no loss by distance (rule S39). A listener who moves, or a head tracked live, is the player's and not this function's. Any length of call gives the same frames and the same journal, bit for bit; the journal is the engine's and does not depend on the layout. Offline only; the frames are filled by the renderers into arrays the function allocates once.
    /// </remarks>
    let renderOnLayout rate voices stealFade callLength written events length layout listener =
        match length < 0 with
        | true -> Error(LengthBelowZero length)
        | false ->
            definitions rate written
            |> Result.mapError DefinitionsNotMade
            |> Result.bind (fun made -> Engine.createDelivering WithVoices rate voices stealFade made |> Result.mapError EngineNotMade)
            |> Result.bind (fun engine ->
                Lent.make callLength 1 engine
                |> Result.mapError BuffersNotMade
                |> Result.bind (fun lent ->
                    scheduleChecked engine events
                    |> Result.mapError EventsRefused
                    |> Result.bind (fun scheduled ->
                        listening rate listener
                        |> Result.mapError LateStageFailed
                        |> Result.bind (fun (map, history) ->
                            lateFor rate callLength length (VoiceTable.slotCount (Engine.table engine)) layout
                            |> Result.mapError LateStageFailed
                            |> Result.bind (fun late ->
                                walk lent callLength length map history (Array.zeroCreate<float32> callLength) (Engine.enter scheduled engine) late Journal.empty)))))
