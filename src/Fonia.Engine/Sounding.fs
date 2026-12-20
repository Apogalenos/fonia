namespace Fonia.Engine

open System
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Place

/// <summary>
/// Why a flow has no source at the event it was sent at.
/// </summary>
type FlowFault =
    | NoPlan of fault: Fonia.Flow.PlanError
    | RiseNotFinite of target: float * current: float32

/// <summary>
/// Why a start or a change of one instance is refused, with the facts.
/// </summary>
/// <remarks>
/// A refusal changes nothing: the sounding part it was meant for is as it was.
/// </remarks>
type SoundingRefusal =
    | UnknownParameter of parameter: ParameterName
    | NotDrivable of parameter: ParameterName
    | ValueNotAllowed of parameter: ParameterName * value: float32
    | LineRefused of parameter: ParameterName * fault: RampError
    | FadeRefused of fault: RampError
    | WrongUnit of parameter: ParameterName * held: Fonia.Flow.UnitKind * given: Fonia.Flow.UnitKind
    | FlowRefused of parameter: ParameterName * fault: FlowFault
    | LayerKindDiffers of parameter: ParameterName * name: LayerName
    | UnknownLayer of parameter: ParameterName * name: LayerName
    | StateRefused of fault: StateFault
    | LevelNotAllowed of value: float32
    | LevelRefused of fault: RampError
    | NoPlace
    | PlaceGlideRefused of fault: RampFault

/// <summary>
/// Why a stretch is not rendered.
/// </summary>
/// <remarks>
/// Every case is found before anything is written to a block the caller lent.
/// </remarks>
type StretchFault =
    | StepFailed of fault: StepFault
    | ClockDisagrees of given: int64<sample> * held: int64<sample>
    | LevelBlockTooShort of needed: int * held: int

/// <summary>
/// What one instance sounds with: the plan it started on, its state, the source of each of the plan's ports and the source of its level.
/// </summary>
/// <remarks>
/// The sources are in the order of `Plan.ports`. The level is its own type (`VoiceGain`): held at one while the instance sounds, a line to zero while it releases or is stolen (ADR-0015 rule 9). The representation is private: the one maker `Sounding.start` keeps one source for each port and a state made from the plan.
/// </remarks>
[<NoEquality; NoComparison>]
type Sounding =
    private
        {
            /// The plan the instance started on.
            Plan: Plan
            /// The state of the plan after the last sample rendered.
            State: State
            /// The source of each port, in the order of the plan's ports.
            Sources: ParameterSource list
            /// The gain of the instance as a whole.
            Level: VoiceGain
            /// Where the instance's source is in the world, as one ramp on the absolute sample clock; nothing when it belongs to the bed.
            PlaceRamp: SourceRamp option
        }

module Sounding =

    /// <summary>
    /// Whether a port admits a value on a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="port">The port.</param>
    /// <param name="value">The value.</param>
    /// <returns>True when the value lies in the closed range of the port's role at the plan's rate.</returns>
    let private portAdmits plan port value = Ports.admits (Plan.rate plan) port value

    /// <summary>
    /// Makes the sounding part of an instance.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="arguments">The value of each port that is named; a port not named takes its default.</param>
    /// <returns>The sounding part, with a constant source for each port, or every refusal in the order of the names.</returns>
    let start plan arguments =
        let ports = Plan.ports plan

        let refusalOf (name, value) =
            let (ParameterName text) = name

            match ports |> List.tryFind (fun port -> port.PortName = text) with
            | None -> Some(UnknownParameter name)
            | Some port when port.PortRole = AudioInput -> Some(NotDrivable name)
            | Some port when portAdmits plan port value -> None
            | Some _ -> Some(ValueNotAllowed(name, value))

        let refusals = arguments |> Map.toList |> List.choose refusalOf

        match refusals with
        | _ :: _ -> Error refusals
        | [] ->
            match State.initial plan with
            | Error fault -> Error [ StateRefused fault ]
            | Ok state ->
                let sourceOf port =
                    let value =
                        match arguments |> Map.tryFind (ParameterName port.PortName) with
                        | Some held -> held
                        | None -> port.PortDefault

                    ParameterSource.Constant value

                Ok
                    { Plan = plan
                      State = state
                      Sources = ports |> List.map sourceOf
                      Level = Unfaded 1.0f
                      PlaceRamp = None }

    /// <summary>
    /// The plan of a sounding part.
    /// </summary>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The plan.</returns>
    let plan sounding = sounding.Plan

    /// <summary>
    /// The state of a sounding part.
    /// </summary>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The state after the last sample rendered; its clock is the instance's clock.</returns>
    let state sounding = sounding.State

    /// <summary>
    /// The source of each port.
    /// </summary>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The sources in the order of the plan's ports.</returns>
    let sources sounding = sounding.Sources

    /// <summary>
    /// The gain of the instance as a whole.
    /// </summary>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The gain: held at one, or fading to zero.</returns>
    let level sounding = sounding.Level

    /// <summary>
    /// A gain at a clock of the instance.
    /// </summary>
    /// <param name="gain">The gain.</param>
    /// <param name="clock">The instance's clock.</param>
    /// <returns>The value of the gain there.</returns>
    let levelAt gain clock = VoiceGain.valueAt gain clock

    /// <summary>
    /// The place of a sounding part.
    /// </summary>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The ramp of its source, or nothing when the instance was started with no place and belongs to the bed.</returns>
    let place sounding = sounding.PlaceRamp

    /// <summary>
    /// Gives a sounding part the point its source starts at.
    /// </summary>
    /// <param name="point">The point, held until an event moves it.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The sounding part with its place.</returns>
    let placeAtStart point sounding =
        { sounding with PlaceRamp = Some(SourceRamp.held point) }

    /// <summary>
    /// Sets the place of a sounding part to a point from a sample on.
    /// </summary>
    /// <param name="point">The point.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The sounding part with its source held at the point, or the refusal when it has no place to move.</returns>
    let setPlace point sounding =
        match sounding.PlaceRamp with
        | None -> Error NoPlace
        | Some _ -> Ok { sounding with PlaceRamp = Some(SourceRamp.held point) }

    /// <summary>
    /// Moves the place of a sounding part from where it is at a sample to a point after a duration.
    /// </summary>
    /// <param name="at">The sample of the event on the absolute clock: the glide leaves the place the source has there.</param>
    /// <param name="duration">The samples the glide lasts; zero is a jump at the sample, below zero is refused.</param>
    /// <param name="point">The point the glide ends at.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The sounding part with a ramp from the old position at the sample to the point, in double and never narrowed (ADR-0001 rule 14a), or the refusal: no place to move, or a duration below zero.</returns>
    let glidePlace at duration point sounding =
        match sounding.PlaceRamp, duration with
        | None, _ -> Error NoPlace
        | Some _, 0L<sample> -> Ok { sounding with PlaceRamp = Some(SourceRamp.held point) }
        | Some old, _ ->
            let struct (x, y, z) = SourceRamp.positionAt old (at / 1L<sample>)

            SourceRamp.between (at / 1L<sample>) ((at + duration) / 1L<sample>) (Point.saturated x y z) point
            |> Result.mapError PlaceGlideRefused
            |> Result.map (fun glide -> { sounding with PlaceRamp = Some glide })

    /// <summary>
    /// Retargets the source of one port from its value at a clock of the instance to a target after a duration.
    /// </summary>
    /// <param name="parameter">The port's name.</param>
    /// <param name="target">The value the line ends at.</param>
    /// <param name="clock">The instance's clock of the change.</param>
    /// <param name="duration">The samples the line lasts.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let private retargetPort parameter target clock duration sounding =
        let (ParameterName text) = parameter
        let ports = Plan.ports sounding.Plan

        match ports |> List.indexed |> List.tryFind (fun (_, port) -> port.PortName = text) with
        | None -> Error(UnknownParameter parameter)
        | Some(_, port) when port.PortRole = AudioInput -> Error(NotDrivable parameter)
        | Some(position, port) ->
            match portAdmits sounding.Plan port target with
            | false -> Error(ValueNotAllowed(parameter, target))
            | true ->
                match ParameterSource.retarget (List.item position sounding.Sources) clock target duration with
                | Error fault -> Error(LineRefused(parameter, fault))
                | Ok source -> Ok { sounding with Sources = List.updateAt position source sounding.Sources }

    /// <summary>
    /// Sets a port to a value from a clock of the instance on.
    /// </summary>
    /// <param name="parameter">The port's name.</param>
    /// <param name="value">The value.</param>
    /// <param name="clock">The instance's clock of the change: the engine's sample minus the start sample.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let set parameter value clock sounding = retargetPort parameter value clock 0L<sample> sounding

    /// <summary>
    /// Ramps a port from its value at a clock of the instance to a target after a duration.
    /// </summary>
    /// <param name="parameter">The port's name.</param>
    /// <param name="target">The value the line ends at.</param>
    /// <param name="clock">The instance's clock of the change.</param>
    /// <param name="duration">The samples the line lasts.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let ramp parameter target clock duration sounding = retargetPort parameter target clock duration sounding

    /// <summary>
    /// The unit a port's role is measured in, as a flow's unit as data.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="port">The port.</param>
    /// <returns>Hertz for a frequency; no unit for every other role (a gain, a ratio, an index, a count of steps, octaves).</returns>
    let portUnit plan port =
        match (Parameter.specification (Plan.rate plan) port.PortRole).Unit with
        | ParameterUnit.Hertz -> Fonia.Flow.UnitKind.InHertz
        | ParameterUnit.LinearGain
        | ParameterUnit.Unitless
        | ParameterUnit.ModulationRatio
        | ParameterUnit.TurnsPerUnit
        | ParameterUnit.Octaves
        | ParameterUnit.PhaseSteps -> Fonia.Flow.UnitKind.NoUnit

    /// <summary>
    /// The first value, if any, at which the form of a flow is not proven to stay inside what its layer may take.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="port">The port.</param>
    /// <param name="layer">The layer the flow replaces.</param>
    /// <param name="expression">The flow's expression with no move from now.</param>
    /// <returns>Nothing when the flow's proven bounds, from its form, lie inside the port's range (a modulation: when they are finite); the least or the greatest bound that does not, or a not-a-number when nothing is proven.</returns>
    /// <remarks>
    /// What is checked is what the form proves: a move between its ends, a sine within its amplitude, the interval arithmetic of the rest, as the sketch's last line says. A base or a whole replacement must lie in the range of the port's role, as the value of a `set` or a `ramp` does; a modulation is a difference added to the base, so only that it is proven finite is asked. The sum of the layers is not checked, and a later `set` or `ramp` is checked alone.
    /// </remarks>
    let private flowUnadmitted plan port layer expression =
        match Fonia.Flow.Expressions.proven expression with
        | None -> Some Single.NaN
        | Some(low, high) ->
            match layer with
            | Modulation _
            | Ratio _ -> None
            | Base
            | AllLayers -> [ float32 low; float32 high ] |> List.tryFind (fun value -> not (portAdmits plan port value))

    /// <summary>
    /// Sends a flow to a layer of a port, from a clock of the instance on.
    /// </summary>
    /// <param name="parameter">The port's name.</param>
    /// <param name="layer">The layer the flow replaces whole: the base, one named additive modulation, one named ratio modulation, or all of them.</param>
    /// <param name="expression">The flow's expression, which may hold moves from where the parameter is now.</param>
    /// <param name="kind">The unit the flow was written in.</param>
    /// <param name="clock">The instance's clock of the event: the engine's sample minus the start sample.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part and the expression that was planned, every move from now filled once with the value of the layer replaced at the clock (from the sum of all when all is replaced); or the refusal.</returns>
    /// <remarks>
    /// The filled expression is what the journal carries: replaying it gives the same bits whatever the parameter does then. The refusals are, in this order: an unknown port, a unit that is not the port's (a ratio's is none whatever the port), a name that is the other kind's (S68), a move from now whose rise from the value of the layer is not finite in single precision, an expression with no plan, and a base or whole replacement whose proven bounds leave the port's range (`flowUnadmitted`).
    /// </remarks>
    let sendFlow parameter layer expression kind clock sounding =
        let (ParameterName text) = parameter
        let ports = Plan.ports sounding.Plan

        match ports |> List.indexed |> List.tryFind (fun (_, port) -> port.PortName = text) with
        | None -> Error(UnknownParameter parameter)
        | Some(_, port) when port.PortRole = AudioInput -> Error(NotDrivable parameter)
        | Some(position, port) ->
            let held =
                match layer with
                | Ratio _ -> Fonia.Flow.UnitKind.NoUnit
                | Base
                | Modulation _
                | AllLayers -> portUnit sounding.Plan port

            let source = List.item position sounding.Sources

            match held = kind, ParameterSource.clashingName layer source with
            | false, _ -> Error(WrongUnit(parameter, held, kind))
            | true, Some name -> Error(LayerKindDiffers(parameter, name))
            | true, None ->
                let current = ParameterSource.layerValueAt layer source clock

                let reach =
                    Fonia.Flow.Expressions.fromNowTargets expression
                    |> List.tryFind (fun (Fonia.Flow.Number.Number target) -> not (Single.IsFinite(float32 target - current)))

                match reach with
                | Some(Fonia.Flow.Number.Number target) -> Error(FlowRefused(parameter, RiseNotFinite(target, current)))
                | None ->
                    let filled =
                        match Fonia.Flow.Expressions.hasFromNow expression with
                        | false -> expression
                        | true -> Fonia.Flow.Expressions.filled (Fonia.Flow.Number.ofFloat (float current)) expression

                    match Fonia.Flow.Plan.compile (Plan.rate sounding.Plan) filled with
                    | Error fault -> Error(FlowRefused(parameter, NoPlan fault))
                    | Ok compiled ->
                        match flowUnadmitted sounding.Plan port layer filled with
                        | Some value -> Error(ValueNotAllowed(parameter, value))
                        | None ->
                            let flow = { FlowPlan = compiled; FlowStart = clock }
                            match ParameterSource.replaced layer flow source with
                            | Ok replaced -> Ok({ sounding with Sources = List.updateAt position replaced sounding.Sources }, filled)
                            | Error(KindDiffers name) -> Error(LayerKindDiffers(parameter, name))

    /// <summary>
    /// Takes one named modulation, additive or ratio, away from a port.
    /// </summary>
    /// <param name="parameter">The port's name.</param>
    /// <param name="name">The modulation's name.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let removeModulation parameter name sounding =
        let (ParameterName text) = parameter

        match Plan.ports sounding.Plan |> List.indexed |> List.tryFind (fun (_, port) -> port.PortName = text) with
        | None -> Error(UnknownParameter parameter)
        | Some(_, port) when port.PortRole = AudioInput -> Error(NotDrivable parameter)
        | Some(position, _) ->
            match ParameterSource.withoutModulation name (List.item position sounding.Sources) with
            | None -> Error(UnknownLayer(parameter, name))
            | Some without -> Ok { sounding with Sources = List.updateAt position without sounding.Sources }

    /// <summary>
    /// Holds the caller's level at a value from now: the second factor of the gain, beside the fade the engine owns.
    /// </summary>
    /// <param name="wanted">The level, finite and not below zero.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or that the level is not allowed.</returns>
    /// <remarks>A level of one with no fade running gives back exactly the sounding part of an instance that never had one, so it costs nothing.</remarks>
    let setLevel wanted sounding =
        match Single.IsFinite wanted && wanted >= 0.0f with
        | false -> Error(LevelNotAllowed wanted)
        | true ->
            let held = level sounding
            Ok { sounding with Level = VoiceGain.setTrim wanted held }

    /// <summary>
    /// Moves the caller's level on a line from the value it has at a clock of the instance to a value after a duration.
    /// </summary>
    /// <param name="wanted">The level reached, finite and not below zero.</param>
    /// <param name="clock">The instance's clock of the change.</param>
    /// <param name="duration">The samples the line lasts; zero is a jump.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let rampLevel wanted clock duration sounding =
        match Single.IsFinite wanted && wanted >= 0.0f with
        | false -> Error(LevelNotAllowed wanted)
        | true ->
            let held = level sounding

            VoiceGain.glideTrim held clock duration wanted
            |> Result.mapError LevelRefused
            |> Result.map (fun gain -> { sounding with Level = gain })

    /// <summary>
    /// Starts the fade of the level: a line from its value at a clock of the instance to zero after a duration.
    /// </summary>
    /// <param name="clock">The instance's clock of the change.</param>
    /// <param name="duration">The samples the fade lasts.</param>
    /// <param name="sounding">The sounding part.</param>
    /// <returns>The new sounding part, or the refusal.</returns>
    let fade clock duration sounding =
        match VoiceGain.fadeOut (level sounding) clock duration with
        | Error fault -> Error(FadeRefused fault)
        | Ok source -> Ok { sounding with Level = source }

    /// <summary>
    /// Fills the stretch of each port from its source.
    /// </summary>
    /// <param name="fed">The number of a port the caller has written the stretch of, which is not filled; below zero when there is none.</param>
    /// <param name="sources">The sources, in the order of the plan's ports.</param>
    /// <param name="position">The port's number in the plan's canonical order.</param>
    /// <param name="length">The samples to fill for each port.</param>
    /// <param name="clock">The instance's clock of the first sample.</param>
    /// <param name="ports">The blocks lent for the ports.</param>
    /// <param name="flows">The storage lent for the evaluation of flows.</param>
    [<TailCall>]
    let rec private fillSources fed sources position length clock ports flows =
        match sources with
        | [] -> ()
        | source :: rest ->
            if position <> fed then
                ParameterSource.fillBlock source flows clock (PortBlocks.values ports) (PortBlocks.stretchStart position ports) length

            fillSources fed rest (position + 1) length clock ports flows

    /// <summary>
    /// Applies the caller's level to one block in place, after the fade.
    /// </summary>
    /// <param name="trim">The level.</param>
    /// <param name="scratch">A block of the caller's for the line's values, as long as the block.</param>
    /// <param name="clock">The instance's clock of the block's first sample.</param>
    /// <param name="block">The block written in place.</param>
    let private applyTrim trim scratch clock block =
        match trim with
        | LevelHeld level -> Product.gainLanes level (Span<float32>.op_Implicit block) block
        | LevelLine ramp -> Product.rampedGainLanes ramp clock scratch (Span<float32>.op_Implicit block) block

    /// <summary>
    /// Applies the gain of the instance to one block in place: the fade, then the caller's level when it has one.
    /// </summary>
    /// <param name="gain">The gain of the instance.</param>
    /// <param name="scratch">A block of the caller's for the line's values, as long as the block.</param>
    /// <param name="clock">The instance's clock of the block's first sample.</param>
    /// <param name="block">The block written in place.</param>
    let private applyLevel gain scratch clock block =
        match gain with
        | Unfaded factor ->
            match factor = 1.0f with
            | true -> ()
            | false -> Product.gainLanes factor (Span<float32>.op_Implicit block) block
        | Fading ramp -> Product.rampedGainLanes ramp clock scratch (Span<float32>.op_Implicit block) block
        | TrimmedUnfaded(trim, factor) ->
            match factor = 1.0f with
            | true -> ()
            | false -> Product.gainLanes factor (Span<float32>.op_Implicit block) block

            applyTrim trim scratch clock block
        | TrimmedFading(trim, ramp) ->
            Product.rampedGainLanes ramp clock scratch (Span<float32>.op_Implicit block) block
            applyTrim trim scratch clock block

    /// <summary>
    /// Renders a stretch of the sounding part's samples into blocks the caller lends, and the level applied, with the stretch of one port written by the caller and not filled from its source.
    /// </summary>
    /// <param name="fed">The number of the port whose stretch the caller has written, in the order of the plan's ports; below zero when every port is filled from its source.</param>
    /// <param name="workspace">The workspace made from the plan.</param>
    /// <param name="ports">The blocks lent for the ports, made for the plan, as long as the stretch at least.</param>
    /// <param name="flows">The storage lent for the evaluation of flows, which no sounding part holds.</param>
    /// <param name="levels">A block lent for the values of the level, as long as the stretch at least.</param>
    /// <param name="clock">The instance's clock of the first sample.</param>
    /// <param name="first">The block written for the first output; its length is the number of samples.</param>
    /// <param name="second">The block written for the second output, as long as the first or empty.</param>
    /// <param name="sounding">The sounding part before the stretch, which is not changed.</param>
    /// <returns>The sounding part after the stretch, or the fault.</returns>
    let renderFed fed workspace ports flows (levels: Span<float32>) clock (first: Span<float32>) (second: Span<float32>) sounding =
        let state = sounding.State

        match State.clock state = clock with
        | false -> Error(ClockDisagrees(clock, State.clock state))
        | true ->
            match levels.Length >= first.Length with
            | false -> Error(LevelBlockTooShort(first.Length, levels.Length))
            | true ->
                let portCount = PortBlocks.count ports

                match portCount = List.length sounding.Sources with
                | false -> Error(StepFailed PortsDoNotFit)
                | true ->
                    match portCount = 0 || PortBlocks.capacity ports >= first.Length with
                    | false -> Error(StepFailed PortsDoNotFit)
                    | true ->
                        fillSources fed sounding.Sources 0 first.Length clock ports flows

                        match Stepping.runWith sounding.Plan workspace ports state first second with
                        | Error fault -> Error(StepFailed fault)
                        | Ok next ->
                            let source = sounding.Level
                            applyLevel source (levels.Slice(0, first.Length)) clock first

                            match second.Length > 0 with
                            | false -> ()
                            | true -> applyLevel source (levels.Slice(0, second.Length)) clock second

                            Ok { sounding with State = next }

    /// <summary>
    /// Renders a stretch of the instance's samples into blocks the caller lends, and the level applied.
    /// </summary>
    /// <param name="workspace">The workspace made from the plan.</param>
    /// <param name="ports">The blocks lent for the ports, made for the plan, as long as the stretch at least.</param>
    /// <param name="flows">The storage lent for the evaluation of flows, which no sounding part holds.</param>
    /// <param name="levels">A block lent for the values of the level, as long as the stretch at least.</param>
    /// <param name="clock">The instance's clock of the first sample.</param>
    /// <param name="first">The block written for the first output; its length is the number of samples.</param>
    /// <param name="second">The block written for the second output, as long as the first or empty.</param>
    /// <param name="sounding">The sounding part before the stretch, which is not changed.</param>
    /// <returns>The sounding part after the stretch, or the fault.</returns>
    let render workspace ports flows levels clock first second sounding =
        renderFed -1 workspace ports flows levels clock first second sounding
