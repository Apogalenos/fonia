namespace Fonia

open Fonia.Engine
open Fonia
open Fonia.Music

module Old = Fonia.Engine.Score

/// <summary>
/// A phrase compiled: the definitions of its sounds, declared once each, and its events in the engine's order.
/// </summary>
type Compiled =
    {
        /// The definitions, one for each distinct sound, numbered from one in the order the sounds first start.
        Sounds: Fonia.Engine.WrittenDefinition list
        /// The timestamped events, in the stated order of simultaneous events.
        Events: Fonia.Engine.Timed<Fonia.Engine.DefinitionKey> list
        /// The sample rate the samples of the events are at.
        Rate: int<Hz>
    }

/// <summary>
/// Why a compiled score is not rendered offline.
/// </summary>
[<RequireQualifiedAccess>]
type OfflineFault =
    | RateRefused of rate: int
    | TailRefused of fault: Fonia.Primitives.TimeFault
    | LengthBeyondRange of samples: int64
    | EngineRefused of fault: Fonia.Engine.RenderFault

/// <summary>
/// A note or a hit ready to be written as events: its numbers, where it starts and ends in samples and what it starts with.
/// </summary>
type internal Sounding =
    {
        /// The number of the instance.
        Instance: int
        /// The number of the definition of its sound.
        Definition: int
        /// The sample the note starts at.
        BeginsAt: int64
        /// The sample the note is released at.
        EndsAt: int64
        /// The arguments of the start, by port name.
        Arguments: (string * float) list
        /// The note as the phrase says it, which holds its sound and the scopes it is inside.
        Source: Reading
        /// The number of the group whose bus the note is routed to, none for a note that goes to the main mix.
        Route: int option
    }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Score =

    let defaultRelease = 0.005<s>

    let private releaseRank = 0
    let private declareRank = 1
    let private startRank = 2
    let private routeRank = 3
    let private steeringRank = 4
    let private lateReleaseRank = 5
    let private removeRank = 6

    /// <summary>
    /// The tempo of a phrase, taken from the tempos it states.
    /// </summary>
    /// <param name="tempos">The tempos stated, in the order the phrase is read.</param>
    /// <returns>The beats a minute with the tempo map of the music library, or the fault: none stated, two that differ, or one that is refused.</returns>
    let private tempoOf tempos =
        match List.distinct tempos with
        | [] -> Error [ PhraseFault.TempoMissing ]
        | [ bpm ] ->
            Tempo.ofBpm bpm
            |> Result.map (fun tempo -> bpm, TempoMap.constant tempo)
            |> Result.mapError (fun fault -> [ PhraseFault.TempoRefused fault ])
        | many -> Error [ PhraseFault.TempoConflict many ]

    /// <summary>
    /// The seconds before a hit is released: the attack plus the decay of the last envelope of its sound.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The attack plus the decay, or none for a sound with no envelope.</returns>
    let private struckFor sound =
        Sound.stages sound
        |> List.choose (fun stage ->
            match stage with
            | Stage.Enveloped envelope -> Some(envelope.Attack + envelope.Decay)
            | Stage.Detuned _
            | Stage.LowPassed _
            | Stage.Levelled _
            | Stage.Shelved _
            | Stage.Echoed _
            | Stage.Hall _ -> None)
        |> List.tryLast

    /// <summary>
    /// The seconds a sound's release fades over, as its definition is written.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The release of the sound's envelope, or the default release for a sound with no envelope, as a plain number of seconds.</returns>
    let private releaseOf sound =
        match Sound.release sound with
        | Some seconds -> seconds / 1.0<s>
        | None -> defaultRelease / 1.0<s>

    /// <summary>
    /// The arguments a note starts with: its pitch, then its settings, which replace the pitch where they set the same port.
    /// </summary>
    /// <param name="reading">The note.</param>
    /// <returns>The port names with their settings, in the order of the names.</returns>
    let private argumentsOf reading =
        let pitch =
            { SettingRole = Port.pitch.Role
              SettingValue = Note.frequency Tuning.standard reading.NoteName / 1.0<Hz> }

        reading.NoteSettings
        |> Map.fold (fun merged name setting -> Map.add name setting merged) (Map.ofList [ Port.pitch.Name, pitch ])
        |> Map.toList

    /// <summary>
    /// The faults of one argument of a note for a sound.
    /// </summary>
    /// <param name="sampleRate">The sample rate the range of a frequency depends on.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="ports">The name and role of each port the sound has.</param>
    /// <param name="name">The name of the port.</param>
    /// <param name="setting">The role and the value written.</param>
    /// <returns>The fault when the sound has no such port, has it for another role, or the value is beyond its range; none otherwise.</returns>
    let private portFaults sampleRate sound ports (name, setting) =
        match ports |> List.tryFind (fun (found, _) -> found = name) with
        | None -> [ PhraseFault.PortMissing(sound, name, ports |> List.map fst) ]
        | Some(_, role) when role <> setting.SettingRole ->
            [ PhraseFault.PortOfAnotherRole(sound, name, setting.SettingRole, role) ]
        | Some(_, role) ->
            match
                Fonia.Patch.Parameter.check
                    (Fonia.Patch.Parameter.specification sampleRate role)
                    (Fonia.Patch.Parameter.whole role)
                    (float (float32 setting.SettingValue))
            with
            | Ok _ -> []
            | Error refused -> [ PhraseFault.ValueRefused(sound, name, setting.SettingValue, refused.Violation) ]

    /// <summary>
    /// The key of the definition of a number: the number and version one.
    /// </summary>
    /// <param name="number">The number of the definition.</param>
    /// <returns>The key.</returns>
    let private keyOf number =
        { Id = DefinitionId(int64 number)
          Version = 1 }

    /// <summary>
    /// The number of a sound among the distinct sounds, the first being one.
    /// </summary>
    /// <param name="sounds">The distinct sounds.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Its number.</returns>
    let private numberOf sounds sound = List.findIndex ((=) sound) sounds + 1

    /// <summary>
    /// The faults of a note against the ports its sound compiled to.
    /// </summary>
    /// <param name="sampleRate">The sample rate.</param>
    /// <param name="plans">The name and role of the ports of each definition that was made, by its number.</param>
    /// <param name="sounds">The distinct sounds, the first one being definition one.</param>
    /// <param name="reading">The note.</param>
    /// <returns>The faults of its arguments, and of a hit with no envelope; none for a sound that was not made.</returns>
    let private noteFaults sampleRate plans sounds reading =
        let sound = reading.NoteSound

        match Map.tryFind (numberOf sounds sound) plans with
        | None -> []
        | Some ports ->
            let hit =
                match reading.NoteLength, struckFor sound with
                | None, None -> [ PhraseFault.HitWithoutEnvelope sound ]
                | None, Some _
                | Some _, _ -> []

            hit @ (argumentsOf reading |> List.collect (portFaults sampleRate sound ports))

    /// <summary>
    /// The sample of a position in beats.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="beats">The position.</param>
    /// <returns>The sample, or the fault of a position beyond the range.</returns>
    let private sampleOf map rate beats =
        TempoMap.samples map rate beats |> Result.mapError PhraseFault.SampleRefused

    /// <summary>
    /// The sample a note is released at: its end, or the end of the attack and decay of a hit.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sampleRate">The sample rate as the engine's duration function takes it.</param>
    /// <param name="startSample">The sample the note starts at.</param>
    /// <param name="reading">The note.</param>
    /// <returns>The sample, or a fault.</returns>
    let private endOf map rate sampleRate startSample reading =
        match reading.NoteLength, struckFor reading.NoteSound with
        | Some length, _ -> sampleOf map rate (Beats.add reading.NoteStart length)
        | None, Some seconds ->
            Fonia.Primitives.Duration.samples sampleRate (seconds / 1.0<s>)
            |> Result.map (fun samples -> startSample + samples / 1L<Fonia.Primitives.sample>)
            |> Result.mapError (fun _ -> PhraseFault.SampleRefused BeyondRange)
        | None, None -> Ok startSample

    /// <summary>
    /// The numbered notes with their samples.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sampleRate">The sample rate as the engine's duration function takes it.</param>
    /// <param name="sounds">The distinct sounds, the first one being definition one.</param>
    /// <param name="groups">The groups of the phrase.</param>
    /// <param name="ordered">The notes in the order of their numbers.</param>
    /// <returns>The notes ready to be written as events, or the faults of every sample refused.</returns>
    let private soundingsOf map rate sampleRate sounds groups ordered =
        let each position reading =
            sampleOf map rate reading.NoteStart
            |> Result.bind (fun startSample ->
                endOf map rate sampleRate startSample reading
                |> Result.map (fun endSample ->
                    { Instance = position + 1
                      Definition = numberOf sounds reading.NoteSound
                      BeginsAt = startSample
                      EndsAt = endSample
                      Arguments = argumentsOf reading |> List.map (fun (name, setting) -> name, setting.SettingValue)
                      Source = reading
                      Route = Groups.routeOf groups reading }))

        let results = ordered |> List.mapi each

        let faults =
            results
            |> List.collect (fun result ->
                match result with
                | Ok _ -> []
                | Error fault -> [ fault ])

        match faults with
        | [] -> Ok(results |> List.choose Result.toOption)
        | found -> Error found

    /// <summary>
    /// The events of a note: its start and its release, each with the key that orders it among the events.
    /// </summary>
    /// <param name="sounding">The note.</param>
    /// <returns>The start with rank one, and the release with rank nought when the note started at an earlier sample and rank two when it ends where it begins; the key is the sample, the rank and the instance.</returns>
    let private eventsOf sounding =
        let started =
            (sounding.BeginsAt, startRank, sounding.Instance, 0, 0),
            Old.at
                (sounding.BeginsAt * 1L<Fonia.Primitives.sample>)
                (Old.start sounding.Definition sounding.Instance sounding.Arguments)

        let rank =
            match sounding.EndsAt > sounding.BeginsAt with
            | true -> releaseRank
            | false -> lateReleaseRank

        let released =
            (sounding.EndsAt, rank, sounding.Instance, 0, 0),
            Old.at (sounding.EndsAt * 1L<Fonia.Primitives.sample>) (Old.release sounding.Instance)

        [ started; released ]

    /// <summary>
    /// One step of a steering that falls while a note sounds: where it falls and what it is.
    /// </summary>
    type private Reach =
        {
            /// The sample the step falls on.
            ReachSample: int64
            /// How many scopes lie outside the steering the step is in.
            ReachDepth: int
            /// The place of the step in the list of its steering.
            ReachIndex: int
            /// The beat as written.
            ReachBeat: float<beat>
            /// The exact beat in the phrase.
            ReachAt: Beats
            /// The act.
            ReachAct: Act
            /// The sample the act itself falls on, which is the step's sample unless the note inherits it.
            ReachFrom: int64
            /// Whether the note inherits the act: it begins after the act's sample, and the act still stands.
            ReachInherited: bool
        }

    /// <summary>
    /// What a note has been lowered to so far: the kind of each named layer it holds, the events and the faults.
    /// </summary>
    type private Lowered =
        {
            /// The layers the note holds, by port name and layer name, each with the kind it was sent as.
            Layers: Map<string * string, bool>
            /// The events written so far, each with the key that orders it.
            Written: ((int64 * int * int * int * int) * Timed<DefinitionKey>) list
            /// The faults found so far.
            Found: PhraseFault list
        }

    /// <summary>
    /// What an act stands for, so that a later act of the same thing replaces it: the base of a port, or one named layer of a port.
    /// </summary>
    /// <param name="act">The act.</param>
    /// <returns>The port's name and the layer's name, none for the base.</returns>
    let private standingKey act =
        match act with
        | Act.Towards(steered, _)
        | Act.Set(steered, _) -> steered.SteeredName, None
        | Act.Modulate(steered, name, _)
        | Act.Bend(steered, name, _)
        | Act.Unmodulate(steered, name) -> steered.SteeredName, Some(Layer.label name)

    /// <summary>
    /// Whether a step that falls at the sample a note begins replaces what the note would inherit, so that the note receives the replacing step once.
    /// </summary>
    /// <param name="happening">The steps that fall while the note sounds.</param>
    /// <param name="begins">The sample the note begins at.</param>
    /// <param name="key">The port and layer in question.</param>
    /// <returns>True when a step of that port and layer other than a removal falls at the sample the note begins.</returns>
    let private replacedAtStart happening begins key =
        happening
        |> List.exists (fun reach ->
            reach.ReachSample = begins
            && standingKey reach.ReachAct = key
            && (match reach.ReachAct with
                | Act.Unmodulate _ -> false
                | Act.Towards _
                | Act.Set _
                | Act.Modulate _
                | Act.Bend _ -> true))

    /// <summary>
    /// The steps of every steering around a note, those that fall while it sounds and those it inherits.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sounding">The note.</param>
    /// <returns>The steps in the order they happen, or the faults of the samples refused.</returns>
    /// <remarks>
    /// A step reaches a note when the note has begun at or before the step's sample and has not been released by it; at the sample a note begins, the step follows the start; at the sample it is released, the step does not reach it. A note that begins after a step's sample inherits the last step of its port and layer, if it is not a removal, at the note's own start, before the steps of that sample.
    /// </remarks>
    let private reachesOf map rate sounding =
        let found =
            sounding.Source.NoteScopes
            |> List.indexed
            |> List.collect (fun (depth, scope) ->
                match scope.ScopeKind with
                | Routing _ -> []
                | Steering steps ->
                    steps
                    |> List.mapi (fun index (beat, exact, act) ->
                        let at = Beats.add scope.ScopeOrigin exact

                        sampleOf map rate at
                        |> Result.map (fun sample ->
                            { ReachSample = sample
                              ReachDepth = depth
                              ReachIndex = index
                              ReachBeat = beat
                              ReachAt = at
                              ReachAct = act
                              ReachFrom = sample
                              ReachInherited = false })))

        let refused =
            found
            |> List.collect (fun result ->
                match result with
                | Ok _ -> []
                | Error fault -> [ fault ])

        let steps = found |> List.choose Result.toOption

        let happening =
            steps
            |> List.filter (fun reach -> sounding.BeginsAt <= reach.ReachSample && reach.ReachSample < sounding.EndsAt)

        let standing =
            steps
            |> List.filter (fun reach -> reach.ReachSample < sounding.BeginsAt)
            |> List.groupBy (fun reach -> standingKey reach.ReachAct)
            |> List.filter (fun (key, _) -> not (replacedAtStart happening sounding.BeginsAt key))
            |> List.choose (fun (_, group) ->
                let last = group |> List.maxBy (fun reach -> reach.ReachSample, reach.ReachDepth, reach.ReachIndex)

                match last.ReachAct with
                | Act.Unmodulate _ -> None
                | Act.Towards _
                | Act.Set _
                | Act.Modulate _
                | Act.Bend _ ->
                    Some
                        { last with
                            ReachSample = sounding.BeginsAt
                            ReachInherited = true })

        let reaching =
            standing @ happening
            |> List.sortBy (fun reach -> reach.ReachSample, (if reach.ReachInherited then 0 else 1), reach.ReachDepth, reach.ReachIndex)

        match refused with
        | [] -> Ok reaching
        | faults -> Error faults

    /// <summary>
    /// The faults of an act against the ports the sound of a note compiled to.
    /// </summary>
    /// <param name="plans">The name and role of the ports of each definition, by its number.</param>
    /// <param name="sounding">The note.</param>
    /// <param name="steered">The parameter the act steers.</param>
    /// <returns>The fault when the sound has no such port or has it for another role; none otherwise.</returns>
    let private steeredFaults plans sounding steered =
        let sound = sounding.Source.NoteSound

        match Map.tryFind sounding.Definition plans with
        | None -> []
        | Some ports ->
            match ports |> List.tryFind (fun (name, _) -> name = steered.SteeredName) with
            | None -> [ PhraseFault.PortMissing(sound, steered.SteeredName, ports |> List.map fst) ]
            | Some(_, role) when role <> steered.SteeredRole ->
                [ PhraseFault.PortOfAnotherRole(sound, steered.SteeredName, steered.SteeredRole, role) ]
            | Some _ -> []

    /// <summary>
    /// The layers a note holds after an act, and the faults of the act against them.
    /// </summary>
    /// <param name="reach">The step.</param>
    /// <param name="layers">The layers held before, each by port name and layer name with true for a ratio and false for an addition.</param>
    /// <returns>The layers after the act, and the fault: a name sent as the other kind than the layer of that name is, or taken away when the note does not hold it.</returns>
    let private layersAfter reach layers =
        let claim steered name ratio =
            let key = steered.SteeredName, Layer.label name

            match Map.tryFind key layers with
            | Some held when held <> ratio -> layers, [ PhraseFault.LayerKindDiffers(reach.ReachBeat, steered.SteeredName, name) ]
            | Some _
            | None -> Map.add key ratio layers, []

        match reach.ReachAct with
        | Act.Towards _
        | Act.Set _ -> layers, []
        | Act.Modulate(steered, name, _) -> claim steered name false
        | Act.Bend(steered, name, _) -> claim steered name true
        | Act.Unmodulate(steered, name) ->
            let key = steered.SteeredName, Layer.label name

            match Map.tryFind key layers with
            | Some _ -> Map.remove key layers, []
            | None -> layers, [ PhraseFault.UnmodulateOfNothing(reach.ReachBeat, steered.SteeredName, name) ]

    /// <summary>
    /// The engine's event for an act on an instance.
    /// </summary>
    /// <param name="sounding">The note.</param>
    /// <param name="act">The act.</param>
    /// <param name="expression">The expression of the act, none for an act that takes a layer away.</param>
    /// <returns>The event: a flow to the base, to a named additive layer or to a named ratio layer, which is two to the power of the cents over twelve hundred and has no unit, or the removal of a named layer.</returns>
    let private eventFor sounding act expression =
        let instance = Fonia.Engine.InstanceId(int64 sounding.Instance)
        let stamp = Fonia.Engine.Stamp.Stamped(Fonia.Engine.DefinitionId(int64 sounding.Definition), 1)

        let sent steered layer flow unit =
            Fonia.Engine.SendFlow(instance, Fonia.Engine.ParameterName steered.SteeredName, layer, flow, unit, stamp)

        match act, expression with
        | Act.Towards(steered, _), Some flow
        | Act.Set(steered, flow), _ -> Some(sent steered Fonia.Engine.Layer.Base flow steered.SteeredUnit)
        | Act.Modulate(steered, name, _), Some flow ->
            Some(sent steered (Fonia.Engine.Layer.Modulation(Fonia.Engine.LayerName(Layer.label name))) flow steered.SteeredUnit)
        | Act.Bend(steered, name, _), Some flow ->
            Some(
                sent
                    steered
                    (Fonia.Engine.Layer.Ratio(Fonia.Engine.LayerName(Layer.label name)))
                    (Fonia.Flow.Expression.TwoToThe(flow, Fonia.Flow.Number.ofFloat 1200.0))
                    Fonia.Flow.NoUnit
            )
        | Act.Unmodulate(steered, name), _ ->
            Some(Fonia.Engine.RemoveModulation(instance, Fonia.Engine.ParameterName steered.SteeredName, Fonia.Engine.LayerName(Layer.label name)))
        | Act.Towards _, None
        | Act.Modulate _, None
        | Act.Bend _, None -> None

    /// <summary>
    /// Seconds between two exact positions of the tempo map.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="first">The earlier position.</param>
    /// <param name="second">The later position.</param>
    /// <returns>The exact seconds from the first to the second, converted to a float64 once.</returns>
    let private secondsBetween map first second =
        match Rational.subtract (TempoMap.seconds map second) (TempoMap.seconds map first) with
        | Rational.Fraction(numerator, denominator) -> float numerator / float denominator

    /// <summary>
    /// The expression a move has for a note that begins while it is under way.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="sampleRate">The sample rate as the flow plans take it.</param>
    /// <param name="sounding">The note, which begins after the act.</param>
    /// <param name="reach">The step, which is a move.</param>
    /// <param name="journey">The move as written.</param>
    /// <param name="whole">The expression of the whole move, completed where the act is.</param>
    /// <returns>A move from the note's own value, or from the original curve's value at the note's start when the move has a start of its own, to the same aim over what remains until the same end; a plain set to the aim when the end has passed; or the fault of evaluating the original curve.</returns>
    /// <remarks>
    /// What remains is the exact seconds from the note's start beat to the end beat of the move when the move's length is in beats, and the length less the exact seconds elapsed when it is in seconds. The ease is applied over what remains: for an ease that is not straight this is not the tail of the original curve.
    /// </remarks>
    let private remainder map sampleRate sounding reach journey whole =
        let started = sounding.Source.NoteStart

        let remaining length =
            match journey.JourneyLasting with
            | Some(Interval.Beats beats) ->
                match Beats.length beats with
                | Ok span -> secondsBetween map started (Beats.add reach.ReachAt span)
                | Error _ -> length - secondsBetween map reach.ReachAt started
            | Some(Interval.Seconds _)
            | None -> length - secondsBetween map reach.ReachAt started

        let elapsed = sounding.BeginsAt - reach.ReachFrom

        match whole with
        | Fonia.Flow.Expression.FromNow(aim, Fonia.Flow.Number.Number length, ease) ->
            match remaining length with
            | left when left > 0.0 -> Ok(Fonia.Flow.Expression.FromNow(aim, Fonia.Flow.Number.ofFloat left, ease))
            | _ -> Ok(Fonia.Flow.Expression.Constant aim)
        | Fonia.Flow.Expression.Move(_, aim, Fonia.Flow.Number.Number length, ease) ->
            match remaining length with
            | left when left > 0.0 ->
                Fonia.Flow.Plan.compile sampleRate whole
                |> Result.mapError (fun fault -> [ PhraseFault.StepPlanRefused(reach.ReachBeat, fault) ])
                |> Result.map (fun plan ->
                    let scratch = Fonia.Flow.Evaluation.scratch plan 1
                    let value = Fonia.Flow.Evaluation.valueAt plan scratch 0L elapsed
                    Fonia.Flow.Expression.Move(Fonia.Flow.Number.ofFloat (float value), aim, Fonia.Flow.Number.ofFloat left, ease))
            | _ -> Ok(Fonia.Flow.Expression.Constant aim)
        | other -> Ok other

    /// <summary>
    /// The expression of a step for a note, none for a removal.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="sampleRate">The sample rate as the flow plans take it.</param>
    /// <param name="sounding">The note.</param>
    /// <param name="reach">The step.</param>
    /// <returns>The expression, or the faults of the act or of evaluating a move.</returns>
    let private expressionFor map sampleRate sounding reach =
        match Act.expressionAt map reach.ReachAt reach.ReachAct, reach.ReachInherited, reach.ReachAct with
        | Error faults, _, _ -> Error [ PhraseFault.StepMoveRefused(reach.ReachBeat, faults) ]
        | Ok(Some whole), true, Act.Towards(_, journey) -> remainder map sampleRate sounding reach journey whole |> Result.map Some
        | Ok found, _, _ -> Ok found

    /// <summary>
    /// Lowers one step that reaches a note.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="sampleRate">The sample rate as the flow plans take it.</param>
    /// <param name="plans">The name and role of the ports of each definition, by its number.</param>
    /// <param name="sounding">The note.</param>
    /// <param name="lowered">What has been lowered so far.</param>
    /// <param name="reach">The step.</param>
    /// <returns>What has been lowered, with the step's event, or with its faults and no event.</returns>
    let private lowerStep map sampleRate plans sounding lowered reach =
        let steered = Act.steered reach.ReachAct
        let layers, layerFaults = layersAfter reach lowered.Layers

        match expressionFor map sampleRate sounding reach, steeredFaults plans sounding steered @ layerFaults with
        | Ok expression, [] ->
            let depth =
                match reach.ReachInherited with
                | true -> reach.ReachDepth - 100000
                | false -> reach.ReachDepth

            let key = reach.ReachSample, steeringRank, sounding.Instance, depth, reach.ReachIndex

            let written =
                eventFor sounding reach.ReachAct expression
                |> Option.map (fun event -> key, Old.at (reach.ReachSample * 1L<Fonia.Primitives.sample>) event)
                |> Option.toList

            { lowered with
                Layers = layers
                Written = lowered.Written @ written }
        | Ok _, faults -> { lowered with Layers = layers; Found = lowered.Found @ faults }
        | Error refused, faults ->
            { lowered with
                Layers = layers
                Found = lowered.Found @ refused @ faults }

    /// <summary>
    /// The events of every step of every steering around a note, and their faults.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sampleRate">The sample rate as the flow plans take it.</param>
    /// <param name="plans">The name and role of the ports of each definition, by its number.</param>
    /// <param name="sounding">The note.</param>
    /// <returns>The events with the keys that order them, and the faults.</returns>
    let private steeringOf map rate sampleRate plans sounding =
        match reachesOf map rate sounding with
        | Error faults -> [], faults
        | Ok reaching ->
            let lowered =
                reaching
                |> List.fold (lowerStep map sampleRate plans sounding) { Layers = Map.empty; Written = []; Found = [] }

            lowered.Written, lowered.Found

    /// <summary>
    /// The definitions of the distinct sounds of a phrase, made as the engine makes them.
    /// </summary>
    /// <param name="bpm">The beats a minute the sounds are compiled at.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sounds">The distinct sounds, the first one being definition one.</param>
    /// <returns>The definitions written for the sounds that compiled, the name and role of the ports of each by its number, and the faults found.</returns>
    let private declared bpm rate sounds =
        let made =
            sounds
            |> List.mapi (fun position sound ->
                match Sound.toPatchAt bpm sound with
                | Ok patch -> Ok(position + 1, Old.definition (position + 1) 1 (releaseOf sound) patch)
                | Error faults -> Error(PhraseFault.SoundRefused(sound, faults)))

        let kept = made |> List.choose Result.toOption

        let refused =
            made
            |> List.collect (fun result ->
                match result with
                | Ok _ -> []
                | Error fault -> [ fault ])

        let written = kept |> List.map snd

        match Old.definitions (rate / 1<Hz>) written with
        | Error faults -> written, Map.empty, refused @ [ PhraseFault.DefinitionsRefused faults ]
        | Ok table ->
            let plans =
                kept
                |> List.choose (fun (number, _) ->
                    Fonia.Engine.Definitions.find (keyOf number) table
                    |> Option.map (fun found ->
                        number,
                        Fonia.Patch.Plan.ports found.Compiled
                        |> List.map (fun port -> port.PortName, port.PortRole)))
                |> Map.ofList

            written, plans, refused

    /// <summary>
    /// The samples each definition's release fades over.
    /// </summary>
    /// <param name="sampleRate">The sample rate.</param>
    /// <param name="written">The written definitions.</param>
    /// <returns>The fade in samples by the number of the definition, or the engine's refusal of a release.</returns>
    let private fadesOf sampleRate written =
        written
        |> List.map (fun written ->
            Fonia.Engine.ReleasePolicy.fadeOutSeconds sampleRate written.WrittenRelease
            |> Result.map (fun policy ->
                let (Fonia.Engine.DefinitionId number) = written.WrittenKey.Id
                number, Fonia.Engine.ReleasePolicy.duration policy / 1L<Fonia.Primitives.sample>)
            |> Result.mapError (fun fault -> Fonia.Engine.ReleaseTimeRefused(written.WrittenKey, fault)))
        |> List.fold
            (fun joined each ->
                match joined, each with
                | Ok fades, Ok fade -> Ok(fade :: fades)
                | Error faults, Ok _ -> Error faults
                | Ok _, Error fault -> Error [ fault ]
                | Error faults, Error fault -> Error(faults @ [ fault ]))
            (Ok [])
        |> Result.map Map.ofList

    /// <summary>
    /// When the bus of a group opens and when it is removed.
    /// </summary>
    type private Schedule =
        {
            /// The sample the bus is declared at, the start of its first note.
            Opens: int64
            /// The sample the bus is told to be removed at.
            Removal: int64
        }

    /// <summary>
    /// The name of the bus of a group.
    /// </summary>
    /// <param name="number">The number of the group.</param>
    /// <returns>The name, with no space.</returns>
    let private busNameOf number = $"through-{number}"

    /// <summary>
    /// The faults of the effects of the groups: one that is not a bus effect and one that never dies away.
    /// </summary>
    /// <param name="bpm">The beats a minute.</param>
    /// <param name="plans">The name and role of the ports of each definition, by its number.</param>
    /// <param name="numberOf">The number of the definition of an effect.</param>
    /// <param name="groups">The groups.</param>
    /// <returns>The faults, each effect once.</returns>
    let private effectFaults bpm plans numberOf groups =
        groups
        |> List.map _.GroupEffect
        |> List.distinct
        |> List.collect (fun effect ->
            let notABus =
                match Map.tryFind (numberOf effect) plans with
                | Some ports when (ports |> List.filter (fun (_, role) -> role = Fonia.Patch.Role.AudioInput) |> List.length) <> 1 ->
                    [ PhraseFault.EffectNotABus effect ]
                | Some _
                | None -> []

            let endless =
                match Ringing.seconds bpm effect with
                | Never -> [ PhraseFault.EffectNeverDecays effect ]
                | Dies _ -> []

            notABus @ endless)

    /// <summary>
    /// The samples each group's effect rings after its last source, at least one.
    /// </summary>
    /// <param name="bpm">The beats a minute.</param>
    /// <param name="sampleRate">The sample rate as the engine's duration function takes it.</param>
    /// <param name="groups">The groups.</param>
    /// <returns>The tail in samples by the number of the group, or the faults of the tails beyond the range; a tail that never ends is left to its own fault.</returns>
    let private tailsOf bpm sampleRate groups =
        let each group =
            match Ringing.seconds bpm group.GroupEffect with
            | Never -> Ok(group.GroupNumber, 1L)
            | Dies seconds ->
                Fonia.Primitives.Duration.samples sampleRate seconds
                |> Result.map (fun samples -> group.GroupNumber, max 1L (samples / 1L<Fonia.Primitives.sample>))
                |> Result.mapError (fun _ -> PhraseFault.SampleRefused BeyondRange)

        let results = groups |> List.map each

        match results |> List.collect (fun result -> match result with Error fault -> [ fault ] | Ok _ -> []) with
        | [] -> Ok(results |> List.choose Result.toOption |> Map.ofList)
        | faults -> Error faults

    /// <summary>
    /// When the bus of each group is declared and removed: declared at the sample its first note starts, removed when its last source has been removed from the engine and its effect has rung out.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="fades">The fade in samples of each definition's release, by its number.</param>
    /// <param name="tails">The tail in samples of each group.</param>
    /// <param name="numberOf">The number of the definition of an effect.</param>
    /// <param name="groups">The groups.</param>
    /// <param name="soundings">The notes.</param>
    /// <returns>The schedule of each group by its number, or the faults of the samples refused.</returns>
    /// <remarks>
    /// A source is a note routed to the bus, removed at its release sample plus the fade of its sound's release, or a bus inside the group, which is gone at its own removal plus the fade of its effect's release. The bus is removed after the last of them plus the tail.
    /// </remarks>
    let private schedulesOf map rate fades tails numberOf groups soundings =
        let fadeOf number = Map.tryFind (int64 number) fades |> Option.defaultValue 0L

        let rec gone group =
            let direct =
                soundings
                |> List.filter (fun sounding -> sounding.Route = Some group.GroupNumber)
                |> List.map (fun sounding -> sounding.EndsAt + fadeOf sounding.Definition)

            let nested =
                groups
                |> List.filter (fun child -> child.GroupParent = Some group.GroupNumber)
                |> List.map (fun child -> removalOf child + fadeOf (numberOf child.GroupEffect))

            List.fold max 0L (direct @ nested)

        and removalOf group =
            gone group + (Map.tryFind group.GroupNumber tails |> Option.defaultValue 1L)

        let each group =
            sampleOf map rate group.GroupFirst
            |> Result.map (fun opens ->
                group.GroupNumber,
                { Opens = opens
                  Removal = removalOf group })

        let results = groups |> List.map each

        match results |> List.collect (fun result -> match result with Error fault -> [ fault ] | Ok _ -> []) with
        | [] -> Ok(results |> List.choose Result.toOption |> Map.ofList)
        | faults -> Error faults

    /// <summary>
    /// The events of the buses: each declared, each routed note, each removal.
    /// </summary>
    /// <param name="numberOf">The number of the definition of an effect.</param>
    /// <param name="groups">The groups.</param>
    /// <param name="schedules">The schedule of each group by its number.</param>
    /// <param name="soundings">The notes.</param>
    /// <returns>The events with the keys that order them: a declaration before the starts of its sample, a route after its start, a removal after everything of its sample.</returns>
    let private busEventsOf numberOf groups schedules soundings =
        let destinationOf number =
            Fonia.Engine.Destination.Bus(Fonia.Engine.BusName(busNameOf number))

        let ofGroup group =
            match Map.tryFind group.GroupNumber schedules with
            | None -> []
            | Some schedule ->
                let output =
                    match group.GroupParent with
                    | Some parent -> destinationOf parent
                    | None -> Fonia.Engine.Destination.Main

                [ (schedule.Opens, declareRank, group.GroupNumber, 0, 0),
                  Old.at
                      (schedule.Opens * 1L<Fonia.Primitives.sample>)
                      (Old.declareBus (busNameOf group.GroupNumber) (numberOf group.GroupEffect) output)
                  (schedule.Removal, removeRank, group.GroupNumber, 0, 0),
                  Old.at (schedule.Removal * 1L<Fonia.Primitives.sample>) (Old.removeBus (busNameOf group.GroupNumber)) ]

        let routes =
            soundings
            |> List.choose (fun sounding ->
                sounding.Route
                |> Option.map (fun number ->
                    (sounding.BeginsAt, routeRank, sounding.Instance, 0, 0),
                    Old.at (sounding.BeginsAt * 1L<Fonia.Primitives.sample>) (Old.routeTo sounding.Instance (destinationOf number))))

        (groups |> List.collect ofGroup) @ routes

    /// <summary>
    /// Compiles what a phrase says once its tempo and the rate are known.
    /// </summary>
    /// <param name="bpm">The beats a minute.</param>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="sampleRate">The sample rate as the engine's duration function takes it.</param>
    /// <param name="notes">The notes in the order the phrase is read.</param>
    /// <returns>The compiled score, or every fault of the sounds, the ports and the samples.</returns>
    let private afterTempo bpm map rate sampleRate notes =
        let ordered = notes |> List.sortWith (fun first second -> Beats.compare first.NoteStart second.NoteStart)
        let sounds = ordered |> List.map _.NoteSound |> List.distinct
        let groups = Groups.ofNotes ordered
        let effects = groups |> List.map _.GroupEffect |> List.distinct
        let numberOfEffect effect = List.length sounds + List.findIndex ((=) effect) effects + 1
        let written, plans, soundFaults = declared bpm rate (sounds @ effects)
        let portFaults = notes |> List.collect (noteFaults sampleRate plans sounds)
        let soundings = soundingsOf map rate sampleRate sounds groups ordered
        let groupFaults = effectFaults bpm plans numberOfEffect groups

        let sampleFaults =
            match soundings with
            | Ok _ -> []
            | Error faults -> faults

        let steered =
            match soundings with
            | Ok found -> found |> List.map (steeringOf map rate sampleRate plans)
            | Error _ -> []

        let steeringFaults = steered |> List.collect snd

        let buses =
            match soundings, fadesOf sampleRate written, tailsOf bpm sampleRate groups with
            | Ok found, Ok fades, Ok tails ->
                schedulesOf map rate fades tails numberOfEffect groups found
                |> Result.map (fun schedules -> busEventsOf numberOfEffect groups schedules found)
            | Ok _, Error faults, _ -> Error [ PhraseFault.DefinitionsRefused faults ]
            | Ok _, Ok _, Error faults -> Error faults
            | Error _, _, _ -> Ok []

        let busFaults =
            match buses with
            | Ok _ -> []
            | Error faults -> faults

        match soundFaults @ groupFaults @ portFaults @ sampleFaults @ steeringFaults @ busFaults, soundings, buses with
        | [], Ok found, Ok busEvents ->
            Ok
                { Sounds = written
                  Events =
                    (found |> List.collect eventsOf) @ (steered |> List.collect fst) @ busEvents
                    |> List.sortBy fst
                    |> List.map snd
                  Rate = rate }
        | faults, _, _ -> Error faults

    /// <summary>
    /// Compiles a phrase to the engine's timestamped events.
    /// </summary>
    /// <param name="rate">The sample rate in hertz, above zero.</param>
    /// <param name="phrase">The phrase, which has exactly one tempo.</param>
    /// <returns>The definitions of its sounds and its events, or every fault found together: the tempo, the lengths, the rate, the sounds, the ports and the samples.</returns>
    /// <remarks>
    /// Instances are numbered from one by where their notes start (exact beats) and, for notes that start together, by the order the phrase is written; definitions are numbered from one by the first start of their sound; both numbers are the same at every tempo and every rate. Events are in the order of the sample, then the releases of instances that began earlier, then the starts, then the releases of notes that end where they begin, each by instance.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let compiled = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.tempo 120.0&lt;bpm&gt; |> Score.compile 48000&lt;Hz&gt;
    /// </code>
    /// </example>
    let compile rate phrase =
        let unfolded = Layout.unfold phrase
        let tempo = tempoOf unfolded.Tempos
        let sampleRate = Fonia.Primitives.SampleRate.create (rate / 1<Hz>)

        let tempoFaults =
            match tempo with
            | Ok _ -> []
            | Error faults -> faults

        let rateFaults =
            match sampleRate with
            | Ok _ -> []
            | Error(Fonia.Primitives.RateNotPositive count) -> [ PhraseFault.RateRefused(Fonia.Music.RateNotPositive count) ]

        let late =
            match tempo, sampleRate with
            | Ok(bpm, map), Ok found -> Some(afterTempo bpm map rate found unfolded.Notes)
            | Error _, _
            | _, Error _ -> None

        let lateFaults =
            match late with
            | Some(Error faults) -> faults
            | Some(Ok _)
            | None -> []

        match List.distinct (tempoFaults @ unfolded.Faults @ rateFaults @ lateFaults), late with
        | [], Some(Ok compiled) -> Ok compiled
        | faults, _ -> Error faults

    /// <summary>
    /// The sample of an event on the clock, with the instance it is for and the definition a start names.
    /// </summary>
    /// <param name="timed">The timed event.</param>
    /// <returns>For a start, its sample, instance and definition; for a release, its sample and instance; none for another event.</returns>
    let private instanceEvent { When = moment; What = what } =
        match moment, what with
        | Fonia.Engine.OnClock at,
          Fonia.Engine.Direct(Fonia.Engine.StartInstance(Fonia.Engine.DefinitionId definition,
                                                          Fonia.Engine.InstanceId instance,
                                                          _)) -> Some(at / 1L<Fonia.Primitives.sample>, instance, Some definition)
        | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.ReleaseInstance(Fonia.Engine.InstanceId instance)) ->
            Some(at / 1L<Fonia.Primitives.sample>, instance, None)
        | Fonia.Engine.OnClock _, Fonia.Engine.Direct _
        | Fonia.Engine.OnClock _, Fonia.Engine.RampOver _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlacedStart _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceMove _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceGlide _
        | Fonia.Engine.InSeconds _, _ -> None

    /// <summary>
    /// The sample of a bus event on the clock, with the name of the bus and the definition a declaration names.
    /// </summary>
    /// <param name="timed">The timed event.</param>
    /// <returns>For a declaration, its sample, the bus and its effect; for a removal, its sample and the bus; none for another event.</returns>
    let private busEvent { When = moment; What = what } =
        match moment, what with
        | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.DeclareBus(name, Fonia.Engine.DefinitionId effect, _)) ->
            Some(at / 1L<Fonia.Primitives.sample>, name, Some effect)
        | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.RemoveBus name) -> Some(at / 1L<Fonia.Primitives.sample>, name, None)
        | Fonia.Engine.OnClock _, Fonia.Engine.Direct _
        | Fonia.Engine.OnClock _, Fonia.Engine.RampOver _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlacedStart _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceMove _
        | Fonia.Engine.OnClock _, Fonia.Engine.PlaceGlide _
        | Fonia.Engine.InSeconds _, _ -> None

    /// <summary>
    /// The greatest number of instances sounding or fading at once, the greatest number of buses open or closing at once, and the sample the last instance or bus is removed at.
    /// </summary>
    /// <param name="fades">The fade in samples by the number of the definition.</param>
    /// <param name="compiled">The compiled score.</param>
    /// <returns>The polyphony, at least one, the buses, and the greatest removal sample, nought when nothing starts.</returns>
    /// <remarks>
    /// A bus is counted from its declaration to its removal plus the fade of its effect's release, and counted before another bus is freed at the same sample, so the capacity is never short.
    /// </remarks>
    let private spanOf fades compiled =
        let seen = compiled.Events |> List.choose instanceEvent

        let definitions =
            seen
            |> List.choose (fun (_, instance, definition) -> definition |> Option.map (fun found -> instance, found))
            |> Map.ofList

        let starts =
            seen
            |> List.choose (fun (at, _, definition) -> definition |> Option.map (fun _ -> at, 1))

        let removals =
            seen
            |> List.choose (fun (at, instance, definition) ->
                match definition, Map.tryFind instance definitions with
                | None, Some found -> Map.tryFind found fades |> Option.map (fun fade -> at + fade)
                | Some _, _
                | None, None -> None)

        let steps = starts @ (removals |> List.map (fun at -> at, -1)) |> List.sort
        let peak = steps |> List.scan (fun running (_, step) -> running + step) 0 |> List.max

        let busSeen = compiled.Events |> List.choose busEvent

        let effects =
            busSeen
            |> List.choose (fun (_, name, effect) -> effect |> Option.map (fun found -> name, found))
            |> Map.ofList

        let opens = busSeen |> List.choose (fun (at, _, effect) -> effect |> Option.map (fun _ -> at, 0, 1))

        let gone =
            busSeen
            |> List.choose (fun (at, name, effect) ->
                match effect, Map.tryFind name effects with
                | None, Some found -> Map.tryFind found fades |> Option.map (fun fade -> at + fade)
                | Some _, _
                | None, None -> None)

        let busSteps = opens @ (gone |> List.map (fun at -> at, 1, -1)) |> List.sort
        let busPeak = busSteps |> List.scan (fun running (_, _, step) -> running + step) 0 |> List.max
        max peak 1, busPeak, List.fold max 0L (removals @ gone)

    /// <summary>
    /// Renders a compiled score offline through the engine.
    /// </summary>
    /// <param name="tail">The seconds rendered after the last instance is removed, for an echo or a hall to die away.</param>
    /// <param name="compiled">The compiled score.</param>
    /// <returns>The samples of the mix, or why it was not rendered.</returns>
    /// <remarks>
    /// The engine gets as many voices as instances sound at once, so none is stolen; its call length is 512 samples; the length rendered is the sample of the last removal (a release sample plus the fade of the sound's release) plus the tail.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck
    /// let samples = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.tempo 120.0&lt;bpm&gt; |> Score.compile 8000&lt;Hz&gt; |> Result.map (Score.render 0.1&lt;s&gt;)
    /// </code>
    /// </example>
    let render tail compiled =
        let hertz = compiled.Rate / 1<Hz>

        match Fonia.Primitives.SampleRate.create hertz with
        | Error _ -> Error(OfflineFault.RateRefused hertz)
        | Ok sampleRate ->
            match Fonia.Primitives.Duration.samples sampleRate (tail / 1.0<s>), fadesOf sampleRate compiled.Sounds with
            | Error fault, _ -> Error(OfflineFault.TailRefused fault)
            | Ok _, Error faults -> Error(OfflineFault.EngineRefused(Fonia.Engine.DefinitionsNotMade faults))
            | Ok tailSamples, Ok fades ->
                let voices, buses, removed = spanOf fades compiled
                let total = removed + tailSamples / 1L<Fonia.Primitives.sample>

                match total > int64 System.Int32.MaxValue with
                | true -> Error(OfflineFault.LengthBeyondRange total)
                | false ->
                    Old.renderWithBuses hertz voices buses (defaultRelease / 1.0<s>) 512 compiled.Sounds compiled.Events (int total)
                    |> Result.map fst
                    |> Result.mapError OfflineFault.EngineRefused

    /// <summary>
    /// Makes the engine a compiled score plays on, with its events entered, and the samples to play.
    /// </summary>
    /// <param name="tail">The seconds played after the last instance is removed, for an echo or a hall to die away.</param>
    /// <param name="compiled">The compiled score.</param>
    /// <returns>The engine, the number of samples to play and the rate, or why not.</returns>
    /// <remarks>
    /// The same engine, voices, buses, release and length as `render` makes, so that what is played is the samples `render` returns, bit for bit, whatever the cut into blocks.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck
    /// let ready = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.tempo 120.0&lt;bpm&gt; |> Score.compile 48000&lt;Hz&gt; |> Result.bind (Score.prepare 0.1&lt;s&gt;)
    /// </code>
    /// </example>
    let prepare tail compiled =
        let hertz = compiled.Rate / 1<Hz>

        match Fonia.Primitives.SampleRate.create hertz with
        | Error _ -> Error(OfflineFault.RateRefused hertz)
        | Ok sampleRate ->
            match Fonia.Primitives.Duration.samples sampleRate (tail / 1.0<s>), fadesOf sampleRate compiled.Sounds with
            | Error fault, _ -> Error(OfflineFault.TailRefused fault)
            | Ok _, Error faults -> Error(OfflineFault.EngineRefused(Fonia.Engine.DefinitionsNotMade faults))
            | Ok tailSamples, Ok fades ->
                let voices, buses, removed = spanOf fades compiled
                let total = removed + tailSamples / 1L<Fonia.Primitives.sample>

                match total > int64 System.Int32.MaxValue with
                | true -> Error(OfflineFault.LengthBeyondRange total)
                | false ->
                    Old.definitions hertz compiled.Sounds
                    |> Result.mapError (Fonia.Engine.DefinitionsNotMade >> OfflineFault.EngineRefused)
                    |> Result.bind (fun made ->
                        Fonia.Engine.Engine.create hertz voices (defaultRelease / 1.0<s>) made
                        |> Result.mapError (Fonia.Engine.EngineNotMade >> OfflineFault.EngineRefused)
                        |> Result.bind (fun engine ->
                            Fonia.Engine.Engine.withBusCapacity buses engine
                            |> Result.mapError (Fonia.Engine.BusesNotMade >> OfflineFault.EngineRefused)))
                    |> Result.bind (fun engine ->
                        Old.scheduleChecked engine compiled.Events
                        |> Result.mapError (Fonia.Engine.EventsRefused >> OfflineFault.EngineRefused)
                        |> Result.map (fun scheduled -> Fonia.Engine.Engine.enter scheduled engine, int total, hertz))
