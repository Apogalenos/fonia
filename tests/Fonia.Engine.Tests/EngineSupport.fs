module Fonia.Engine.Tests.EngineSupport

open System
open System.IO
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Effects
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.VoiceSupport
open Fonia.Render

/// <summary>
/// The engine's definitions of the specification.
/// </summary>
/// <returns>The definitions, which must be made.</returns>
let definitions () =
    match Score.definitions 48000 (ReferenceDefinitions.written ()) with
    | Ok made -> made
    | Error faults -> failwith $"the definitions of the test did not compile: %A{faults}"

/// <summary>
/// An engine of the specification's definitions, which must be made.
/// </summary>
/// <param name="voices">The capacity.</param>
/// <param name="fade">The samples of a steal's fade.</param>
/// <returns>The engine at sample zero.</returns>
let engineOf voices fade =
    match Engine.create 48000 voices (ScoreSupport.secondsAt48000 fade) (definitions ()) with
    | Ok made -> made
    | Error refused -> failwith $"the engine of the test was refused: %A{refused}"

/// <summary>
/// The engine a script is played on: what it delivers, its capacity and its steal fade.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The engine.</returns>
let engineForScript script =
    match Engine.createDelivering script.ScriptDelivery 48000 script.ScriptCapacity (ScoreSupport.secondsAt48000 (int (script.ScriptFade / 1L<sample>))) (definitions ()) with
    | Ok made -> made
    | Error refused -> failwith $"the engine of the test was refused: %A{refused}"

/// <summary>
/// The buffers lent to the calls of a test, with stores for twenty-four ranges, which must be made.
/// </summary>
/// <param name="length">The longest call.</param>
/// <param name="engine">The engine.</param>
/// <returns>The buffers.</returns>
let lentFor length engine =
    match Lent.make length 24 engine with
    | Ok made -> made
    | Error refused -> failwith $"the buffers of the test were refused: %A{refused}"

/// <summary>
/// The key a label of the stored scripts stands for.
/// </summary>
/// <param name="definition">The definition's number.</param>
/// <param name="label">The label.</param>
/// <returns>The key.</returns>
let keyOfLabel definition label =
    match label with
    | "tone2" -> { DefinitionKey.Id = DefinitionId definition; Version = 2 }
    | other -> failwith $"a label the test does not know: {other}"

/// <summary>
/// The label of a definition's key, as the stored journals write it.
/// </summary>
/// <param name="key">The key.</param>
/// <returns>The label.</returns>
let labelOf key =
    match key.Id, key.Version with
    | _, 2 -> "tone2"
    | DefinitionId 1L, 1 -> "tone"
    | DefinitionId 3L, 1 -> "echoed"
    | other -> failwith $"a definition the test does not know: %A{other}"

/// <summary>
/// The word a reason is written as in a stored journal.
/// </summary>
/// <param name="reason">The reason.</param>
/// <returns>The word.</returns>
let reasonText reason =
    match reason with
    | Reason.UnknownInstance -> "unknown-instance"
    | Reason.UnknownParameter -> "unknown-parameter"
    | Reason.OutOfRange -> "out-of-range"
    | Reason.DuplicateIdentity -> "duplicate-identity"
    | Reason.UnknownDefinition -> "unknown-definition"
    | Reason.NotSounding -> "not-sounding"
    | Reason.GhostsFull -> "ghosts-full"
    | Reason.Unplaceable -> "unplaceable"
    | Reason.WrongUnit -> "wrong-unit"
    | Reason.RevisionMissing -> "revision-missing"
    | Reason.RevisionDiffers -> "revision-differs"
    | Reason.FlowRefused -> "flow-refused"
    | Reason.UnknownBus -> "unknown-bus"
    | Reason.DuplicateBus -> "duplicate-bus"
    | Reason.BusesFull -> "buses-full"
    | Reason.NotABusEffect -> "not-a-bus-effect"
    | Reason.BusInUse -> "bus-in-use"
    | Reason.BusNotSounding -> "bus-not-sounding"
    | Reason.RoutedPlaced -> "routed-placed"
    | Reason.NotDrivable -> "not-drivable"
    | Reason.LayerKindDiffers -> "layer-kind-differs"
    | Reason.UnknownLayer -> "unknown-layer"

/// <summary>
/// The kind, the sequence number and the fields of an event, as a line of a journal writes them.
/// </summary>
/// <param name="landed">The event as it was applied.</param>
/// <returns>The kind and sequence number, then the fields.</returns>
let private partsOf landed =
    let words = (describe (fun key -> labelOf key) landed.Effective).Split ' ' |> List.ofArray

    match words with
    | _ :: kind :: sequence :: _ :: fields -> [ kind; sequence ], fields
    | other -> failwith $"a described event is not understood: %A{other}"

/// <summary>
/// An entry of a journal as the line the stored files write.
/// </summary>
/// <param name="asked">Which sample is written as the requested one: the one the caller asked for, or the effective one (as a replay asks).</param>
/// <param name="entry">The entry.</param>
/// <returns>The line.</returns>
let lineOf asked entry =
    let samples landed =
        let requested = if asked then landed.Requested else landed.Effective.At
        [ string (requested / 1L<sample>); string (landed.Effective.At / 1L<sample>) ]

    match entry with
    | Applied landed ->
        let head, fields = partsOf landed
        String.Join(' ', [ "applied" ] @ head @ samples landed @ fields)
    | Refused(landed, reason) ->
        let head, fields = partsOf landed
        String.Join(' ', [ "refused"; reasonText reason ] @ head @ samples landed @ fields)
    | Stole(sequence, steal) ->
        $"stole {numberOf steal.Victim} {sequence} {steal.StolenAt / 1L<sample>} {steal.RemovedAt / 1L<sample>}"
    | Admitted keys -> String.Join(' ', "admitted" :: (keys |> List.map labelOf))
    | AdmissionRefused key -> $"admission-refused {labelOf key}"
    | Withdrew(sequence, dropped) -> $"withdrew {sequence} {List.length dropped}"

/// <summary>
/// A line of a journal with the arguments of a start in the order of their names.
/// </summary>
/// <param name="line">The line.</param>
/// <returns>The line; an event holds its arguments as a map, which has no order of writing, so lines compare in the order of the names.</returns>
let byName line =
    let words = System.Text.RegularExpressions.Regex.Split(line, " ") |> List.ofArray
    let startAt = words |> List.tryFindIndex (fun word -> word = "start")

    let placedAt = words |> List.tryFindIndex (fun word -> word = "placed-start")

    match startAt, placedAt with
    | None, None -> line
    | Some index, _
    | None, Some index ->
        let headLength = if startAt.IsSome then index + 6 else index + 9
        let head, arguments = List.splitAt headLength words
        let pairs = arguments |> List.chunkBySize 2 |> List.sortBy List.head |> List.concat
        String.Join(' ', head @ pairs)

/// <summary>
/// What a run of commands gave.
/// </summary>
type Rendered =
    {
        /// <summary>The samples of every call, one after the other.</summary>
        Heard: float32[]
        /// <summary>The entries of every call, one after the other.</summary>
        Recorded: Entry<DefinitionKey, Reason> list
        /// <summary>The engine after the last command.</summary>
        Ended: Engine
    }

/// <summary>
/// One call that must be made.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="output">The array the samples are written into.</param>
/// <param name="offset">Where the call's first sample goes.</param>
/// <param name="count">The number of samples.</param>
/// <param name="engine">The engine.</param>
/// <returns>The next engine and the entries of the call.</returns>
let calledOnce lent output offset count engine =
    same true (offset + count <= Array.length output)

    match Advance.advance lent count (Memory<float32>(output, offset, count)) engine with
    | Ok(next, journal) -> next, journal.Entries
    | Error fault -> failwith $"a call of the test was refused: %A{fault}"

/// <summary>
/// Runs commands against an engine: each delivery enters the engine, each advance is one call.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine before the first command.</param>
/// <param name="commands">The commands in order.</param>
/// <returns>The samples, the entries and the last engine.</returns>
let play lent engine commands =
    let total =
        commands
        |> List.sumBy (fun command ->
            match command with
            | Advance length -> int (length / 1L<sample>)
            | Deliver _ -> 0)

    let output = Array.zeroCreate<float32> total

    let step (before, offset, entries) command =
        match command with
        | Deliver scheduled -> Engine.enter [ scheduled ] before, offset, entries
        | Advance length ->
            let count = int (length / 1L<sample>)
            let next, recorded = calledOnce lent output offset count before
            next, offset + count, entries @ recorded

    let ended, _, recorded = List.fold step (engine, 0, []) commands

    { Heard = output
      Recorded = recorded
      Ended = ended }

/// <summary>
/// The commands of a score all delivered first and then called in the given lengths.
/// </summary>
/// <param name="events">The events.</param>
/// <param name="lengths">The lengths of the calls, in samples.</param>
/// <returns>The commands.</returns>
let deliveredFirst events lengths =
    (events |> List.map Deliver) @ (lengths |> List.map (fun length -> Advance(int64 length * 1L<sample>)))

/// <summary>
/// The patterns of a block of numbers, so that a comparison is bit for bit.
/// </summary>
/// <param name="samples">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// The samples a stored file gave, from its bytes.
/// </summary>
/// <param name="stem">The name of the stored files without their extension, such as score-chord.</param>
/// <returns>The samples.</returns>
let storedSamplesIn stem =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"{stem}.samples"))
    Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

/// <summary>
/// The journal a stored file gave, line by line.
/// </summary>
/// <param name="stem">The name of the stored files without their extension, such as score-chord.</param>
/// <returns>The lines.</returns>
let storedJournalIn stem =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"{stem}.journal")) |> List.ofArray

/// <summary>
/// The samples a stored score gave, from their bytes.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The samples.</returns>
let storedSamplesOf name = storedSamplesIn $"score-{name}"

/// <summary>
/// The journal a stored score gave, line by line.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The lines.</returns>
let storedJournalOf name = storedJournalIn $"score-{name}"

/// <summary>
/// The first place where two blocks of samples differ, or that they do not.
/// </summary>
/// <param name="expected">The samples the reference gave.</param>
/// <param name="actual">The samples the engine gave.</param>
let sameSamples expected actual =
    let wanted = patternsOf expected
    let got = patternsOf actual
    same (Array.length wanted) (Array.length got)

    match Array.tryFindIndex id (Array.map2 (<>) wanted got) with
    | Some index -> Assert.Fail $"the sample {index} is {got[index]:x8} but the reference gave {wanted[index]:x8}"
    | None -> ()

/// <summary>
/// The length of a stored script's calls added up.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The samples.</returns>
let totalOf script =
    script.ScriptCommands
    |> List.sumBy (fun command ->
        match command with
        | Advance length -> int (length / 1L<sample>)
        | Deliver _ -> 0)

/// <summary>
/// What an engine holds, as plain facts that compare by content: the clock, the pending events, the version each definition starts with, and for each instance its identity, definition version, start, life, the sources of its ports and its level, and the clock of its state.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The facts.</returns>
let factsOf engine =
    Engine.clock engine,
    Pending.toList (Engine.pending engine),
    [ for number in 1L .. 3L -> Engine.current (DefinitionId number) engine ],
    VoiceTable.instances (Engine.table engine)
    |> List.map (fun one ->
        numberOf one.Identity,
        one.DefinedBy,
        one.StartedAt,
        one.Life,
        Sounding.sources one.State,
        Sounding.level one.State,
        State.clock (Sounding.state one.State))

/// <summary>
/// What an engine would sound next: the next samples of a call, from the engine as it is.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine, which is not changed.</param>
/// <returns>The patterns of the next 1500 samples.</returns>
let futureOf lent engine =
    let output = Array.zeroCreate<float32> 1500
    calledOnce lent output 0 1500 engine |> ignore
    patternsOf output
