module Fonia.Device.Tests.AdmissionSupport

open System
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Effects
open Fonia.Device
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport

/// <summary>
/// A tone of a pitch port and a level port, rising and falling.
/// </summary>
/// <param name="pitch">The pitch before an event sets it.</param>
/// <param name="rise">The samples of the rise.</param>
/// <param name="ending">The sample the fall ends at.</param>
/// <returns>The patch.</returns>
let private toneOf pitch rise ending =
    Synth.sineAt (Synth.parameter "pitch" Frequency pitch)
    |> Synth.envelope [ Synth.straight 0.0 (float rise / 48000.0) 0.0 1.0; Synth.straight (float rise / 48000.0) (float ending / 48000.0) 1.0 0.0 ]
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// A tone with an echo, which has a tail after its fall.
/// </summary>
/// <returns>The patch.</returns>
let private echoedOf () =
    Synth.sine (Synth.hertz 880.0)
    |> Synth.envelope [ Synth.straight 0.0 (float 2400 / 48000.0) 1.0 0.0 ]
    |> Echo.echo (float 2000 / 48000.0) 0.5
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// The sounds of the piece: four identities and a second version of the last.
/// </summary>
/// <returns>The written definitions.</returns>
let written () =
    [ Score.definition 1 1 0.05 (toneOf 440.0 240 24000)
      Score.definition 2 1 0.03 (toneOf 550.0 120 12000)
      Score.definition 3 1 0.025 (echoedOf ())
      Score.definition 4 1 0.04 (toneOf 330.0 480 30000)
      Score.definition 4 2 0.02 (toneOf 660.0 60 6000) ]

/// <summary>
/// The compiled definitions of the piece, each by itself.
/// </summary>
/// <returns>The definitions in the order of their keys.</returns>
let compiled () =
    match Score.definitions 48000 (written ()) with
    | Ok made -> Definitions.toList made
    | Error faults -> failwith $"the definitions of the test did not compile: %A{faults}"

/// <summary>
/// The key of a definition.
/// </summary>
/// <param name="id">The identity.</param>
/// <param name="version">The version.</param>
/// <returns>The key.</returns>
let keyOf id version =
    { DefinitionKey.Id = DefinitionId id
      Version = version }

/// <summary>
/// A set of definitions held together.
/// </summary>
/// <param name="definitions">The definitions.</param>
/// <returns>The definitions.</returns>
let heldTogether definitions =
    definitions
    |> List.fold
        (fun held each ->
            match Definitions.register each held with
            | Ok registered -> registered
            | Error fault -> failwith $"a key of the test is there twice: %A{fault}")
        Definitions.empty

/// <summary>
/// An engine of the given definitions, eight voices and a steal fade of 480 samples.
/// </summary>
/// <param name="definitions">The definitions.</param>
/// <returns>The engine at sample zero.</returns>
let engineHolding definitions =
    match Engine.create 48000 8 (secondsAt48000 480) (heldTogether definitions) with
    | Ok made -> made
    | Error refused -> failwith $"the engine of the test was refused: %A{refused}"

/// <summary>
/// The events of the piece, in their total order, each sample shifted by a pre-roll.
/// </summary>
/// <param name="preroll">The samples every event is shifted by.</param>
/// <returns>The events: two starts at one sample, a set and a ramp at one sample, a start of the third identity, a start of the fourth, a release together with a replace, a start that takes the replaced version, and three releases.</returns>
let pieceAfter preroll =
    [ ev (preroll + 0L) 1L (Score.start 1 1 [ "pitch", 440.0 ])
      ev (preroll + 0L) 2L (Score.start 2 2 [ "pitch", 550.0; "level", 0.5 ])
      ev (preroll + 4800L) 3L (Score.start 3 3 [])
      ev (preroll + 6000L) 4L (Score.set 1 "pitch" 500.0)
      ev (preroll + 6000L) 5L (Score.ramp 2 "pitch" 700.0 3000L<sample>)
      ev (preroll + 9000L) 6L (Score.start 4 4 [ "pitch", 330.0 ])
      ev (preroll + 12000L) 7L (Score.release 1)
      ev (preroll + 12000L) 8L (ReplaceDefinition(DefinitionId 4L, keyOf 4L 2))
      ev (preroll + 14000L) 9L (Score.start 4 5 [ "pitch", 880.0 ])
      ev (preroll + 20000L) 10L (Score.release 2)
      ev (preroll + 22000L) 11L (Score.release 3)
      ev (preroll + 24000L) 12L (Score.release 4)
      ev (preroll + 25000L) 13L (Score.release 5) ]

/// <summary>
/// The piece without a pre-roll.
/// </summary>
/// <returns>The events.</returns>
let piece () = pieceAfter 0L

/// <summary>
/// The lowest key written for an identity, which is the version a start takes until a replace.
/// </summary>
/// <param name="identity">The identity.</param>
/// <returns>The key.</returns>
let private lowestOf identity =
    compiled ()
    |> List.map _.Named
    |> List.filter (fun key -> key.Id = identity)
    |> List.head

/// <summary>
/// The keys a set of events needs to be applied: the version a start takes for each identity it starts, and for a replace the identity's lowest version and the one it names.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>The keys, each once.</returns>
let neededBy events =
    events
    |> List.collect (fun scheduled ->
        match scheduled.Event with
        | StartInstance(identity, _, _) -> [ lowestOf identity ]
        | ReplaceDefinition(identity, key) -> [ lowestOf identity; key ]
        | _ -> [])
    |> List.distinct

/// <summary>
/// The compiled definitions with the given keys.
/// </summary>
/// <param name="keys">The keys.</param>
/// <returns>The definitions.</returns>
let definitionsOfKeys keys =
    compiled () |> List.filter (fun each -> List.contains each.Named keys)

/// <summary>
/// The compiled definitions the keys do not name.
/// </summary>
/// <param name="keys">The keys.</param>
/// <returns>The rest of the definitions.</returns>
let definitionsBesides keys =
    compiled () |> List.filter (fun each -> not (List.contains each.Named keys))

/// <summary>
/// An admission of definitions for the piece's engine and a call of the given length, which must be made.
/// </summary>
/// <param name="length">The most samples a call may have.</param>
/// <param name="definitions">The definitions.</param>
/// <returns>The admission.</returns>
let admissionOf length definitions =
    match Admission.make (SampleRate.create 48000 |> Result.defaultWith (fun fault -> failwith $"%A{fault}")) length definitions with
    | Ok made -> made
    | Error fault -> failwith $"the admission of the test was refused: %A{fault}"

/// <summary>
/// What a run of turns gave.
/// </summary>
type Run =
    {
        /// <summary>The samples of every turn, one after the other.</summary>
        RunSamples: float32[]
        /// <summary>The entries of every turn, admissions included, in order.</summary>
        RunEntries: Entry<DefinitionKey, Reason> list
        /// <summary>The engine at the end.</summary>
        RunEnded: Engine
    }

/// <summary>
/// Goes through turns of one block size, taking what arrives at the start of each, until the samples are rendered.
/// </summary>
/// <param name="largest">The largest block, which is also the call length the lent buffers were made for.</param>
/// <param name="total">The samples to render.</param>
/// <param name="arrivalsAt">What arrives at the start of the turn with a number, oldest first.</param>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine at the start.</param>
/// <returns>The run.</returns>
let drive largest total arrivalsAt lent engine =
    let block = Memory<float32>(Array.zeroCreate<float32> largest)
    let samples = Array.zeroCreate<float32> total

    let rec go turn rendered entries lent engine =
        match rendered >= total with
        | true ->
            { RunSamples = samples
              RunEntries = List.concat (List.rev entries)
              RunEnded = engine }
        | false ->
            let struct (entered, lentNow, admitted) = RenderLoop.arrive (arrivalsAt turn) engine lent

            match RenderLoop.turn lentNow largest block (total - rendered) [] entered with
            | Error fault -> failwith $"a turn was refused: %A{fault}"
            | Ok made ->
                block.Span.Slice(0, made.Written).CopyTo(Span<float32>(samples, rendered, made.Written))
                let recorded = RenderLoop.recording admitted made.Recorded
                go (turn + 1) (rendered + made.Written) (recorded.Entries :: entries) lentNow made.Next

    go 0 0 [] lent engine

/// <summary>
/// Whether an entry records an admission, made or refused.
/// </summary>
/// <param name="entry">The entry.</param>
/// <returns>True for an admission entry.</returns>
let isAdmission entry =
    match entry with
    | Admitted _ -> true
    | AdmissionRefused _ -> true
    | Withdrew(_, _) -> true
    | Applied _ -> false
    | Refused(_, _) -> false
    | Stole(_, _) -> false
