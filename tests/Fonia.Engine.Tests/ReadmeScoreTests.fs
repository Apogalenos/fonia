module Fonia.Engine.Tests.ReadmeScoreTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Engine
open Fonia.Engine.Tests.ReadmeScore

/// <summary>
/// The README's score rendered with a call length of the test's choosing.
/// </summary>
/// <param name="callLength">The samples of each call.</param>
/// <returns>The samples and the journal, which must be rendered.</returns>
let private renderedAt callLength =
    match Score.render 48000 4 0.01 callLength definitions melody 30000 with
    | Ok both -> both
    | Error fault -> failwith $"the README's score was not rendered: %A{fault}"

/// <summary>
/// The lines of a journal as the stored files write them.
/// </summary>
/// <param name="journal">The journal.</param>
/// <returns>The lines, each with the arguments of a start in the order of their names.</returns>
let private linesOf journal =
    journal.Entries
    |> List.map (EngineSupport.lineOf true >> EngineSupport.byName)

/// <summary>
/// The README's score gives the samples and the journal that an independent evaluation stored, at several lengths of call.
/// </summary>
/// <param name="callLength">The samples of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(777)>]
[<InlineData(4096)>]
[<InlineData(30000)>]
let ``the score of the README gives the stored samples and journal at any length of call`` callLength =
    let heard, journal = renderedAt callLength
    EngineSupport.sameSamples (EngineSupport.storedSamplesIn "example-melody") heard

    EventSupport.same
        (EngineSupport.storedJournalIn "example-melody" |> List.map EngineSupport.byName)
        (linesOf journal)

/// <summary>
/// The hash of the README's samples is the stored hash of the independent evaluation.
/// </summary>
[<Fact>]
let ``the score of the README gives the stored hash`` () =
    let heard, _ = renderedAt 4096

    let hash =
        heard
        |> Array.collect BitConverter.GetBytes
        |> SHA256.HashData
        |> Convert.ToHexStringLower

    let stored =
        File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "example-melody.sha256"))

    EventSupport.same (stored.Trim()) hash

/// <summary>
/// The README's events are the events of the stored script, value for value.
/// </summary>
[<Fact>]
let ``the score of the README is the events of its stored script`` () =
    let expected = ScriptReader.readStem EngineSupport.keyOfLabel "example-melody" |> ScriptReader.delivered
    let scheduled = ScoreSupport.scheduled melody
    let text = ScriptReader.describe (fun key -> $"{key.Version}")
    EventSupport.same (List.map text expected) (List.map text scheduled)
    EventSupport.same (List.map _.Sequence expected) (List.map _.Sequence scheduled)
    EventSupport.same (List.map _.At expected) (List.map _.At scheduled)

/// <summary>
/// The README's score sounds, and is silent once the last note's release has faded.
/// </summary>
[<Fact>]
let ``the score of the README sounds and falls silent after the last release`` () =
    let heard, _ = renderedAt 4096
    EventSupport.same true (heard |> Array.exists (fun sample -> abs sample > 0.1f))
    EventSupport.same true (heard[24960..] |> Array.forall (fun sample -> sample = 0.0f))

/// <summary>
/// The faults of a score are in the one result: the README's score with a refused release time returns the fault and no samples.
/// </summary>
[<Fact>]
let ``the score of the README with a release of no samples returns the fault of the definition`` () =
    match Score.render 48000 4 0.01 4096 [ Score.definition 4 1 0.0 voice ] melody 30000 with
    | Error(DefinitionsNotMade [ ReleaseTimeRefused(key, _) ]) -> EventSupport.same 4L (match key.Id with DefinitionId number -> number)
    | other -> Assert.Fail $"the release time was not refused: %A{other}"
