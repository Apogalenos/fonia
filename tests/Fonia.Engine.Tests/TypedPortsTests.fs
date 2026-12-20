module Fonia.Engine.Tests.TypedPortsTests

open System
open System.Diagnostics
open System.IO
open Xunit
open Fonia.Tests
open Fonia.Primitives
open Fonia.Patch
open Fonia.Flow
open Fonia.Engine
open Fonia.Synth
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// The ports a sound hands out, as a user writes the record.
/// </summary>
type Lead =
    {
        /// The pitch, in hertz.
        Pitch: Port<hertz>
        /// The level, with no unit.
        Level: Port<1>
    }

let private lead =
    Score.declare
        7
        3
        0.05
        (Synth.sineAt (Synth.parameter "pitch" Frequency 440.0) |> Synth.ringModulate (Synth.parameter "level" Level 1.0))
        (fun key -> { Pitch = Port.hertz key "pitch"; Level = Port.dimensionless key "level" })

let private definition = fst lead

let private ports = snd lead

let private voice = 5

let private light =
    [ Score.atSecond 0.0 (Score.start 7 voice [])
      Score.sendFlow ports.Pitch voice Base (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth) |> Score.atSecond 0.01
      Score.sendFlow ports.Pitch voice (Modulation(LayerName "vibrato")) (Flow.sine (hertz 6.0) |> Flow.scale (hertz 4.0)) |> Score.atSecond 0.02
      Score.sendFlow ports.Level voice Base (Flow.fromNow 0.5 (seconds 0.02) Ease.linear) |> Score.atSecond 0.03
      Score.atSecond 0.1 (Score.release voice) ]

let private heavy =
    let stamp = Stamped(DefinitionId 7L, 3)
    let pitch = ParameterName "pitch"
    let flow unit = Flow.expressionIn unit

    [ Score.atSecond 0.0 (Score.start 7 voice [])
      Score.atSecond 0.01 (SendFlow(InstanceId 5L, pitch, Base, flow UnitName.hertz (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth), InHertz, stamp))
      Score.atSecond
          0.02
          (SendFlow(InstanceId 5L, pitch, Modulation(LayerName "vibrato"), flow UnitName.hertz (Flow.sine (hertz 6.0) |> Flow.scale (hertz 4.0)), InHertz, stamp))
      Score.atSecond
          0.03
          (SendFlow(InstanceId 5L, ParameterName "level", Base, flow UnitName.dimensionless (Flow.fromNow 0.5 (seconds 0.02) Ease.linear), NoUnit, stamp))
      Score.atSecond 0.1 (Score.release voice) ]

/// <summary>
/// The light form and the heavy form are one score: they render the same samples and the same journal, the flows are applied, nothing is refused, and the sound is not silent.
/// </summary>
[<Fact>]
let ``the light form of a flow sent to a typed port is the heavy form`` () =
    let render events = Score.render 48000 4 0.01 4096 [ definition ] events 6000

    match render light, render heavy with
    | Ok(samples, journal), Ok(again, heavyJournal) ->
        sameSamples again samples
        same (heavyJournal.Entries |> List.map (lineOf true)) (journal.Entries |> List.map (lineOf true))
        same [] (Score.refusals journal)
        same 3 (journal.Entries |> List.filter (fun entry -> match entry with Applied landed -> (match landed.Effective.Event with SendFlow _ -> true | _ -> false) | _ -> false) |> List.length)
        same true (samples |> Array.exists (fun sample -> sample <> 0.0f))
    | other -> Assert.Fail $"the scores were not rendered: %A{other}"

/// <summary>
/// The ports a definition hands out carry its key and revision: an event built from them is stamped with both, and a score checked against the engine finds no refusal.
/// </summary>
[<Fact>]
let ``the ports handed out carry the key and the revision and a score of them validates`` () =
    same (Stamped(DefinitionId 7L, 3)) (Port.stamp ports.Pitch)
    same (ParameterName "level") (Port.parameter ports.Level)
    same InHertz (Port.unitKind ports.Pitch)
    same NoUnit (Port.unitKind ports.Level)

    let checkedAgainst events =
        Score.definitions 48000 [ definition ]
        |> Result.bind (fun made -> Engine.create 48000 4 0.01 made |> Result.mapError (fun _ -> []))
        |> Result.bind (fun engine ->
            Score.schedule (Engine.rate engine) events
            |> Result.mapError (fun _ -> [])
            |> Result.map (Score.validate engine))

    same (Ok []) (checkedAgainst light)

    let mistaken =
        [ Score.atSecond 0.0 (Score.start 7 voice [])
          Score.atSecond 0.01 (Score.sendFlow (Port.hertz { DefinitionKey.Id = DefinitionId 7L; Version = 3 } "ptch") voice Base (Flow.constant (hertz 1.0)))
          Score.atSecond 0.02 (Score.sendFlow (Port.seconds { DefinitionKey.Id = DefinitionId 7L; Version = 3 } "pitch") voice Base (Flow.constant (seconds 1.0)))
          Score.atSecond 0.03 (Score.sendFlow (Port.hertz { DefinitionKey.Id = DefinitionId 7L; Version = 2 } "pitch") voice Base (Flow.constant (hertz 1.0))) ]

    match checkedAgainst mistaken with
    | Ok refusals ->
        same
            [ PortRefused(PortNotDeclared(2L, { DefinitionKey.Id = DefinitionId 7L; Version = 3 }, ParameterName "ptch"))
              PortRefused(PortUnitDiffers(3L, ParameterName "pitch", InHertz, UnitKind.InSeconds))
              PortRefused(RevisionNotThatOfInstance(4L, ParameterName "pitch", Stamped(DefinitionId 7L, 2), { DefinitionKey.Id = DefinitionId 7L; Version = 3 })) ]
            refusals
    | Error _ -> Assert.Fail "the score was not made"

/// <summary>
/// A render goes on without an event it cannot apply, and `Score.refusals` gives the refused events with their typed reasons: on the stored score of refusals each refused entry of the journal comes back, in order, with its reason.
/// </summary>
[<Fact>]
let ``refusals of a render are the refused entries of its journal with their reasons`` () =
    let script = ScriptReader.read keyOfLabel "refusals"

    match
        Score.render
            script.ScriptRate
            script.ScriptCapacity
            (float (script.ScriptFade / 1L<sample>) / 48000.0)
            4096
            (written ())
            (WrittenScores.allByName |> Map.find "refusals")
            (totalOf script)
    with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(_, journal) ->
        let found = Score.refusals journal |> List.map (fun (scheduled, reason) -> scheduled.Sequence, reasonText reason)

        let stored =
            storedJournalOf "refusals"
            |> List.choose (fun line ->
                match line.Split ' ' with
                | [| "refused"; reason; _; sequence; _ |] -> Some(int64 sequence, reason)
                | parts when parts.Length > 4 && parts[0] = "refused" -> Some(int64 parts[3], parts[1])
                | _ -> None)

        same stored found
        same true (not (List.isEmpty found))

/// <summary>
/// Runs a script of the fsharp interpreter against the built assemblies and gives its exit code and its output.
/// </summary>
/// <param name="script">The name of a script copied beside the test assembly.</param>
/// <returns>The exit code and the standard output and error.</returns>
let private interpret script =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(directory, "negative", script)
    let arguments = $"fsi --quiet --lib:\"{directory}\" \"{path}\""

    ChildRun.run script "dotnet" arguments directory [] 120

/// <summary>
/// The mistakes of a flow sent to a typed port, each alone in a script, are each refused by the compiler: three for a unit, one for a name that does not exist.
/// </summary>
/// <remarks>
/// A script is run by the interpreter against the built assemblies. The same lines with the units and the name right are accepted, so the refusals are for the unit and the name and for nothing else.
/// </remarks>
[<Fact>]
let ``a flow of another unit and a port that does not exist are refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "mistakes.fsx"))
    let header = lines |> Array.take 19
    let mistakes = lines |> Array.skip 19 |> Array.filter (fun line -> line.StartsWith "let ")
    same 4 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        let expected = if index = 3 then "error FS0039" else "error FS0001"
        same (true, true) (code <> 0, output.Contains expected))

    let code, output = interpret "accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))

/// <summary>
/// The gain of an instance as a whole cannot be given a parameter source, so a flow or a layer cannot be put there; the same line with the gain's own type is accepted.
/// </summary>
/// <remarks>
/// A script is run by the interpreter against the built assemblies, as in the test above. The mistake is the type of the gain, `VoiceGain`, which has the held value and the fade and no other case.
/// </remarks>
[<Fact>]
let ``the gain of an instance as a whole cannot be built from a parameter source`` () =
    let code, output = interpret "gain-mistake.fsx"
    same (true, true) (code <> 0, output.Contains "error FS0001")

    let code, output = interpret "gain-accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
