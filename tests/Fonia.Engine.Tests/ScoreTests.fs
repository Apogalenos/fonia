module Fonia.Engine.Tests.ScoreTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport
open Fonia.Engine.Tests.ScriptReader

/// <summary>
/// The arguments of a start as the engine holds them.
/// </summary>
/// <param name="pairs">Names with single-precision values.</param>
/// <returns>The map.</returns>
let private argumentsOf pairs =
    pairs |> List.map (fun (name, value) -> ParameterName name, value) |> Map.ofList

/// <summary>
/// A start with a pitch and a level is the engine's start event with those values as single-precision numbers.
/// </summary>
[<Fact>]
let ``a start equals the start event built by hand`` () =
    same
        (StartInstance(DefinitionId 1L, InstanceId 2L, argumentsOf [ "pitch", 220.0f; "level", 0.5f ]))
        (Score.start 1 2 [ "pitch", 220.0; "level", 0.5 ])

/// <summary>
/// A start with nothing to say about its parameters has an empty map, and a repeated name keeps the last value.
/// </summary>
[<Fact>]
let ``a start with no arguments has none and the last value of a repeated name wins`` () =
    same (StartInstance(DefinitionId 3L, InstanceId 1L, Map.empty)) (Score.start 3 1 [])
    same (StartInstance(DefinitionId 1L, InstanceId 1L, argumentsOf [ "pitch", 2.0f ])) (Score.start 1 1 [ "pitch", 1.0; "pitch", 2.0 ])

/// <summary>
/// A set, a ramp and a release equal the events built by hand.
/// </summary>
[<Fact>]
let ``a set, a ramp and a release equal the events built by hand`` () =
    same (SetParameter(InstanceId 4L, ParameterName "cutoff", 0.3f)) (Score.set 4 "cutoff" 0.3)
    same (RampParameter(InstanceId 4L, ParameterName "cutoff", 0.3f, 12000L<sample>)) (Score.ramp 4 "cutoff" 0.3 (samples 12000))
    same (ReleaseInstance(InstanceId 9L)) (Score.release 9)

/// <summary>
/// A replacement names a version of the same definition.
/// </summary>
[<Fact>]
let ``a replace equals the replace event that carries the key of the new version`` () =
    same (ReplaceDefinition(DefinitionId 7L, keyOf 7 3)) (Score.replace 7 3)

/// <summary>
/// Plain numbers are narrowed once: the nearest single, and an infinity or not a number stays one for the engine to refuse.
/// </summary>
[<Fact>]
let ``a value is narrowed once to a single and one beyond the range becomes an infinity`` () =
    same (SetParameter(InstanceId 1L, ParameterName "p", float32 0.1)) (Score.set 1 "p" 0.1)
    same (SetParameter(InstanceId 1L, ParameterName "p", infinityf)) (Score.set 1 "p" 1.0e300)
    same (SetParameter(InstanceId 1L, ParameterName "p", -infinityf)) (Score.set 1 "p" -infinity)

    match Score.set 1 "p" nan with
    | SetParameter(_, _, value) -> same true (Single.IsNaN value)
    | other -> Assert.Fail $"a set was expected: %A{other}"

/// <summary>
/// Plain whole numbers are widened to the engine's identities without change, a negative one included.
/// </summary>
[<Fact>]
let ``identities are widened without change at the edges of an int`` () =
    same (ReleaseInstance(InstanceId 2147483647L)) (Score.release Int32.MaxValue)
    same (ReleaseInstance(InstanceId -2147483648L)) (Score.release Int32.MinValue)
    same (ReleaseInstance(InstanceId 0L)) (Score.release 0)

/// <summary>
/// A timed event holds its sample and its event, and nothing else.
/// </summary>
[<Fact>]
let ``at pairs an event with its sample`` () =
    same { When = OnClock 480L<sample>; What = Direct(Score.release 1) } (Score.at (samples 480) (Score.release 1))

/// <summary>
/// An empty score has no events.
/// </summary>
[<Fact>]
let ``an empty list schedules nothing`` () = same true (List.isEmpty ((scheduled [])))

/// <summary>
/// A list in time order is numbered from one by position, and the order of ties is the order written.
/// </summary>
[<Fact>]
let ``a list in time order is numbered from one by position`` () =
    let written =
        [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 220.0 ])
          Score.at (samples 500) (Score.ramp 1 "cutoff" 0.3 (samples 250))
          Score.at (samples 500) (Score.release 2)
          Score.at (samples 500) (Score.set 1 "cutoff" 0.9)
          Score.at (samples 1000) (Score.release 1) ]

    same
        [ ev 0L 1L (Score.start 1 1 [ "pitch", 220.0 ])
          ev 500L 2L (Score.ramp 1 "cutoff" 0.3 (samples 250))
          ev 500L 3L (Score.release 2)
          ev 500L 4L (Score.set 1 "cutoff" 0.9)
          ev 1000L 5L (Score.release 1) ]
        (scheduled written)

/// <summary>
/// A list written out of time order is numbered by the rank of its time, so the numbers do not depend on how the list was written.
/// </summary>
[<Fact>]
let ``a list out of time order is numbered by the rank of its time`` () =
    same
        [ ev 0L 1L (Score.release 1); ev 10L 2L (Score.release 2); ev 10L 3L (Score.release 3); ev 20L 4L (Score.release 4) ]
        (scheduled
            [ Score.at (samples 20) (Score.release 4)
              Score.at (samples 10) (Score.release 2)
              Score.at (samples 0) (Score.release 1)
              Score.at (samples 10) (Score.release 3) ])

/// <summary>
/// One event is number one.
/// </summary>
[<Fact>]
let ``one event is numbered one`` () =
    same [ ev 77L 1L (Score.release 5) ] (scheduled [ Score.at (samples 77) (Score.release 5) ])

let private pool =
    [ Score.release 1
      Score.release 2
      Score.set 1 "pitch" 220.0
      Score.ramp 2 "level" 0.5 (samples 100)
      Score.start 1 3 [ "pitch", 330.0 ]
      Score.replace 1 2 ]

let private distinctTimesAndTheirPermutation =
    Gen.choose (0, 40)
    |> Gen.listOf
    |> Gen.map List.distinct
    |> Gen.bind (fun times ->
        Gen.listOfLength (List.length times) (Gen.elements pool)
        |> Gen.map (List.zip times >> List.map (fun (time, event) -> Score.at (samples time) event)))
    |> Gen.bind (fun written -> Gen.shuffle written |> Gen.map (fun mixed -> written, List.ofArray mixed))

/// <summary>
/// The generator reaches the empty score, one event and many.
/// </summary>
[<Fact>]
let ``the generator of scores reaches an empty score, one event and many`` () =
    let lengths = Gen.sample 2000 distinctTimesAndTheirPermutation |> Array.map (fst >> List.length)
    same true (lengths |> Array.contains 0)
    same true (lengths |> Array.contains 1)
    same true (lengths |> Array.exists (fun count -> count > 8))

/// <summary>
/// A permutation of events at different samples gives the same pending events.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a permuted list of events at different samples gives the same pending events`` () =
    Prop.forAll (Arb.fromGen distinctTimesAndTheirPermutation) (fun (written, mixed) ->
        scheduled written = scheduled mixed
        && Pending.ofList (scheduled written) = Pending.ofList (scheduled mixed))

/// <summary>
/// The numbers of a score are one to its length, in time order, and the same list gives the same values.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the numbers of a score run from one to its length in time order and the same list gives the same values`` () =
    Prop.forAll (Arb.fromGen (distinctTimesAndTheirPermutation |> Gen.map snd)) (fun written ->
        let placed = scheduled written
        List.map _.Sequence placed = [ 1L .. int64 (List.length written) ]
        && (placed |> List.pairwise |> List.forall (fun (before, after) -> before.At <= after.At))
        && placed = scheduled written)

/// <summary>
/// The definition a test writes by hand.
/// </summary>
[<Fact>]
let ``a written definition holds its key, its release and its patch`` () =
    let patch = toneLike ()

    same
        { WrittenKey = keyOf 1 1
          WrittenRelease = secondsAt48000 2400
          WrittenPatch = patch }
        (Score.definition 1 1 (secondsAt48000 2400) patch)

/// <summary>
/// The definitions of a compiled score are the plans compiled by hand, found by their keys.
/// </summary>
[<Fact>]
let ``written definitions make the engine's definitions with the plans compiled by hand`` () =
    let tone = toneLike ()
    let quiet = quietTone ()

    match Score.definitions 48000 [ Score.definition 1 1 (secondsAt48000 2400) tone; Score.definition 2 3 (secondsAt48000 1200) quiet ] with
    | Error faults -> Assert.Fail $"the definitions were refused: %A{faults}"
    | Ok made ->
        same 2 (Definitions.count made)

        match Definitions.find (keyOf 1 1) made, Definitions.find (keyOf 2 3) made with
        | Some first, Some second ->
            same (keyOf 1 1) first.Named
            same (ReleasePolicy.fadeOut (samples 2400)) (Ok first.Release)
            same (planOf 48000 tone) first.Compiled
            same (keyOf 2 3) second.Named
            same (ReleasePolicy.fadeOut (samples 1200)) (Ok second.Release)
            same (planOf 48000 quiet) second.Compiled
        | _ -> Assert.Fail "a definition was not found by its key"

/// <summary>
/// The ports of a made definition are the patch's, by name, with their defaults.
/// </summary>
[<Fact>]
let ``a definition made from a patch with ports lists those ports with their defaults`` () =
    match Score.definitions 48000 [ Score.definition 1 1 (secondsAt48000 2400) (toneLike ()) ] with
    | Error faults -> Assert.Fail $"the definition was refused: %A{faults}"
    | Ok made ->
        let ports = Definitions.find (keyOf 1 1) made |> Option.map (fun found -> Plan.ports found.Compiled)
        same (Some [ portSpec "level" Level 1.0f; portSpec "pitch" Frequency 440.0f ]) ports

/// <summary>
/// No definitions make no faults and an empty table.
/// </summary>
[<Fact>]
let ``no definitions make an empty table`` () =
    match Score.definitions 48000 [] with
    | Ok made -> same 0 (Definitions.count made)
    | Error faults -> Assert.Fail $"nothing was refused: %A{faults}"

/// <summary>
/// The faults of a patch, of a release and of a repeated key arrive together, each with its definition's key.
/// </summary>
[<Fact>]
let ``definitions that do not make give every fault at once`` () =
    let written =
        [ Score.definition 1 1 (secondsAt48000 2400) (faultyPatch ())
          Score.definition 2 1 (secondsAt48000 0) (quietTone ())
          Score.definition 3 1 (secondsAt48000 0) (faultyPatch ())
          Score.definition 4 1 (secondsAt48000 100) (quietTone ())
          Score.definition 4 1 (secondsAt48000 100) (quietTone ()) ]

    match Score.definitions 48000 written with
    | Ok _ -> Assert.Fail "definitions with faults were made"
    | Error faults ->
        let patchFaults key =
            faults
            |> List.collect (function
                | PatchRefused(found, errors) when found = key -> errors
                | _ -> [])

        let parameters key = patchFaults key |> List.filter (function ParameterRefused _ -> true | _ -> false) |> List.length
        let segments key = patchFaults key |> List.filter (function EnvelopeSegmentRefused _ -> true | _ -> false) |> List.length
        same 3 (parameters (keyOf 1 1))
        same 1 (segments (keyOf 1 1))
        same 3 (parameters (keyOf 3 1))
        same 1 (segments (keyOf 3 1))
        same 1 (faults |> List.filter (function ReleaseTimeRefused(found, DurationBelowOne _) -> found = keyOf 2 1 | _ -> false) |> List.length)
        same 1 (faults |> List.filter (function ReleaseTimeRefused(found, DurationBelowOne _) -> found = keyOf 3 1 | _ -> false) |> List.length)
        same [ KeyWrittenTwice(keyOf 4 1) ] (faults |> List.filter (function KeyWrittenTwice _ -> true | _ -> false))
        same 5 (List.length faults)

        let order =
            faults
            |> List.map (function
                | RenderRefused(found, _) -> "render", found
                | PatchRefused(found, _) -> "patch", found
                | ReleaseTimeRefused(found, _) -> "release", found
                | KeyWrittenTwice found -> "twice", found)

        same [ "patch", keyOf 1 1; "release", keyOf 2 1; "patch", keyOf 3 1; "release", keyOf 3 1; "twice", keyOf 4 1 ] order

/// <summary>
/// A rate the render draft refuses is reported against each definition, with no compile.
/// </summary>
[<Fact>]
let ``a rate that is refused is reported with the key of the definition`` () =
    match Score.definitions 0 [ Score.definition 5 2 (secondsAt48000 10) (quietTone ()) ] with
    | Error [ RenderRefused(found, [ RateRefused _ ]) ] -> same (keyOf 5 2) found
    | other -> Assert.Fail $"one refused rate was expected: %A{other}"

/// <summary>
/// The labels of the stored scripts mean the versions of the definition replaced.
/// </summary>
/// <param name="definition">The number of the definition replaced.</param>
/// <param name="label">The label of the definition that takes its place.</param>
/// <returns>The key of that version.</returns>
let private keyOfLabel definition label =
    match label with
    | "tone2" -> { DefinitionKey.Id = DefinitionId definition; Version = 2 }
    | other -> failwith $"a label the test does not know: {other}"

/// <summary>
/// How a replace's key is written in a compared line.
/// </summary>
/// <param name="key">The key.</param>
/// <returns>The version of the key.</returns>
let private versionText { DefinitionKey.Version = version } = $"v{version}"

/// <summary>
/// The reader reads each kind of line, values by their bits.
/// </summary>
[<Fact>]
let ``the script reader reads each kind of line by hand`` () =
    let script =
        parse
            keyOfLabel
            [ [ "engine"; "48000"; "8"; "480" ]
              [ "deliver"; "start"; "1"; "0"; "7"; "1"; "pitch"; "0x43dc0000"; "level"; "0x3f000000" ]
              [ "deliver"; "set"; "2"; "10"; "7"; "pitch"; "0x7fc00000" ]
              [ "deliver"; "ramp"; "3"; "20"; "7"; "level"; "0x3e800000"; "300" ]
              [ "advance"; "1000" ]
              [ "deliver"; "release"; "4"; "30"; "7" ]
              [ "deliver"; "replace"; "5"; "40"; "9"; "tone2" ] ]

    same 48000 script.ScriptRate
    same 8 script.ScriptCapacity
    same 480L<sample> script.ScriptFade

    same
        [ ev 0L 1L (StartInstance(DefinitionId 1L, InstanceId 7L, argumentsOf [ "pitch", 440.0f; "level", 0.5f ]))
          ev 20L 3L (RampParameter(InstanceId 7L, ParameterName "level", 0.25f, 300L<sample>))
          ev 30L 4L (ReleaseInstance(InstanceId 7L))
          ev 40L 5L (ReplaceDefinition(DefinitionId 9L, keyOf 9 2)) ]
        (delivered script |> List.filter (fun scheduled -> scheduled.Sequence <> 2L))

    match (delivered script |> List.item 1).Event with
    | SetParameter(InstanceId 7L, ParameterName "pitch", value) -> same true (Single.IsNaN value)
    | other -> Assert.Fail $"a set of a pitch was expected: %A{other}"

    same
        [ Deliver(ev 0L 1L (ReleaseInstance(InstanceId 1L))); Advance 1000L<sample> ]
        (parse keyOfLabel [ [ "engine"; "1"; "1"; "1" ]; [ "deliver"; "release"; "1"; "0"; "1" ]; [ "advance"; "1000" ] ]).ScriptCommands

let private storedNames =
    Directory.GetFiles(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes"), "score-*.script")
    |> Array.map (fun path -> (Path.GetFileNameWithoutExtension path)["score-".Length ..])
    |> Array.sort
    |> List.ofArray

/// <summary>
/// A stored script without a written score, or the other way, is found.
/// </summary>
[<Fact>]
let ``every stored script has a score written with the surface and every written score a stored script`` () =
    same (WrittenScores.allByName |> Map.toList |> List.map fst |> List.sort) storedNames
    same 16 (List.length storedNames)

/// <summary>
/// A score written with the surface is, value for value, the events its stored script delivers.
/// </summary>
/// <param name="name">The name of the stored score.</param>
[<Theory>]
[<InlineData("chord")>]
[<InlineData("ramps")>]
[<InlineData("steals")>]
[<InlineData("replace")>]
[<InlineData("late-w1")>]
[<InlineData("late-w2")>]
[<InlineData("late-w3")>]
[<InlineData("refusals")>]
[<InlineData("echo-release")>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
[<InlineData("flow-layers")>]
[<InlineData("flow-legs")>]
[<InlineData("flow-edges")>]
let ``a score written with the surface equals the events of its stored script`` name =
    let expected = read keyOfLabel name |> delivered
    let written = WrittenScores.allByName |> Map.find name |> scheduled
    same (List.map (describe versionText) expected) (List.map (describe versionText) written)
    same (List.map _.Sequence expected) (List.map _.Sequence written)
    same (List.map _.At expected) (List.map _.At written)

/// <summary>
/// A definition of a sound holding a clip is made at any engine rate the converter serves, whatever rate the clip was recorded at, and refused with both rates where there is no conversion.
/// </summary>
[<Fact>]
let ``a definition of a clip at another rate is made and one with no conversion is refused`` () =
    let written recorded =
        Score.definition 1 1 0.01 (Patch.sampleSource (Clip.ofSamples recorded (Array.init 64 (fun index -> float32 index / 64.0f))))

    for recorded in [ 8000; 44100; 48000; 96000 ] do
        for rate in [ 44100; 48000; 96000 ] do
            Assert.True((Score.definitions rate [ written recorded ]).IsOk, $"{recorded} at {rate}")

    for recorded in [ 44101; 0 ] do
        match Score.definitions 48000 [ written recorded ] with
        | Error [ PatchRefused(_, [ ClipRateRefused(_, refused, 48000) ]) ] -> same recorded refused
        | other -> Assert.Fail $"expected the rate refusal, got %A{other}"
