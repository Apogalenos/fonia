module Fonia.Engine.Tests.ScoreRenderTests

open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Effects
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.ScoreSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// A stored score rendered by the one function: the samples and the journal, with the engine's settings the script's header gives.
/// </summary>
/// <param name="callLength">The samples of each call.</param>
/// <param name="name">The name of the score.</param>
/// <returns>The result of the render.</returns>
let private renderedStored callLength name =
    let script = read keyOfLabel name

    Score.render
        script.ScriptRate
        script.ScriptCapacity
        (float (script.ScriptFade / 1L<sample>) / 48000.0)
        callLength
        (written ())
        (WrittenScores.allByName |> Map.find name)
        (totalOf script)

/// <summary>
/// The lines of a journal as the stored files write them.
/// </summary>
/// <param name="journal">The journal.</param>
/// <returns>The lines, each with the arguments of a start in the order of their names.</returns>
let private linesOf journal =
    journal.Entries |> List.map (lineOf true >> byName)

/// <summary>
/// Each stored score without a late event, written with the surface and rendered by the one function, gives its stored samples bit for bit and its stored journal.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("chord")>]
[<InlineData("ramps")>]
[<InlineData("steals")>]
[<InlineData("replace")>]
[<InlineData("refusals")>]
[<InlineData("echo-release")>]
let ``a stored score rendered by the one function gives its stored samples and journal`` name =
    match renderedStored 4096 name with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(samples, journal) ->
        sameSamples (storedSamplesOf name) samples
        same (storedJournalOf name |> List.map byName) (linesOf journal)

/// <summary>
/// Any length of call gives the same samples and the same journal, whether it is one sample, a block, a length that divides nothing, or longer than the score.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <param name="callLength">The samples of each call.</param>
[<Theory>]
[<InlineData("chord", 1)>]
[<InlineData("chord", 777)>]
[<InlineData("chord", 100000)>]
[<InlineData("ramps", 1)>]
[<InlineData("ramps", 777)>]
[<InlineData("ramps", 100000)>]
[<InlineData("steals", 1)>]
[<InlineData("steals", 777)>]
[<InlineData("steals", 100000)>]
[<InlineData("replace", 1)>]
[<InlineData("replace", 777)>]
[<InlineData("replace", 100000)>]
[<InlineData("refusals", 1)>]
[<InlineData("refusals", 777)>]
[<InlineData("refusals", 100000)>]
[<InlineData("echo-release", 1)>]
[<InlineData("echo-release", 777)>]
[<InlineData("echo-release", 100000)>]
let ``a score rendered at three lengths of call gives the same samples and journal`` name callLength =
    match renderedStored callLength name with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(samples, journal) ->
        sameSamples (storedSamplesOf name) samples
        same (storedJournalOf name |> List.map byName) (linesOf journal)

/// <summary>
/// A patch that does not compile: a delay of no samples.
/// </summary>
/// <returns>The patch.</returns>
let private patchOfNoDelay () =
    Synth.sine (Synth.hertz 440.0) |> Echo.echo 0.0 0.5

/// <summary>
/// The render of the stored chord's events with the definitions it is given.
/// </summary>
/// <param name="definitions">The written definitions.</param>
/// <returns>The result of the render.</returns>
let private renderedWith definitions =
    Score.render 48000 8 (secondsAt48000 480) 4096 definitions WrittenScores.chord 12000

/// <summary>
/// A score whose definitions do not compile returns every fault, each with its key, and renders nothing.
/// </summary>
[<Fact>]
let ``a score whose definitions do not compile returns every fault and renders nothing`` () =
    let faulty =
        [ Score.definition 1 1 (secondsAt48000 2400) (patchOfNoDelay ())
          Score.definition 2 1 (secondsAt48000 0) (Synth.sine (Synth.hertz 440.0))
          Score.definition 3 1 (secondsAt48000 100) (Synth.sine (Synth.hertz 440.0)) ]

    match renderedWith faulty with
    | Ok _ -> Assert.Fail "a score with faulty definitions was rendered"
    | Error(DefinitionsNotMade faults) ->
        same 2 (List.length faults)

        same
            [ "patch", keyOf 1 1; "release", keyOf 2 1 ]
            (faults
             |> List.map (function
                 | PatchRefused(key, _) -> "patch", key
                 | ReleaseTimeRefused(key, _) -> "release", key
                 | RenderRefused(key, _) -> "render", key
                 | KeyWrittenTwice key -> "twice", key))
    | Error other -> Assert.Fail $"another fault was returned: %A{other}"

/// <summary>
/// The settings the engine refuses, a length below zero and a call of no samples are each returned as their own fault.
/// </summary>
[<Fact>]
let ``a refused engine setting, length or call length is a fault of its own`` () =
    let chord = written ()

    match Score.render 48000 0 (secondsAt48000 480) 4096 chord WrittenScores.chord 12000 with
    | Error(EngineNotMade(VoicesRefused _)) -> ()
    | other -> Assert.Fail $"no voices must refuse the engine: %A{other}"

    match Score.render 48000 8 (secondsAt48000 0) 4096 chord WrittenScores.chord 12000 with
    | Error(EngineNotMade(StealFadeRefused _)) -> ()
    | other -> Assert.Fail $"a fade of no samples must refuse the engine: %A{other}"

    match Score.render 48000 8 (secondsAt48000 480) 0 chord WrittenScores.chord 12000 with
    | Error(BuffersNotMade(CallLengthBelowOne 0)) -> ()
    | other -> Assert.Fail $"a call of no samples must refuse the buffers: %A{other}"

    match Score.render 48000 8 (secondsAt48000 480) 4096 chord WrittenScores.chord -1 with
    | Error(LengthBelowZero -1) -> ()
    | other -> Assert.Fail $"a negative length must be refused: %A{other}"

/// <summary>
/// A score of no length and one of no events are rendered without a fault.
/// </summary>
[<Fact>]
let ``an empty length and an empty score render`` () =
    match Score.render 48000 8 (secondsAt48000 480) 4096 (written ()) WrittenScores.chord 0 with
    | Ok(heard, journal) ->
        same 0 (Array.length heard)
        same 0 (List.length journal.Entries)
    | Error fault -> Assert.Fail $"no samples were asked for: %A{fault}"

    match Score.render 48000 8 (secondsAt48000 480) 4096 (written ()) [] 100 with
    | Ok(heard, journal) ->
        same (Array.replicate 100 0u) (patternsOf heard)
        same 0 (List.length journal.Entries)
    | Error fault -> Assert.Fail $"no events were given: %A{fault}"

/// <summary>
/// The events may be written in any order of their samples: the render numbers them by time, and events at one sample keep the order they were written in.
/// </summary>
[<Fact>]
let ``events written out of order render as the same score in order`` () =
    let rotated = List.last WrittenScores.chord :: List.take 5 WrittenScores.chord

    match renderedStored 4096 "chord", Score.render 48000 8 (secondsAt48000 480) 4096 (written ()) rotated 12000 with
    | Ok(inOrder, _), Ok(heard, _) -> sameSamples inOrder heard
    | other -> Assert.Fail $"both must render: %A{other}"

/// <summary>
/// A rendered score written by the WAV writer as float samples and read back gives its samples bit for bit.
/// </summary>
[<Fact>]
let ``a rendered score written as a WAV file reads back bit for bit`` () =
    match renderedStored 4096 "chord" with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(heard, _) ->
        match Fonia.Wav.Recording.create 48000 [| heard |] with
        | Error fault -> Assert.Fail $"not a recording: %A{fault}"
        | Ok recording ->
            match Fonia.Wav.WavWriter.write recording Fonia.Wav.Float32 with
            | Error fault -> Assert.Fail $"the writer refused: %A{fault}"
            | Ok bytes ->
                match Fonia.Wav.WavReader.read (System.ReadOnlyMemory<byte>(bytes.ToArray())) with
                | Error fault -> Assert.Fail $"reading back failed: %A{fault}"
                | Ok again ->
                    same true (Fonia.Wav.Recording.sameBits recording again)
                    same 48000 (Fonia.Wav.Recording.sampleRate again)
                    same 12000 (Fonia.Wav.Recording.frameCount again)
