module Fonia.Engine.Tests.LayoutRenderTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// A standard layout, which the test knows to be made.
/// </summary>
/// <param name="made">The result of the standard layout's maker.</param>
/// <returns>The layout.</returns>
let private layoutOf made =
    match made with
    | Ok layout -> layout
    | Error fault -> failwith $"a standard layout was refused: %A{fault}"

/// <summary>
/// The layout a stored file's name stands for.
/// </summary>
/// <param name="name">One of one, two, four, five-one, seven-one, headphones.</param>
/// <returns>The layout.</returns>
let private layoutNamed name =
    match name with
    | "one" -> layoutOf StandardLayout.mono
    | "two" -> layoutOf StandardLayout.stereo
    | "four" -> layoutOf StandardLayout.quadraphonic
    | "five-one" -> layoutOf StandardLayout.fivePointOne
    | "seven-one" -> layoutOf StandardLayout.sevenPointOneCoreAudio
    | "headphones" -> Headphones
    | other -> failwith $"a layout the test does not know: {other}"

/// <summary>
/// The point the stored references were rendered at, written as plain numbers.
/// </summary>
/// <returns>The point.</returns>
let private storedPoint () =
    match Point.create 0.25 0.0 -0.5 with
    | Ok point -> point
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The listener of the stored references: for loudspeakers the point, for headphones the point with the head turned 30 degrees to the left.
/// </summary>
/// <param name="name">The layout's name.</param>
/// <returns>The pose.</returns>
let private storedListener name =
    match name with
    | "headphones" ->
        match Quaternion.create 0.9659258262890683 0.0 0.25881904510252074 0.0 with
        | Ok turned ->
            { Position = storedPoint ()
              Orientation = turned }
        | Error fault -> failwith $"refused: %A{fault}"
    | _ -> Pose.upright (storedPoint ())

/// <summary>
/// The engine settings and length of a stored placed score: the instances that may sound, and the samples.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The voices and the length.</returns>
let private settingsOf name =
    match name with
    | "placed-chord" -> 8, 12000
    | "placed-glide" -> 8, 21000
    | "placed-steals" -> 3, 14000
    | "placed-onechannel" -> 4, 6000
    | other -> failwith $"a score the test does not know: {other}"

/// <summary>
/// A stored placed score rendered to a layout by the one function.
/// </summary>
/// <param name="callLength">The samples of each call.</param>
/// <param name="name">The name of the score.</param>
/// <param name="layout">The layout.</param>
/// <param name="listener">The listener.</param>
/// <returns>The frames and the journal, or the fault.</returns>
let private renderedOn callLength name layout listener =
    let voices, length = settingsOf name

    Score.renderOnLayout
        48000
        voices
        0.01
        callLength
        (written ())
        (WrittenScores.allByName |> Map.find name)
        length
        layout
        listener

/// <summary>
/// The lower-case hexadecimal SHA-256 of float32 samples written little-endian one after another.
/// </summary>
/// <param name="frames">The samples.</param>
/// <returns>The 64 digits.</returns>
let private hashOf frames =
    frames
    |> Array.map BitConverter.SingleToUInt32Bits
    |> Array.collect (fun bits -> BitConverter.GetBytes bits)
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// The hash a stored file holds.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <param name="layout">The layout's name.</param>
/// <returns>The 64 digits.</returns>
let private storedHash name layout =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"score-{name}-{layout}.sha256")).Trim()

/// <summary>
/// Each stored placed score rendered to each stored layout, at three lengths of call, gives the hash the independent Python stored.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <param name="layout">The layout's name.</param>
[<Theory>]
[<InlineData("placed-chord", "one")>]
[<InlineData("placed-chord", "two")>]
[<InlineData("placed-chord", "four")>]
[<InlineData("placed-chord", "five-one")>]
[<InlineData("placed-chord", "seven-one")>]
[<InlineData("placed-chord", "headphones")>]
[<InlineData("placed-glide", "one")>]
[<InlineData("placed-glide", "two")>]
[<InlineData("placed-glide", "four")>]
[<InlineData("placed-glide", "five-one")>]
[<InlineData("placed-glide", "seven-one")>]
[<InlineData("placed-glide", "headphones")>]
[<InlineData("placed-steals", "one")>]
[<InlineData("placed-steals", "two")>]
[<InlineData("placed-steals", "four")>]
[<InlineData("placed-steals", "five-one")>]
[<InlineData("placed-steals", "seven-one")>]
[<InlineData("placed-steals", "headphones")>]
[<InlineData("placed-onechannel", "one")>]
[<InlineData("placed-onechannel", "two")>]
[<InlineData("placed-onechannel", "four")>]
[<InlineData("placed-onechannel", "five-one")>]
[<InlineData("placed-onechannel", "seven-one")>]
[<InlineData("placed-onechannel", "headphones")>]
let ``a stored placed score on a layout gives the stored hash at any length of call`` name layout =
    for callLength in [ 4096; 977; 129 ] do
        match renderedOn callLength name (layoutNamed layout) (storedListener layout) with
        | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
        | Ok(frames, _) -> same (storedHash name layout) (hashOf frames)

/// <summary>
/// The stored small case: the frames themselves, as the independent Python wrote them.
/// </summary>
[<Fact>]
let ``the stored small case gives its frames bit for bit`` () =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "score-placed-onechannel-two.frames"))
    let stored = Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

    match renderedOn 4096 "placed-onechannel" (layoutNamed "two") (storedListener "two") with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(frames, _) ->
        same 12000 (Array.length frames)
        sameSamples stored frames

/// <summary>
/// Every layout's frames are as many channels as the layout has, for each of the score's samples.
/// </summary>
[<Fact>]
let ``the frames are interleaved as many channels as the layout has`` () =
    for layout, channels in [ "one", 1; "two", 2; "four", 4; "five-one", 6; "seven-one", 8; "headphones", 2 ] do
        match renderedOn 4096 "placed-onechannel" (layoutNamed layout) (storedListener layout) with
        | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
        | Ok(frames, _) -> same (6000 * channels) (Array.length frames)

/// <summary>
/// A sound straight ahead of the listener at one metre is its own samples on two loudspeakers at the gain of the layout's front, and on headphones its own samples one sample late in both ears.
/// </summary>
[<Fact>]
let ``a sound straight ahead at one metre is its dry samples at the gain of the front`` () =
    let definitions = written ()
    let length = 3000

    let alone =
        match Score.render 48000 4 0.01 4096 definitions [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 330.0 ]) ] length with
        | Ok(heard, _) -> heard
        | Error fault -> failwith $"%A{fault}"

    let ahead = [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.0, 0.0, -1.0) [ "pitch", 330.0 ]) ]

    let frames layout =
        match Score.renderOnLayout 48000 4 0.01 4096 definitions ahead length (layoutNamed layout) Score.listenerAtOrigin with
        | Ok(found, _) -> found
        | Error fault -> failwith $"%A{fault}"

    let front = float32 (sqrt 0.5)
    sameSamples alone (frames "one")
    sameSamples (alone |> Array.collect (fun each -> [| each * front; each * front |])) (frames "two")

    let late = Array.append [| 0.0f |] (Array.truncate (length - 1) alone)
    sameSamples (late |> Array.collect (fun each -> [| each; each |])) (frames "headphones")

/// <summary>
/// A score with no placed sound is its bed on a layout: the one channel at the gain of the layout's front, equally in both ears of headphones.
/// </summary>
[<Fact>]
let ``a score with no placed sound is its bed by the rule of the front`` () =
    let definitions = written ()
    let length = 3000
    let unplaced = [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 330.0 ]); Score.at (samples 1500) (Score.start 1 2 [ "pitch", 440.0 ]) ]

    let bed =
        match Score.render 48000 4 0.01 4096 definitions unplaced length with
        | Ok(heard, _) -> heard
        | Error fault -> failwith $"%A{fault}"

    let frames layout =
        match Score.renderOnLayout 48000 4 0.01 4096 definitions unplaced length (layoutNamed layout) Score.listenerAtOrigin with
        | Ok(found, _) -> found

        | Error fault -> failwith $"%A{fault}"

    sameSamples bed (frames "one")
    sameSamples (bed |> Array.collect (fun each -> [| each; each |])) (frames "headphones")
    sameSamples (bed |> Array.collect (fun each -> [| 0.0f; 0.0f; each; 0.0f; 0.0f; 0.0f |])) (frames "five-one")

/// <summary>
/// The same score at stereo and at 5.1 has the same journal: the layout is no part of what the engine does.
/// </summary>
[<Fact>]
let ``the same score on two layouts has the same journal`` () =
    let journalOn layout =
        match renderedOn 4096 "placed-steals" (layoutNamed layout) (storedListener layout) with
        | Ok(_, journal) -> journal.Entries |> List.map (lineOf true)
        | Error fault -> failwith $"%A{fault}"

    same (journalOn "two") (journalOn "five-one")
    same (journalOn "two") (journalOn "headphones")
    same true (List.length (journalOn "two") > 10)

/// <summary>
/// The default listener is the origin, upright: it gives what the same pose written out gives, and another place gives other frames.
/// </summary>
[<Fact>]
let ``the listener at the origin is what an upright pose at the origin gives`` () =
    let origin =
        match Point.create 0.0 0.0 0.0 with
        | Ok point -> point
        | Error fault -> failwith $"refused: %A{fault}"

    for layout in [ "two"; "headphones" ] do
        let at listener =
            match renderedOn 4096 "placed-chord" (layoutNamed layout) listener with
            | Ok(frames, _) -> frames
            | Error fault -> failwith $"%A{fault}"

        sameSamples (at (Pose.upright origin)) (at Score.listenerAtOrigin)
        same false (hashOf (at (Pose.upright origin)) = hashOf (at (storedListener layout)))

/// <summary>
/// A length below zero is the render's own refusal and a length of zero gives no frames.
/// </summary>
[<Fact>]
let ``a length below zero is refused and zero gives no frames`` () =
    let attempt length =
        Score.renderOnLayout 48000 4 0.01 4096 (written ()) [] length (layoutNamed "two") Score.listenerAtOrigin

    match attempt -1 with
    | Error(LengthBelowZero found) -> same -1 found
    | other -> Assert.Fail $"a length below zero was expected: %A{other |> Result.map ignore}"

    match attempt 0 with
    | Ok(frames, journal) -> same (0, 0) (Array.length frames, List.length journal.Entries)
    | Error fault -> Assert.Fail $"%A{fault}"

/// <summary>
/// A refused time and a refused point stop a render to a layout as they stop a render to one channel.
/// </summary>
[<Fact>]
let ``a refused point stops a render on a layout with the events refused`` () =
    let placed = [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.0, infinity, 0.0) []) ]

    match Score.renderOnLayout 48000 4 0.01 4096 (written ()) placed 100 (layoutNamed "two") Score.listenerAtOrigin with
    | Error(EventsRefused [ PlaceRefused refusal ]) -> same 0 refusal.PlacePosition
    | other -> Assert.Fail $"a refused place was expected: %A{other |> Result.map ignore}"

/// <summary>
/// The journal of a stored placed score rendered to a layout, at a length of call that cuts it many times, is its stored journal entry for entry.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
let ``the journal of a stored placed score on a layout is its stored journal`` name =
    match renderedOn 977 name (layoutNamed "two") (storedListener "two") with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(_, journal) -> same (storedJournalOf name |> List.map byName) (journal.Entries |> List.map (lineOf true >> byName))
