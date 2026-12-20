module Fonia.Instruments.Tests.PhraseTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures

let private notes = [ C3; E3; G3 ]

/// <summary>
/// The samples of a phrase of notes, each one beat at a hundred and twenty beats a minute (half a second), played on a sound with the pitch port.
/// </summary>
/// <param name="sound">The sound.</param>
/// <param name="written">The notes written, one beat each.</param>
/// <returns>The rendered samples of the mix, or the fault as text.</returns>
let private phrasedOf sound written =
    written
    |> List.map (fun note -> Phrase.note sound note 1.0<beat>)
    |> Phrase.after
    |> Phrase.tempo 120.0<bpm>
    |> Score.compile 48000<Hz>
    |> Result.mapError (sprintf "%A")
    |> Result.bind (fun compiled -> Score.render 4.0<s> compiled |> Result.mapError (sprintf "%A"))

/// <summary>
/// The samples of the phrase of the three notes.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The rendered samples of the mix, or the fault as text.</returns>
let private phrased sound = phrasedOf sound notes

/// <summary>
/// The three notes of the phrase struck one by one as the library renders them and placed at their starts.
/// </summary>
/// <param name="at">The sound of a note.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The sum of the three renders, each at its start, in double precision.</returns>
let private placed at length =
    let each note = NoteRender.held 0.5 5.0 (at note)

    let renders = notes |> List.mapi (fun index note -> index * 24000, each note)

    Array.init length (fun position ->
        renders
        |> List.sumBy (fun (start, samples) ->
            match position - start with
            | offset when offset >= 0 && offset < Array.length samples -> Array.get samples offset
            | _ -> 0.0))

/// <summary>
/// Finds what is wrong with an instrument played in a phrase: its three notes are those of its `at` placed at their starts, to five ten-thousandths of the peak, the engine holding its frequency signals in single precision, and each is in tune within a cent.
/// </summary>
/// <param name="entry">The instrument's entry.</param>
/// <returns>The messages found, none when it plays as it should.</returns>
let private faultsOf entry =
    match phrased entry.Played with
    | Error fault -> [ $"is not played: {fault}" ]
    | Ok rendered ->
        let found = rendered |> Array.map float
        let expected = placed entry.SoundAt (Array.length found)
        let peak = expected |> Array.map abs |> Array.max
        let worst = largestDifference expected found

        let pitches =
            notes
            |> List.collect (fun note ->
                match phrasedOf entry.Played [ note ] with
                | Error fault -> [ $"is not played at {note}: {fault}" ]
                | Ok alone ->
                    let settled = int (entry.Settles / 1.0<s> * 48000.0) + 480

                    match tunedHertz entry.Tuned (hertzOf note) settled (alone |> Array.map float) with
                    | Some hertz when abs (centsFrom (hertzOf note) hertz) > 1.0 -> [ $"is {centsFrom (hertzOf note) hertz} cents off at {note}" ]
                    | _ -> [])

        [ if worst > 5e-4 * peak then yield $"differs from its notes by {worst} of a peak {peak}" ] @ pitches

/// <summary>
/// Finds the faults of every instrument of a model.
/// </summary>
/// <param name="model">The model's name as the entries give it.</param>
/// <returns>The messages, each starting with the instrument's name.</returns>
let private faultsOfModel model =
    Instruments.all
    |> List.filter (fun entry -> entry.Model = model)
    |> List.collect (fun entry -> faultsOf entry |> List.map (fun message -> $"{Entry.fullName entry} {message}"))

/// <summary>
/// Fails with every message when there are any, and when the model has no instrument at all.
/// </summary>
/// <param name="model">The model's name as the entries give it.</param>
let private playsInPhrase model =
    Assert.NotEmpty(Instruments.all |> List.filter (fun entry -> entry.Model = model))
    let faults = faultsOfModel model
    Assert.True(List.isEmpty faults, String.concat "; " faults)

/// <summary>
/// Checks that a sound at a fixed note has no pitch port, so that no phrase can play it: the finding that opened the work.
/// </summary>
[<Fact>]
let ``a sound made by at has no pitch port and a phrase refuses it`` () =
    let fixedNote = SineDrop.at C3 Bass.sampler

    let outcome =
        Phrase.note fixedNote C3 1.0<beat> |> Phrase.tempo 120.0<bpm> |> Score.compile 48000<Hz>

    Assert.True(Result.isError outcome)

/// <summary>
/// Checks that every instrument of the sine drop model plays in a phrase.
/// </summary>
[<Fact>]
let ``the sine drop instruments play in a phrase`` () = playsInPhrase "sineDrop"

/// <summary>
/// Checks that every instrument of the two operator phase modulation model plays in a phrase.
/// </summary>
[<Fact>]
let ``the two operator phase modulation instruments play in a phrase`` () = playsInPhrase "fm2"

/// <summary>
/// Checks that every instrument of the drawbar model plays in a phrase.
/// </summary>
[<Fact>]
let ``the drawbar instruments play in a phrase`` () = playsInPhrase "drawbarAdd"

/// <summary>
/// Checks that every instrument of the additive pluck model plays in a phrase.
/// </summary>
[<Fact>]
let ``the additive pluck instruments play in a phrase`` () = playsInPhrase "additivePluck"

/// <summary>
/// Checks that every instrument of the crystal model plays in a phrase.
/// </summary>
[<Fact>]
let ``the crystal instruments play in a phrase`` () = playsInPhrase "crystalAdd"

/// <summary>
/// Checks that every instrument of the pitch drop model plays in a phrase.
/// </summary>
[<Fact>]
let ``the pitch drop instruments play in a phrase`` () = playsInPhrase "pitchDrop"

/// <summary>
/// Checks that every instrument of the four operator phase modulation model plays in a phrase.
/// </summary>
[<Fact>]
let ``the four operator phase modulation instruments play in a phrase`` () = playsInPhrase "fm4"

/// <summary>
/// Checks that every instrument of the one oscillator model plays in a phrase.
/// </summary>
[<Fact>]
let ``the one oscillator instruments play in a phrase`` () = playsInPhrase "oneOsc"

/// <summary>
/// Checks that every instrument of the sine chorus model plays in a phrase.
/// </summary>
[<Fact>]
let ``the sine chorus instruments play in a phrase`` () = playsInPhrase "sineChorus"

/// <summary>
/// Checks that every instrument of the heterodyne pair model plays in a phrase.
/// </summary>
[<Fact>]
let ``the heterodyne pair instruments play in a phrase`` () = playsInPhrase "heterodynePair"

/// <summary>
/// Checks that every instrument of the drone rank model plays in a phrase.
/// </summary>
[<Fact>]
let ``the drone rank instruments play in a phrase`` () = playsInPhrase "droneRank"

/// <summary>
/// Checks that every instrument of the pipe rank model plays in a phrase.
/// </summary>
[<Fact>]
let ``the pipe rank instruments play in a phrase`` () = playsInPhrase "pipeRank"

/// <summary>
/// Checks that a drum of the library is struck as a hit in a phrase, which takes no length in beats, and sounds.
/// </summary>
[<Fact>]
let ``a drum is struck as a hit in a phrase`` () =
    let rendered =
        Phrase.hit (SineDrop.sound Machine.boom) C2
        |> Phrase.tempo 120.0<bpm>
        |> Score.compile 48000<Hz>
        |> Result.mapError (sprintf "%A")
        |> Result.bind (fun compiled -> Score.render 1.0<s> compiled |> Result.mapError (sprintf "%A"))

    match rendered with
    | Ok samples -> Assert.True(samples |> Array.exists (fun sample -> abs sample > 0.05f))
    | Error fault -> Assert.Fail fault

