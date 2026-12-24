module Fonia.Instruments.Tests.InstrumentTests

open System
open System.IO
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Play.Tests
open Fonia.Tests
open Fonia.Wav

/// <summary>
/// The note of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The note.</returns>
let private pitched number =
    Note.ofNumber number |> Result.defaultWith (fun _ -> failwith $"{number} is no note")

/// <summary>
/// A short note of the stored cases.
/// </summary>
/// <param name="onset">Its start in seconds.</param>
/// <param name="number">Its number.</param>
/// <param name="force">Its strength.</param>
/// <returns>The note, held 0.15 s.</returns>
let private short onset number force =
    Played.at (onset * 1.0<s>) (pitched number) 0.15<s> |> Played.strength force

let private acousticNotes =
    [ Acoustic.acousticGrandPiano, 60
      Acoustic.acousticGrandPianoDark, 64
      Acoustic.brightAcousticPiano, 67
      Acoustic.electricGrandPiano, 55
      Acoustic.electricPiano1, 60
      Acoustic.marimba, 60
      Acoustic.acousticGuitarNylon, 52
      Acoustic.acousticGuitarSteel, 55
      Acoustic.cello, 48
      Acoustic.clarinet, 62
      Acoustic.flute, 72 ]

let private synthNotes =
    List.zip
        Synths.all
        [ 33; 33; 33; 33; 33; 33; 33; 69; 69; 69; 57; 57; 57; 57; 57; 57; 52; 57; 57; 57; 57; 57; 57; 60; 38; 60; 48 ]

let private stored =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "Vectors.txt"))
    |> Array.map (fun line ->
        match line.Split '|' with
        | [| name; length; channels |] ->
            name,
            (int length,
             channels.Split ';'
             |> Array.map (fun channel ->
                 channel.Split ',' |> Array.map (fun text -> float32 text)))
        | _ -> failwith "a line of the vectors is damaged")
    |> Map.ofArray

/// <summary>
/// The names of the cases that differ from their stored samples by more than a millionth of full scale, or in length.
/// </summary>
/// <param name="made">The name of each case with its channels.</param>
/// <returns>One line for each that differs.</returns>
/// <remarks>The samples are not promised bit for bit on every processor, because the voices use the mathematics of the platform.</remarks>
let private differing made =
    made
    |> Array.choose (fun (name, channels) ->
        let length, expected = Map.find name stored
        let frames = channels |> Array.head |> Array.length

        match frames = length && channels.Length = expected.Length with
        | false -> Some $"{name}: {channels.Length} channels of {frames} frames, stored {expected.Length} of {length}"
        | true ->
            let worst =
                Array.map2
                    (fun channel wanted ->
                        wanted
                        |> Array.mapi (fun index value -> abs (Array.item (int (int64 index * int64 length / 128L)) channel - value))
                        |> Array.max)
                    channels
                    expected
                |> Array.max

            match worst <= 1e-6f with
            | true -> None
            | false -> Some $"{name}: differs by {worst}")

/// <summary>
/// The largest absolute sample of a set of channels.
/// </summary>
/// <param name="channels">The channels.</param>
/// <returns>The peak, or nought when there are no samples.</returns>
let private peak channels =
    channels |> Array.fold (Array.fold (fun most x -> max most (abs x))) 0.0f

/// <summary>
/// The channels of a phrase.
/// </summary>
/// <param name="instrument">The instrument.</param>
/// <param name="notes">The notes.</param>
/// <returns>The channels.</returns>
let private channels instrument notes =
    instrument |> Instrument.recording notes |> Recording.channels |> Array.map Array.copy

/// <summary>
/// The one channel of a sound of one note, rendered at 48 kHz for its stored length.
/// </summary>
/// <param name="name">The stored case.</param>
/// <param name="sound">The sound.</param>
/// <returns>The channel.</returns>
let private rendered name sound =
    let length, _ = Map.find name stored
    RenderSound.samples 48000 (float length / 48000.0) sound |> Array.truncate length

let private roomed =
    lazy
        ([| Acoustic.marimba, 60
            Acoustic.acousticGuitarNylon, 52
            Acoustic.acousticGuitarSteel, 55
            Acoustic.cello, 48
            Acoustic.clarinet, 62
            Acoustic.flute, 72 |]
         |> Array.Parallel.map (fun (instrument, number) ->
             $"{Instrument.name instrument} phrase",
             channels instrument [ short 0.0 number 0.7; short 0.1 (number + 4) 0.7 ]))

let private synthCases =
    lazy
        (synthNotes
         |> Array.ofList
         |> Array.Parallel.map (fun (instrument, number) ->
             $"{Instrument.name instrument} note", channels instrument [ short 0.0 number 0.8 ]))

let private acousticCases =
    lazy
        (acousticNotes
         |> Array.ofList
         |> Array.Parallel.map (fun (instrument, number) ->
             let name = $"{Instrument.name instrument} note"
             name, [| instrument |> Instrument.note (pitched number) 0.15<s> |> rendered name |]))

let private firm =
    lazy
        (acousticNotes @ synthNotes
         |> Array.ofList
         |> Array.Parallel.map (fun (instrument, number) ->
             Instrument.name instrument, channels (Instrument.firmly instrument) [ short 0.0 number 0.95 ]))

/// <summary>
/// Checks that one note of every acoustic instrument gives the samples of its script through the engine.
/// </summary>
[<Fact>]
let ``one note of every acoustic instrument gives the samples of its script through the engine`` () =
    acousticCases.Force() |> differing |> Assert.Empty

/// <summary>
/// Checks that two notes of every roomed instrument give the samples of its script.
/// </summary>
[<Fact>]
let ``two notes of every roomed instrument give the samples of its script`` () =
    roomed.Force() |> differing |> Assert.Empty

/// <summary>
/// Checks that one note of every synth gives the samples of its script in each channel.
/// </summary>
[<Fact>]
let ``one note of every synth gives the samples of its script in each channel`` () =
    synthCases.Force()
    |> Array.filter (fun (name, _) -> (snd (Map.find name stored)).Length >= 1)
    |> differing
    |> Assert.Empty

/// <summary>
/// Checks that the sound of a synth that spreads to both sides is the mean of its two channels.
/// </summary>
[<Fact>]
let ``the sound of a synth that spreads to both sides is the mean of its two channels`` () =
    let name = "Organ note"
    let length, expected = Map.find name stored
    let samples = Synths.organ |> Instrument.strength 0.8 |> Instrument.note (pitched 57) 0.15<s> |> rendered name

    let worst =
        Array.init 128 (fun index ->
            abs (samples[int (int64 index * int64 length / 128L)] - (expected[0][index] + expected[1][index]) / 2.0f))
        |> Array.max

    Assert.InRange(worst, 0.0f, 1e-6f)

/// <summary>
/// Checks that every instrument is louder the harder its note is played.
/// </summary>
[<Fact>]
let ``every instrument is louder the harder it is played`` () =
    acousticNotes @ synthNotes
    |> Array.ofList
    |> Array.Parallel.map (fun (instrument, number) ->
        let levels =
            [ 0.3; 0.6; 0.95 ] |> List.map (fun force -> peak (channels instrument [ short 0.0 number force ]))

        Instrument.name instrument, levels)
    |> Array.filter (fun (_, levels) -> levels |> List.pairwise |> List.exists (fun (softer, harder) -> not (softer < harder)))
    |> Array.map (fun (name, levels) -> $"{name}: {levels}")
    |> Assert.Empty

/// <summary>
/// The stored phrases of the three descendants of the grand, note for note as the script writes them.
/// </summary>
/// <returns>The phrases by the name of their case.</returns>
let private phrases () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "Phrases.txt"))
    |> Array.map (fun line ->
        match line.Split '|' with
        | [| name; notes |] ->
            name,
            notes.Split ';'
            |> Array.toList
            |> List.map (fun note ->
                match note.Split ',' |> Array.map float with
                | [| number; onset; held; force |] ->
                    Played.at (onset * 1.0<s>) (pitched (int number)) (held * 1.0<s>) |> Played.strength force
                | _ -> failwith "a note of the phrases is damaged")
        | _ -> failwith "a line of the phrases is damaged")
    |> Map.ofArray

/// <summary>
/// Checks that the accepted phrase of each of the three descendants of the grand is the script's at one gain, to the rounding of float32.
/// </summary>
[<Fact>]
let ``the accepted phrase of each descendant of the grand is the script's at one gain`` () =
    let written = phrases ()

    [| Acoustic.brightAcousticPiano; Acoustic.electricGrandPiano; Acoustic.electricPiano1 |]
    |> Array.Parallel.map (fun instrument ->
        let name = $"{Instrument.name instrument} phrase"
        name, channels instrument (Map.find name written))
    |> differing
    |> Assert.Empty

/// <summary>
/// The loudness of a sound while it sounds, as the accepted sounds were measured.
/// </summary>
/// <param name="channel">The channel.</param>
/// <returns>The level, weighted against the lowest frequencies, of the frames within twenty decibels of the loudest one.</returns>
let private loudness channel =
    let frames = channel |> Array.map float |> Signal.highPass 120.0 |> Array.chunkBySize 9600 |> Array.map Signal.levelOf
    let gate = Array.max frames * 0.1
    frames |> Array.filter (fun level -> level > gate) |> Signal.levelOf

/// <summary>
/// Checks that C4 on each of the three descendants of the grand is within a decibel of C4 on the grand, at a strength of 0.7 and held one second.
/// </summary>
[<Fact>]
let ``middle C of each descendant of the grand is as loud as the grand's`` () =
    let heard instrument =
        loudness (channels instrument [ Played.at 0.0<s> (pitched 60) 1.0<s> |> Played.strength 0.7 ]).[0]

    let grand = heard Acoustic.acousticGrandPiano

    for instrument in [ Acoustic.brightAcousticPiano; Acoustic.electricGrandPiano; Acoustic.electricPiano1 ] do
        Assert.InRange(20.0 * Math.Log10(heard instrument / grand), -1.0, 1.0)

/// <summary>
/// Checks that no instrument passes full scale when played firmly.
/// </summary>
[<Fact>]
let ``no instrument passes full scale when played firmly`` () =
    firm.Force()
    |> Array.filter (fun (_, made) -> peak made > 1.0f || peak made = 0.0f)
    |> Array.map (fun (name, made) -> $"{name}: {peak made}")
    |> Assert.Empty

/// <summary>
/// Checks that every instrument ends in silence.
/// </summary>
[<Fact>]
let ``every instrument ends in silence`` () =
    firm.Force()
    |> Array.filter (fun (_, made) -> made |> Array.exists (fun channel -> abs (Array.last channel) > 0.001f))
    |> Array.map fst
    |> Assert.Empty

/// <summary>
/// Checks that the twelve acoustic instruments are reachable by name.
/// </summary>
[<Fact>]
let ``the twelve acoustic instruments are reachable by name`` () =
    Assert.Equal<string list>(
        [ "Acoustic Grand Piano"
          "Acoustic Grand Piano (dark)"
          "Bright Acoustic Piano"
          "Electric Grand Piano"
          "Electric Piano 1"
          "Marimba"
          "Acoustic Guitar (nylon)"
          "Acoustic Guitar (steel)"
          "Electric Bass (finger)"
          "Cello"
          "Clarinet"
          "Flute" ],
        Acoustic.all |> List.map Instrument.name
    )

/// <summary>
/// Checks that the twenty seven synths are reachable and no two share a name.
/// </summary>
[<Fact>]
let ``the twenty seven synths are reachable and no two share a name`` () =
    Assert.Equal(27, Synths.all |> List.map Instrument.name |> List.distinct |> List.length)

/// <summary>
/// Checks that a note outside the range is the note of the same name inside it.
/// </summary>
/// <param name="outside">A note number outside the range.</param>
/// <param name="inside">The number of the same name inside it.</param>
[<Theory>]
[<InlineData(12, 36)>]
[<InlineData(108, 96)>]
[<InlineData(35, 47)>]
[<InlineData(97, 85)>]
let ``a note outside the range is the note of the same name inside it`` outside inside =
    Assert.Equal<float32>(
        (channels Acoustic.marimba [ short 0.0 inside 0.7 ])[0],
        (channels Acoustic.marimba [ short 0.0 outside 0.7 ])[0]
    )

/// <summary>
/// Checks that every range runs upwards.
/// </summary>
[<Fact>]
let ``every range runs upwards`` () =
    for instrument in Acoustic.all @ Synths.all @ [ Drums.bassDrum; Drums.snare; Drums.closedHiHat ] do
        let lowest, highest = Instrument.range instrument
        let (Note.Number low) = lowest
        let (Note.Number high) = highest
        Assert.True(low + 12 <= high, Instrument.name instrument)

/// <summary>
/// Checks that impossible times and strengths are brought inside their bounds.
/// </summary>
[<Fact>]
let ``impossible times and strengths are brought inside their bounds`` () =
    let odd =
        Played.at (-1.0<s>) (pitched 57) (Double.NaN * 1.0<s>) |> Played.strength 5.0

    for instrument in [ Acoustic.marimba; Acoustic.clarinet; Synths.warmBass ] do
        Assert.True(channels instrument [ odd ] |> Array.forall (Array.forall Single.IsFinite), Instrument.name instrument)

/// <summary>
/// Checks that an empty phrase has no samples.
/// </summary>
[<Fact>]
let ``an empty phrase has no samples`` () =
    for instrument in [ Acoustic.acousticGrandPiano; Acoustic.marimba; Acoustic.acousticGuitarSteel; Acoustic.cello; Acoustic.electricPiano1; Synths.organ ] do
        Assert.Equal(0.0f, peak (channels instrument []))

/// <summary>
/// Checks that a drum needs no note and a longer hold gives a longer sound.
/// </summary>
[<Fact>]
let ``a drum needs no note and a longer hold gives a longer sound`` () =
    for instrument in [ Synths.snare; Synths.hat; Synths.riser; Drums.bassDrum; Drums.snare; Drums.closedHiHat ] do
        Assert.True((instrument |> Instrument.hit |> Sound.length).IsLasts, Instrument.name instrument)

    let lasting seconds =
        match Synths.air |> Instrument.hold seconds |> Sound.length with
        | SoundLength.Lasts length -> length
        | SoundLength.Holds -> 0.0<s>

    Assert.True(lasting 1.0<s> < lasting 2.0<s>)

/// <summary>
/// Checks that the pedal changes the grand piano and no other.
/// </summary>
[<Fact>]
let ``the pedal changes the grand piano and no other`` () =
    let notes = [ short 0.0 60 0.7; short 0.3 64 0.7 ]

    let played instrument =
        (channels (Instrument.pedal 0.0<s> 1.0<s> instrument) notes)[0]

    Assert.NotEqual<float32>((channels Acoustic.acousticGrandPiano notes)[0], played Acoustic.acousticGrandPiano)
    Assert.Equal<float32>((channels Acoustic.marimba notes)[0], played Acoustic.marimba)

/// <summary>
/// Checks that notes over the range of the grand piano, and two under its pedal, give the samples of its script.
/// </summary>
[<Fact>]
let ``the grand piano gives the samples of its script over its range and under the pedal`` () =
    [| 28; 45; 76; 100 |]
    |> Array.Parallel.map (fun number ->
        $"Acoustic Grand Piano note {number}", channels Acoustic.acousticGrandPiano [ short 0.0 number 0.7 ])
    |> Array.append
        [| "Acoustic Grand Piano phrase",
           channels
               (Acoustic.acousticGrandPiano |> Instrument.pedal 0.2<s> 0.5<s>)
               [ short 0.0 48 0.7; short 0.1 64 0.7 ] |]
    |> differing
    |> Assert.Empty

/// <summary>
/// Checks that the stored shading of the wood is the one the script works out from the calculated soundboard.
/// </summary>
[<Fact>]
let ``the stored shading of every note is the script's`` () =
    let scripted =
        File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "Shading.txt"))
        |> Array.map (fun line ->
            let fields = line.Split ' '
            int fields[0], fields |> Array.skip 1 |> Array.map float |> List.ofArray)

    Assert.Equal(92, scripted.Length)

    for number, curve in scripted do
        let stored = Fonia.Instruments.Shading.curveFor (float number)

        Assert.True(
            List.forall2 (fun expected value -> abs (expected - value) <= 1e-12) curve stored,
            $"the shading of note {number} is not the script's"
        )

/// <summary>
/// Checks that the first line a user writes plays on devices of the common rates, to its full length.
/// </summary>
[<Fact>]
let ``a note of the grand piano plays on a device of another rate`` () =
    let sound = Acoustic.acousticGrandPiano |> Instrument.note (pitched 60) 2.0<s>

    for rate in [ 44100; 48000; 96000 ] do
        let device = PacedDevice.paced rate true
        Assert.Equal(Ok(), Playing.sound device.Backend PlaySettings.standard sound)

        let heard = device.Heard()

        let seconds =
            match Sound.length sound with
            | SoundLength.Lasts lasting -> lasting / 1.0<s>
            | SoundLength.Holds -> 0.0

        Assert.True(float heard.Length >= seconds * float rate)
        Assert.True(heard |> Array.exists (fun sample -> abs sample > 0.01f))
