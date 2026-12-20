module Fonia.Instruments.Tests.LibraryRulesTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

let private fullNames = Instruments.all |> List.map Entry.fullName

let private expectedOrder =
    [ "Bass.sub"
      "Bass.driveSub"
      "Bass.mist"
      "Bass.drone"
      "Bass.droneDark"
      "Bass.glide"
      "Bass.digi"
      "Bass.growl"
      "Bass.sampler"
      "Lead.whistle"
      "Lead.brassy"
      "Lead.glass"
      "Lead.crystal"
      "Lead.drop"
      "Lead.slide"
      "Pad.glass"
      "Pad.plasma"
      "Pad.copper"
      "Pad.polar"
      "Pad.glacier"
      "Pad.lull"
      "Pluck.plink"
      "Pluck.plunk"
      "Pluck.thorn"
      "Pluck.spike"
      "Pluck.icicle"
      "Pluck.shard"
      "Pluck.glimmer"
      "Pluck.shine"
      "Arp.sparkle"
      "Arp.cascade"
      "Arp.carillon"
      "Arp.spangle"
      "Arp.tracer"
      "Chip.kick"
      "Chip.zip"
      "Chip.bell"
      "Chip.ting"
      "Ensemble.peal"
      "Ensemble.suspire"
      "Key.fm"
      "Key.fmBell"
      "Key.fmFull"
      "Key.fmSoft"
      "Key.fmBright"
      "Organ.drawbar"
      "Organ.gospel"
      "Organ.jazz"
      "Organ.blues"
      "Organ.perc"
      "Organ.pipe"
      "Organ.pipeFlute"
      "Organ.pipeReed"
      "Organ.pipeFull"
      "Organ.pipeBaroque"
      "Organ.pipeRomantic"
      "Organ.chapel"
      "Organ.cathedral"
      "Organ.positif"
      "Organ.portative"
      "Organ.mixture"
      "Organ.echo"
      "Organ.droneRank"
      "Bell.iceBell"
      "Bell.arc"
      "Bell.digitalChime"
      "Bell.doorChime"
      "Machine.sine"
      "Machine.click"
      "Machine.boom"
      "Machine.gated"
      "Machine.blip"
      "Machine.zap"
      "Machine.sub"
      "Early.theremin"
      "Early.thereminDeep"
      "Transition.laser" ]

let private forbiddenWords =
    [ "rhodes"; "wurlitzer"; "hammond"; "leslie"; "moog"; "mellotron"; "chamberlin"; "clavinet"; "dobro"; "stratocaster"
      "telecaster"; "lespaul"; "steinway"; "bosendorfer"; "dx7"; "wavestation"; "juno"; "jupiter"; "prophet"; "oberheim"
      "303"; "808"; "909"; "stylophone"; "synclavier"; "fairlight"; "hoover"; "hang"; "omnichord"; "melodica"; "onda"
      "traut"; "autoharp"; "handpan"; "waterphone"; "daxophone"; "weissenborn"; "supersaw"; "theremini"; "vibraharp"
      "clav" ]

/// <summary>
/// The notes at which an instrument is measured: its lowest, every octave above it inside the range, and its highest.
/// </summary>
/// <param name="range">The range.</param>
/// <returns>The notes, lowest first, each once.</returns>
let private tested range =
    let (Note.Number lowest) = range.Lowest
    let (Note.Number highest) = range.Highest

    [ yield! [ lowest..12..highest ]; highest ]
    |> List.distinct
    |> List.map (fun number -> Note.ofNumber number |> Result.defaultValue range.Home)

/// <summary>
/// Renders one note of an instrument for the rules: a sound that dies is left alone for its length and a second; a held one is held for two seconds and released and given a second.
/// </summary>
/// <param name="entry">The instrument.</param>
/// <param name="note">The note.</param>
/// <returns>The samples in double precision.</returns>
let private rendered entry note =
    let sound = entry.SoundAt note

    match entry.Ending with
    | Ending.Dies length -> NoteRender.dying (length / 1.0<s> + 1.0) sound
    | Ending.Held release -> NoteRender.held 2.0 (3.0 + release / 1.0<s>) sound

let private renders =
    let table = Collections.Generic.Dictionary<string * int, float[]>()

    fun entry note ->
        let (Note.Number number) = note
        let key = Entry.fullName entry, number

        match table.TryGetValue key with
        | true, samples -> samples
        | false, _ ->
            let samples = rendered entry note
            table[key] <- samples
            samples

/// <summary>
/// Runs a check on every instrument made and names the instrument in each message.
/// </summary>
/// <param name="checkOne">The check, giving the messages found for one instrument.</param>
/// <returns>Every message, each starting with the name of the instrument.</returns>
let private failures checkOne =
    Instruments.all
    |> List.collect (fun entry -> checkOne entry |> List.map (fun message -> $"{Entry.fullName entry}: {message}"))

/// <summary>
/// Fails with every message when there are any.
/// </summary>
/// <param name="found">The messages.</param>
let private nothingWrong found = Assert.True(List.isEmpty found, String.Join("\n", found))

/// <summary>
/// The number of a note in semitones.
/// </summary>
/// <param name="number">The note.</param>
/// <returns>Its number.</returns>
let private semitones (Note.Number number) = number

/// <summary>
/// Checks R7: the list holds exactly the instruments made, each once, in the order of the table.
/// </summary>
[<Fact>]
let ``the list holds exactly the instruments made in the order of the table`` () =
    Assert.Equal<string list>(expectedOrder, fullNames)
    Assert.Equal(List.length fullNames, List.length (List.distinct fullNames))

/// <summary>
/// Checks R7: no name holds a word the plan puts out, and every name is plain letters.
/// </summary>
[<Fact>]
let ``no name holds a brand word`` () =
    failures (fun entry ->
        let lower = entry.Name.ToLowerInvariant()

        [ for word in forbiddenWords do
              if lower.Contains word then
                  yield $"holds {word}"
          if not (entry.Name |> String.forall Char.IsLetterOrDigit) then
              yield "is not plain letters" ])
    |> nothingWrong

/// <summary>
/// Checks R1: the range lies between A0 and C8, holds the home note and the phrase above it, and spans two octaves.
/// </summary>
[<Fact>]
let ``every range is two octaves between A0 and C8 and holds the phrase`` () =
    failures (fun entry ->
        let range = entry.Range
        let low, home, high = semitones range.Lowest, semitones range.Home, semitones range.Highest

        [ if low < semitones A0 then yield "starts below A0"
          if high > semitones C8 then yield "ends above C8"
          if home < low || home > high then yield "home is outside"
          if home + 12 > high then yield "the phrase does not fit above home"
          if high - low < 24 then yield "spans under two octaves" ])
    |> nothingWrong

/// <summary>
/// Checks R2: the peak is at most 0.60 at every tested note and at least 0.12 at the home note.
/// </summary>
[<Fact>]
let ``peaks stay between a eighth and three fifths`` () =
    failures (fun entry ->
        [ for note in tested entry.Range do
              let found = peak (renders entry note)

              if found > 0.60 then
                  yield $"peaks at {found} on {note}"

          let home = peak (renders entry entry.Range.Home)

          if home < 0.12 then
              yield $"peaks at {home} on its home note" ])
    |> nothingWrong

/// <summary>
/// Checks R2: the loudness at home is between minus 28 and minus 13 decibels and at every other note within 4 decibels of it.
/// </summary>
[<Fact>]
let ``loudness is inside the bound and level across the range`` () =
    failures (fun entry ->
        let home = loudnessDecibels (renders entry entry.Range.Home)

        [ if home < -28.0 || home > -13.0 then
              yield $"is {home} dBFS at home"
          for note in tested entry.Range do
              let found = loudnessDecibels (renders entry note)

              if abs (found - home) > 4.0 then
                  yield $"is {found} dBFS on {note}, {home} at home" ])
    |> nothingWrong

/// <summary>
/// Checks R3: the first sample is at most 0.001 and the first millisecond at most half the peak, at every tested note.
/// </summary>
[<Fact>]
let ``no note starts with a click`` () =
    failures (fun entry ->
        [ for note in tested entry.Range do
              let samples = renders entry note

              if abs samples[0] > 0.001 then
                  yield $"starts at {samples[0]} on {note}"

              if startShare samples > 0.5 then
                  yield $"has {startShare samples} of its peak in the first millisecond on {note}" ])
    |> nothingWrong

/// <summary>
/// Checks R3: a sound that dies is under 0.0001 a tenth of a second after its stated length; a held sound adds no step after its release and is under 0.0001 a tenth of a second after the release.
/// </summary>
[<Fact>]
let ``no note ends with a click`` () =
    failures (fun entry ->
        [ for note in tested entry.Range do
              let samples = renders entry note

              match entry.Ending with
              | Ending.Dies length ->
                  let after = peakAfter (length / 1.0<s> + 0.1) samples

                  if after > 0.0001 then
                      yield $"is still {after} after its length on {note}"
              | Ending.Held release ->
                  let released = 2 * NoteRender.rate
                  let before = largestStep 0 released samples
                  let during = largestStep released (Array.length samples - released) samples
                  let tail = peakAfter (2.1 + release / 1.0<s>) samples

                  if during > before then
                      yield $"steps by {during} after its release against {before} before, on {note}"

                  if tail > 0.0001 then
                      yield $"is still {tail} after its release on {note}" ])
    |> nothingWrong

/// <summary>
/// Checks R4: the period of the steady part of the note is the note's within one cent at every tested note.
/// </summary>
[<Fact>]
let ``every note is in tune within a cent`` () =
    failures (fun entry ->
        [ for note in tested entry.Range do
              let samples = renders entry note
              let expected = hertzOf note
              let start = int (float NoteRender.rate * (entry.Settles / 1.0<s> + 0.01))

              match tunedHertz entry.Tuned expected start samples with
              | None -> yield $"is too short to tell its pitch on {note}"
              | Some found ->
                  let off = centsFrom expected found

                  if abs off > 1.0 then
                      yield $"is {off} cents off on {note}" ])
    |> nothingWrong

/// <summary>
/// Checks R4: two renders are the same bits.
/// </summary>
[<Fact>]
let ``the same instrument gives the same bits twice`` () =
    failures (fun entry ->
        let one = entry.SoundAt entry.Range.Home |> NoteRender.samples None 1.0
        let other = entry.SoundAt entry.Range.Home |> NoteRender.samples None 1.0
        if one = other then [] else [ "differs between two renders" ])
    |> nothingWrong

/// <summary>
/// The SHA-256 of samples written four bytes each, little-endian, by their bit patterns.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let private hashOf samples =
    samples
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// Checks R4: the SHA-256 of each instrument's home note, two seconds, equals the stored one.
/// </summary>
[<Fact>]
let ``each instrument's home note is the stored hash`` () =
    let stored =
        File.ReadAllLines "StoredHashes.txt"
        |> Array.map (fun line -> line.Split ' ')
        |> Array.map (fun parts -> parts[0], parts[1])
        |> Map.ofArray

    failures (fun entry ->
        let found = entry.SoundAt entry.Range.Home |> NoteRender.samples None 2.0 |> hashOf

        match Map.tryFind (Entry.fullName entry) stored with
        | Some expected when expected = found -> []
        | Some expected -> [ $"hash is {found}, stored {expected}" ]
        | None -> [ $"has no stored hash; it is {found}" ])
    |> nothingWrong

/// <summary>
/// Checks R5: a sound that dies is at least ten milliseconds long and not longer than its stated length; a held sound is not silent in the last second of a four-second hold; and a sound of the surface's own origin says the same by `Sound.length`.
/// </summary>
[<Fact>]
let ``every note lasts as stated`` () =
    failures (fun entry ->
        let sound = entry.SoundAt entry.Range.Home

        let measured =
            match entry.Ending with
            | Ending.Dies length ->
                match lengthMilliseconds (NoteRender.dying (length / 1.0<s> + 1.0) sound) with
                | Some found when found >= 10.0 && found <= length / 1.0<s> * 1000.0 + 10.0 -> []
                | found -> [ $"measures {found} ms against {length}" ]
            | Ending.Held _ ->
                let samples = NoteRender.held 4.0 4.0 sound
                let last = rms (3 * NoteRender.rate) NoteRender.rate samples
                if last > 0.003 then [] else [ $"is silent at {last} before its release" ]

        let said =
            match (Sound.origin sound), Sound.length sound, entry.Ending with
            | Origin.Lifted _, SoundLength.Holds, _ -> []
            | Origin.Oscillator _, SoundLength.Lasts _, Ending.Dies _ -> []
            | Origin.Oscillator _, SoundLength.Holds, Ending.Held _ -> []
            | _, said, _ -> [ $"Sound.length says {said}" ]

        measured @ said)
    |> nothingWrong

let private matched =
    let table = Collections.Generic.Dictionary<string * int, (float * float list) list>()

    fun entry note ->
        let (Note.Number number) = note
        let key = Entry.fullName entry, number

        match table.TryGetValue key with
        | true, frames -> frames
        | false, _ ->
            let samples = renders entry note
            let scale = Math.Pow(10.0, (-19.0 - loudnessDecibels samples) / 20.0)
            let frames = samples |> Array.map (fun sample -> sample * scale) |> bandFrames
            table[key] <- frames
            frames

/// <summary>
/// The note at which two instruments are compared: the note of the overlap of the two ranges nearest to C3, so that the fundamental of a low instrument is inside the lowest band of the measure and a fall of pitch stays in the measure's range.
/// </summary>
/// <param name="first">One instrument.</param>
/// <param name="second">The other.</param>
/// <returns>The note, or none when the ranges do not overlap.</returns>
let private commonNote first second =
    let low = max (semitones first.Range.Lowest) (semitones second.Range.Lowest)
    let high = min (semitones first.Range.Highest) (semitones second.Range.Highest)

    match low <= high with
    | true -> Note.ofNumber (max low (min high (semitones C3))) |> Result.toOption
    | false -> None

/// <summary>
/// Checks R6: no two instruments of one category or of one model are nearer than 2.0 decibels, at the same note and the same loudness.
/// </summary>
[<Fact>]
let ``no two related instruments are nearer than two decibels`` () =
    let pairs =
        [ for first in Instruments.all do
              for second in Instruments.all do
                  if Entry.fullName first < Entry.fullName second && (first.Category = second.Category || first.Model = second.Model) then
                      yield first, second ]

    [ for first, second in pairs do
          match commonNote first second with
          | Some note ->
              let found = distanceOfFrames (matched first note) (matched second note)

              if found < 2.0 then
                  yield $"{Entry.fullName first} and {Entry.fullName second} are {found} dB apart at {note}"
          | None -> () ]
    |> nothingWrong

/// <summary>
/// Checks that the distance measure finds the calibration pair of the system sounds, two sines a minor third apart, above the bound, so that the bound is not met by a measure that cannot see.
/// </summary>
[<Fact>]
let ``the measure finds a minor third of two sines above the bound`` () =
    let tone hertz =
        Synth.sineAt (hertz * 1.0<Hz>)
        |> Synth.envelope { Envelope.pluck with Attack = 0.002<s>; Decay = 0.1<s> }
        |> Synth.level 0.35
        |> NoteRender.dying 0.5

    let found = distance (tone 1000.0) (tone 1189.2)
    Assert.InRange(found, 2.0, 2.4)
    Assert.Equal(0.0, distance (tone 1000.0) (tone 1000.0))
