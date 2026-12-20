module Fonia.Phrase.Tests.OlderPiece

open System
open System.IO
open System.Text.Json
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Engine

module Old = Fonia.Engine.Score

/// <summary>
/// One note of the shared score file of the contest's piece.
/// </summary>
type WrittenNote =
    {
        /// The part: lead, pad, bass, kick or hat.
        Part: string
        /// The start in beats.
        Start: float
        /// The length in beats.
        Length: float
        /// The MIDI note.
        Pitch: int
        /// The level from zero to one.
        Level: float
    }

/// <summary>
/// The shared score: a tempo, a length in bars and the notes.
/// </summary>
type Tune =
    {
        /// Beats per minute.
        Bpm: float
        /// The number of bars.
        Bars: int
        /// The seconds of echo and reverberation tail after the last bar.
        Tail: float
        /// The notes.
        Notes: WrittenNote list
    }

/// <summary>
/// The gain of each part of the mix.
/// </summary>
type Gains =
    {
        /// The lead.
        Lead: float
        /// The pad.
        Pad: float
        /// The bass.
        Bass: float
        /// The kick.
        Kick: float
        /// The hi-hat.
        Hat: float
    }

/// <summary>
/// How a monophonic voice follows its notes: the times of its envelope and of its filter sweep.
/// </summary>
type Shape =
    {
        /// Seconds of the attack.
        Attack: float
        /// Seconds of the decay to the sustain.
        Decay: float
        /// The sustain as a fraction of the note's level.
        Sustain: float
        /// Seconds of the release.
        Release: float
        /// The cut-off in hertz at the start of a note.
        CutOffStart: float
        /// The cut-off in hertz a note settles to.
        CutOffEnd: float
        /// Seconds the cut-off takes.
        CutOffSweep: float
    }

/// <summary>
/// The seconds that a number of beats last at a tempo, as the contest's piece computes them.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="beats">The beats.</param>
/// <returns>The seconds, as one float64 computation: the beats times sixty, over the tempo.</returns>
let secondsOfBeat tune beats = beats * 60.0 / tune.Bpm

/// <summary>
/// The frequency of a MIDI note in equal temperament at 440 hertz, as the contest's piece computes it.
/// </summary>
/// <param name="note">The MIDI note number.</param>
/// <returns>The frequency in hertz.</returns>
let hertzOfNote note = 440.0 * 2.0 ** ((float note - 69.0) / 12.0)

/// <summary>
/// The seconds of a dotted eighth: three quarters of a beat.
/// </summary>
/// <param name="tune">The tune.</param>
/// <returns>The seconds.</returns>
let dotted tune = secondsOfBeat tune 0.75

let pitch = Synth.parameter "pitch" Frequency 220.0
let level = Synth.parameter "level" Level 0.0
let cutOff = Synth.parameter "cutoff" Frequency 1000.0
let reverb = Reverberation.schroeder (Reverberation.settingsOfDecay 1.6)

/// <summary>
/// A saw through a swept low-pass of a quality, scaled by the level port.
/// </summary>
/// <param name="quality">The resonance of the filter.</param>
/// <returns>The patch.</returns>
let voice quality =
    Synth.sawAt pitch
    |> StateVariable.sweptLowPass cutOff quality
    |> Synth.ringModulate level

/// <summary>
/// The lead: the voice with a dotted echo and the reverberation.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="gain">The gain of the part.</param>
/// <returns>The patch.</returns>
let lead tune gain =
    voice 4.0
    |> Echo.echo (dotted tune) 0.45
    |> reverb
    |> Synth.gain gain

/// <summary>
/// The bass: the voice with a lower resonance.
/// </summary>
/// <param name="gain">The gain of the part.</param>
/// <returns>The patch.</returns>
let bass gain = voice 2.5 |> Synth.gain gain

/// <summary>
/// The pad: three chord tones of two detuned saws each, low-passed, scaled by the level port, in the reverberation.
/// </summary>
/// <param name="gain">The gain of the part.</param>
/// <returns>The patch.</returns>
let pad gain =
    [ "f1"; "f2"; "f3" ]
    |> List.collect (fun name ->
        [ 0.9965; 1.0035 ]
        |> List.map (fun ratio -> Synth.sawAt (Synth.parameter name Frequency 220.0 |> Synth.gain ratio)))
    |> List.reduce (fun chord tone -> chord |> Synth.mix tone)
    |> Filter.lowPass (Synth.hertz 1600.0) 0.7071
    |> Synth.ringModulate level
    |> reverb
    |> Synth.gain gain

let sweep =
    Patch.envelope [ Synth.exponential 0.0 0.1 3.0 (-Math.Log2 3.0); Synth.straight 0.1 1.0 1.0 1.0 ]

/// <summary>
/// The kick: a sine whose pitch falls from three times its note in a tenth of a second, under an exponential envelope.
/// </summary>
/// <param name="gain">The gain of the part.</param>
/// <returns>The patch.</returns>
let kick gain =
    Synth.sineAt (pitch |> Synth.ringModulate sweep)
    |> Synth.envelope
        [ Synth.straight 0.0 0.002 0.0 1.0
          Synth.exponential 0.002 0.302 1.0 -8.0
          Synth.straight 0.302 0.312 0.00390625 0.0 ]
    |> Synth.ringModulate level
    |> Synth.gain gain

/// <summary>
/// The hat: seeded noise through a high-pass, under a short envelope.
/// </summary>
/// <param name="seed">The seed of the noise.</param>
/// <param name="gain">The gain of the part.</param>
/// <returns>The patch.</returns>
let hat seed gain =
    Synth.noise seed
    |> Filter.highPass (Synth.hertz 7000.0) 0.7071
    |> Synth.envelope
        [ Synth.straight 0.0 0.0005 0.0 1.0
          Synth.exponential 0.0005 0.06 1.0 -7.0
          Synth.straight 0.06 0.065 0.0078125 0.0 ]
    |> Synth.ringModulate level
    |> Synth.gain gain

let leadShape =
    { Attack = 0.003
      Decay = 0.08
      Sustain = 0.75
      Release = 0.012
      CutOffStart = 4200.0
      CutOffEnd = 1500.0
      CutOffSweep = 0.16 }

let bassShape =
    { Attack = 0.003
      Decay = 0.04
      Sustain = 0.8
      Release = 0.015
      CutOffStart = 1400.0
      CutOffEnd = 350.0
      CutOffSweep = 0.12 }

let padAttack = 0.9
let padRelease = 0.9
let kickLife = 0.33
let hatLife = 0.08

let leadId = 1
let padId = 2
let bassId = 3
let kickId = 4
let hatId = 100

/// <summary>
/// The definitions of the piece: the four parts and one hat for each hit.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="gains">The gain of each part.</param>
/// <returns>The written definitions.</returns>
let definitions tune gains =
    [ Old.definition leadId 1 0.02 (lead tune gains.Lead)
      Old.definition padId 1 0.02 (pad gains.Pad)
      Old.definition bassId 1 0.02 (bass gains.Bass)
      Old.definition kickId 1 0.01 (kick gains.Kick) ]
    @ [ for index, _ in tune.Notes |> List.filter (fun note -> note.Part = "hat") |> List.indexed ->
            Old.definition (hatId + index) 1 0.01 (hat (uint64 (7 + index)) gains.Hat) ]

/// <summary>
/// The start and the length of a note in seconds.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="note">The note.</param>
/// <returns>The start and the length.</returns>
let secondsOfNote tune note =
    secondsOfBeat tune note.Start, secondsOfBeat tune note.Length

/// <summary>
/// The events of one note of a monophonic voice: its pitch, its cut-off and its level over time.
/// </summary>
/// <param name="id">The instance.</param>
/// <param name="shape">The shape of the voice.</param>
/// <param name="tune">The tune.</param>
/// <param name="note">The note.</param>
/// <returns>The timed events.</returns>
let noteEvents id shape tune note =
    let on, length = secondsOfNote tune note
    let off = on + length
    let ramp parameter target seconds = Old.rampOver id parameter target (InSeconds seconds)

    [ Old.atSecond on (Old.set id "pitch" (hertzOfNote note.Pitch))
      Old.atSecond on (Old.set id "cutoff" shape.CutOffStart)
      Old.writtenAtSecond on (ramp "cutoff" shape.CutOffEnd shape.CutOffSweep)
      Old.writtenAtSecond on (ramp "level" note.Level shape.Attack)
      Old.writtenAtSecond (on + shape.Attack) (ramp "level" (note.Level * shape.Sustain) shape.Decay)
      Old.writtenAtSecond off (ramp "level" 0.0 shape.Release) ]

/// <summary>
/// The events of a monophonic voice: its start, then each note.
/// </summary>
/// <param name="start">The event that starts the voice.</param>
/// <param name="id">The instance.</param>
/// <param name="shape">The shape of the voice.</param>
/// <param name="tune">The tune.</param>
/// <param name="notes">The notes.</param>
/// <returns>The timed events.</returns>
let monophonic start id shape tune notes =
    start :: (notes |> List.collect (noteEvents id shape tune))

/// <summary>
/// The event that starts an instance of a definition at the first second, silent.
/// </summary>
/// <param name="definition">The definition.</param>
/// <param name="instance">The instance.</param>
/// <returns>The timed event.</returns>
let startAt definition instance =
    Old.atSecond 0.0 (Old.start definition instance [ "level", 0.0 ])

/// <summary>
/// The events of the chords of the pad, which alternate between two instances.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="notes">The notes of the pad.</param>
/// <returns>The timed events.</returns>
let chords tune notes =
    notes
    |> List.groupBy _.Start
    |> List.sortBy fst
    |> List.mapi (fun index (start, tones) ->
        let id = padId * 10 + index % 2
        let on = secondsOfBeat tune start
        let off = on + secondsOfBeat tune (List.head tones).Length
        let ramp target seconds = Old.rampOver id "level" target (InSeconds seconds)

        [ for number, tone in List.indexed (tones |> List.sortBy _.Pitch) do
              yield Old.atSecond on (Old.set id $"f{number + 1}" (hertzOfNote tone.Pitch))
          yield Old.writtenAtSecond on (ramp (List.head tones).Level padAttack)
          yield Old.writtenAtSecond off (ramp 0.0 padRelease) ])
    |> List.concat

/// <summary>
/// The events of the hits of a percussion part: a start and a release for each.
/// </summary>
/// <param name="definitionOf">The definition of the hit at an index.</param>
/// <param name="firstId">The instance of the first hit.</param>
/// <param name="life">The seconds after which a hit is released.</param>
/// <param name="arguments">The arguments a note starts with.</param>
/// <param name="tune">The tune.</param>
/// <param name="notes">The notes of the part.</param>
/// <returns>The timed events.</returns>
let hits definitionOf firstId life arguments tune notes =
    notes
    |> List.mapi (fun index note ->
        let on, _ = secondsOfNote tune note
        let id = firstId + index

        [ Old.atSecond on (Old.start (definitionOf index) id (arguments note))
          Old.atSecond (on + life) (Old.release id) ])
    |> List.concat

/// <summary>
/// The events of the piece for the parts asked, all in the middle.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="parts">The names of the parts to play.</param>
/// <returns>The timed events.</returns>
let events tune parts =
    let notesOf part =
        tune.Notes |> List.filter (fun note -> note.Part = part && List.contains part parts)

    let leadVoice =
        match notesOf "lead" with
        | [] -> []
        | notes -> monophonic (startAt leadId leadId) leadId leadShape tune notes

    let padVoices =
        match notesOf "pad" with
        | [] -> []
        | notes -> [ startAt padId (padId * 10); startAt padId (padId * 10 + 1) ] @ chords tune notes

    let bassVoice =
        match notesOf "bass" with
        | [] -> []
        | notes -> monophonic (startAt bassId bassId) bassId bassShape tune notes

    let kicks =
        hits
            (fun _ -> kickId)
            1000
            kickLife
            (fun note -> [ "pitch", hertzOfNote note.Pitch; "level", note.Level ])
            tune
            (notesOf "kick")

    let hats =
        hits (fun index -> hatId + index) 2000 hatLife (fun note -> [ "level", note.Level ]) tune (notesOf "hat")

    leadVoice @ padVoices @ bassVoice @ kicks @ hats

/// <summary>
/// The length of the render in samples: the bars and the tail.
/// </summary>
/// <param name="rate">The sample rate.</param>
/// <param name="tune">The tune.</param>
/// <returns>The samples.</returns>
let lengthInSamples rate tune =
    int (Math.Round((secondsOfBeat tune (float (tune.Bars * 4)) + tune.Tail) * float rate))

/// <summary>
/// The tune as the stored score file writes it.
/// </summary>
/// <param name="path">The path of the file.</param>
/// <returns>The tune.</returns>
let readTune path =
    use document = JsonDocument.Parse(File.ReadAllText path)
    let root = document.RootElement

    { Bpm = root.GetProperty("tempo_bpm").GetDouble()
      Bars = root.GetProperty("bars").GetInt32()
      Tail = root.GetProperty("tail_seconds").GetDouble()
      Notes =
        [ for each in root.GetProperty("notes").EnumerateArray() ->
              { Part = each.GetProperty("part").GetString()
                Start = each.GetProperty("start").GetDouble()
                Length = each.GetProperty("length").GetDouble()
                Pitch = each.GetProperty("note").GetInt32()
                Level = each.GetProperty("level").GetDouble() } ] }

/// <summary>
/// The gains the contest's calibration gave the engine's side.
/// </summary>
/// <param name="path">The path of the calibration file.</param>
/// <returns>The gains.</returns>
let readGains path =
    use document = JsonDocument.Parse(File.ReadAllText path)
    let part = document.RootElement.GetProperty "fonia"

    { Lead = part.GetProperty("lead").GetDouble()
      Pad = part.GetProperty("pad").GetDouble()
      Bass = part.GetProperty("bass").GetDouble()
      Kick = part.GetProperty("kick").GetDouble()
      Hat = part.GetProperty("hat").GetDouble() }

/// <summary>
/// Renders the piece, mono, at 48000 hertz, by the older functions of the engine: the monophonic voices, the effects in the patches.
/// </summary>
/// <param name="tune">The tune.</param>
/// <param name="gains">The gain of each part.</param>
/// <param name="parts">The names of the parts to play.</param>
/// <returns>The samples of the mix, or the engine's fault.</returns>
let render tune gains parts =
    Old.render 48000 24 0.01 4096 (definitions tune gains) (events tune parts) (lengthInSamples 48000 tune)
    |> Result.map fst
