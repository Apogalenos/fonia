module Fonia.Phrase.Tests.HandWrittenTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support
open System

module Old = Fonia.Engine.Score

let private riff =
    [ A4, 0.5<beat>
      C5, 0.5<beat>
      E5, 1.0<beat>
      D5, 2.0<beat> ]

/// <summary>
/// The arguments of a note at its pitch, written by hand with the older vocabulary.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The one setting, pitch in hertz.</returns>
let private pitched note =
    [ "pitch", Note.frequency Tuning.standard note / 1.0<Hz> ]

/// <summary>
/// Checks a compiled phrase against the definitions and events written by hand and returns the compiled score.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <param name="sounds">The definitions written by hand.</param>
/// <param name="events">The events written by hand.</param>
/// <returns>The compiled score.</returns>
let private compared phrase sounds events =
    let compiled = compiledOf phrase
    same sounds compiled.Sounds
    same events compiled.Events
    compiled

/// <summary>
/// Checks that two arrays of samples have the same length and the same bits at every element.
/// </summary>
/// <param name="expected">The samples rendered by hand with the older vocabulary.</param>
/// <param name="actual">The samples rendered from the compiled score.</param>
/// <returns>The unit.</returns>
let private sameSamples expected actual =
    same (Array.length expected) (Array.length actual)

    expected
    |> Array.iteri (fun index sample ->
        let expectedBits = BitConverter.SingleToInt32Bits sample
        let actualBits = BitConverter.SingleToInt32Bits (Array.item index actual)

        if expectedBits <> actualBits then
            Assert.Fail $"at sample {index} expected bits {expectedBits} but got {actualBits}")

/// <summary>
/// Checks that a compiled score renders at a tail to the bits the older score renders to by hand.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <param name="tail">The tail after the last removal, in seconds.</param>
/// <param name="voices">The voices the older render is given.</param>
/// <param name="total">The samples rendered in all, the length plus the tail in samples.</param>
/// <param name="sounds">The definitions written by hand.</param>
/// <param name="events">The events written by hand.</param>
/// <returns>The unit.</returns>
let private renderedSame compiled tail voices total sounds events =
    let rendered =
        match Score.render tail compiled with
        | Ok samples -> samples
        | Error fault -> failwithf "the compiled score was refused: %A" fault

    let expected =
        match Old.render 48000 voices 0.005 512 sounds events total with
        | Ok(samples, _) -> samples
        | Error fault -> failwithf "the hand-written score was refused: %A" fault

    same total (Array.length rendered)
    same total (Array.length expected)
    sameSamples expected rendered
    same false (rendered |> Array.forall (fun sample -> sample = 0.0f))

/// <summary>
/// Checks that one note compiles to one definition, a start at zero and a release at one beat.
/// </summary>
[<Fact>]
let ``one note compiles to one definition and a start and release at the beat's samples`` () =
    let phrase = Phrase.note bell A4 1.0<beat> |> Phrase.tempo 120.0<bpm>

    compared
        phrase
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 24000 1 ]
    |> ignore

/// <summary>
/// Checks that the riff and the riff repeated twice compile to the hand-written definitions and events.
/// </summary>
[<Fact>]
let ``the riff and the riff repeated twice compile to the hand-written definitions and events`` () =
    let phrase = Phrase.notes bell riff |> Phrase.tempo 120.0<bpm>

    compared
        phrase
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 12000 1
          startedAt 12000 1 2 (pitched C5)
          releasedAt 24000 2
          startedAt 24000 1 3 (pitched E5)
          releasedAt 48000 3
          startedAt 48000 1 4 (pitched D5)
          releasedAt 96000 4 ]
    |> ignore

    let repeated = Phrase.notes bell riff |> Phrase.repeat 2 |> Phrase.tempo 120.0<bpm>

    compared
        repeated
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 12000 1
          startedAt 12000 1 2 (pitched C5)
          releasedAt 24000 2
          startedAt 24000 1 3 (pitched E5)
          releasedAt 48000 3
          startedAt 48000 1 4 (pitched D5)
          releasedAt 96000 4
          startedAt 96000 1 5 (pitched A4)
          releasedAt 108000 5
          startedAt 108000 1 6 (pitched C5)
          releasedAt 120000 6
          startedAt 120000 1 7 (pitched E5)
          releasedAt 144000 7
          startedAt 144000 1 8 (pitched D5)
          releasedAt 192000 8 ]
    |> ignore

/// <summary>
/// Checks that two parts together number the sounds and instances by start and document order and order simultaneous events.
/// </summary>
[<Fact>]
let ``two parts together compile to two definitions and three instances with simultaneous events in order`` () =
    let phrase =
        Phrase.together
            [ Phrase.notes bell [ A4, 1.0<beat>; C5, 1.0<beat> ]
              Phrase.note organ E3 2.0<beat> ]
        |> Phrase.tempo 120.0<bpm>

    compared
        phrase
        [ writtenBy 1 0.05 120.0<bpm> bell
          writtenBy 2 1.0 120.0<bpm> organ ]
        [ startedAt 0 1 1 (pitched A4)
          startedAt 0 2 2 (pitched E3)
          releasedAt 24000 1
          startedAt 24000 1 3 (pitched C5)
          releasedAt 48000 2
          releasedAt 48000 3 ]
    |> ignore

/// <summary>
/// Checks that a shift delays a note and that a rest is a gap made by shifting the empty phrase.
/// </summary>
[<Fact>]
let ``a shift delays a note and a rest is a gap made by shifting the empty phrase`` () =
    let shifted =
        Phrase.shift 2.0<beat> (Phrase.note bell A4 1.0<beat>)
        |> Phrase.tempo 120.0<bpm>

    compared
        shifted
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 48000 1 1 (pitched A4)
          releasedAt 72000 1 ]
    |> ignore

    let rested =
        Phrase.after
            [ Phrase.note bell A4 1.0<beat>
              Phrase.rest 1.0<beat>
              Phrase.note bell C5 1.0<beat> ]
        |> Phrase.tempo 120.0<bpm>

    compared
        rested
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 24000 1
          startedAt 48000 1 2 (pitched C5)
          releasedAt 72000 2 ]
    |> ignore

/// <summary>
/// Checks that a chord starts and releases its three notes at the same samples in instance order.
/// </summary>
[<Fact>]
let ``a chord starts and releases its three notes at the same samples in instance order`` () =
    let phrase =
        Phrase.chords organ [ [ A2; C3; E3 ], 4.0<beat> ]
        |> Phrase.tempo 120.0<bpm>

    compared
        phrase
        [ writtenBy 1 1.0 120.0<bpm> organ ]
        [ startedAt 0 1 1 (pitched A2)
          startedAt 0 1 2 (pitched C3)
          startedAt 0 1 3 (pitched E3)
          releasedAt 96000 1
          releasedAt 96000 2
          releasedAt 96000 3 ]
    |> ignore

/// <summary>
/// Checks that a setting adds its argument, replaces an earlier setting of the same port and reaches every note of the phrase.
/// </summary>
[<Fact>]
let ``a setting adds its argument replaces the earlier one and reaches every note`` () =
    let single =
        Phrase.note organ A4 1.0<beat>
        |> Phrase.setting Port.cutoff 800.0<Hz>
        |> Phrase.tempo 120.0<bpm>

    compared
        single
        [ writtenBy 1 1.0 120.0<bpm> organ ]
        [ startedAt 0 1 1 [ "pitch", Note.frequency Tuning.standard A4 / 1.0<Hz>; "cutoff", 800.0 ]
          releasedAt 24000 1 ]
    |> ignore

    let replaced =
        Phrase.note organ A4 1.0<beat>
        |> Phrase.setting Port.cutoff 800.0<Hz>
        |> Phrase.setting Port.cutoff 1200.0<Hz>
        |> Phrase.tempo 120.0<bpm>

    compared
        replaced
        [ writtenBy 1 1.0 120.0<bpm> organ ]
        [ startedAt 0 1 1 [ "pitch", Note.frequency Tuning.standard A4 / 1.0<Hz>; "cutoff", 1200.0 ]
          releasedAt 24000 1 ]
    |> ignore

    let both =
        Phrase.notes organ [ A4, 1.0<beat>; C5, 1.0<beat> ]
        |> Phrase.setting Port.cutoff 800.0<Hz>
        |> Phrase.tempo 120.0<bpm>

    compared
        both
        [ writtenBy 1 1.0 120.0<bpm> organ ]
        [ startedAt 0 1 1 [ "pitch", Note.frequency Tuning.standard A4 / 1.0<Hz>; "cutoff", 800.0 ]
          releasedAt 24000 1
          startedAt 24000 1 2 [ "pitch", Note.frequency Tuning.standard C5 / 1.0<Hz>; "cutoff", 800.0 ]
          releasedAt 48000 2 ]
    |> ignore

/// <summary>
/// Checks that a hit releases at its attack and decay in samples, shifts by beats and takes no room after it.
/// </summary>
[<Fact>]
let ``a hit releases after its attack and decay shifts by beats and takes no room`` () =
    let hit = Phrase.hit bell C1 |> Phrase.tempo 120.0<bpm>

    compared
        hit
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched C1)
          releasedAt 7440 1 ]
    |> ignore

    let placed =
        Phrase.at [ 1.0<beat>, Phrase.hit bell C1 ]
        |> Phrase.tempo 120.0<bpm>

    compared
        placed
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 24000 1 1 (pitched C1)
          releasedAt 31440 1 ]
    |> ignore

    let followed =
        Phrase.after [ Phrase.hit bell C1; Phrase.note bell A4 1.0<beat> ]
        |> Phrase.tempo 120.0<bpm>

    compared
        followed
        [ writtenBy 1 0.05 120.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched C1)
          startedAt 0 1 2 (pitched A4)
          releasedAt 7440 1
          releasedAt 24000 2 ]
    |> ignore

/// <summary>
/// Checks that a note on a sound with no envelope compiles with the default release of five milliseconds.
/// </summary>
[<Fact>]
let ``a note on a sound with no envelope compiles with the default release`` () =
    let phrase = Phrase.note plain A4 1.0<beat> |> Phrase.tempo 120.0<bpm>

    compared
        phrase
        [ writtenBy 1 0.005 120.0<bpm> plain ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 24000 1 ]
    |> ignore

/// <summary>
/// Checks that the riff at 124 beats a minute lands on the samples rounded from the exact beat positions.
/// </summary>
[<Fact>]
let ``the riff at 124 beats a minute lands on the samples rounded from exact beat positions`` () =
    let phrase = Phrase.notes bell riff |> Phrase.tempo 124.0<bpm>

    compared
        phrase
        [ writtenBy 1 0.05 124.0<bpm> bell ]
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 11613 1
          startedAt 11613 1 2 (pitched C5)
          releasedAt 23226 2
          startedAt 23226 1 3 (pitched E5)
          releasedAt 46452 3
          startedAt 46452 1 4 (pitched D5)
          releasedAt 92903 4 ]
    |> ignore

/// <summary>
/// Checks that the riff, the together phrase and the hit render bit for bit as the older score renders them by hand.
/// </summary>
[<Fact>]
let ``the riff the together phrase and the hit render bit for bit as the older score renders them by hand`` () =
    let riffSounds = [ writtenBy 1 0.05 120.0<bpm> bell ]

    let riffEvents =
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 12000 1
          startedAt 12000 1 2 (pitched C5)
          releasedAt 24000 2
          startedAt 24000 1 3 (pitched E5)
          releasedAt 48000 3
          startedAt 48000 1 4 (pitched D5)
          releasedAt 96000 4 ]

    let riffPhrase = Phrase.notes bell riff |> Phrase.tempo 120.0<bpm>
    let riffCompiled = compared riffPhrase riffSounds riffEvents
    renderedSame riffCompiled 0.0<s> 2 98400 riffSounds riffEvents
    renderedSame riffCompiled 0.1<s> 2 103200 riffSounds riffEvents

    let togetherSounds =
        [ writtenBy 1 0.05 120.0<bpm> bell
          writtenBy 2 1.0 120.0<bpm> organ ]

    let togetherEvents =
        [ startedAt 0 1 1 (pitched A4)
          startedAt 0 2 2 (pitched E3)
          releasedAt 24000 1
          startedAt 24000 1 3 (pitched C5)
          releasedAt 48000 2
          releasedAt 48000 3 ]

    let togetherPhrase =
        Phrase.together
            [ Phrase.notes bell [ A4, 1.0<beat>; C5, 1.0<beat> ]
              Phrase.note organ E3 2.0<beat> ]
        |> Phrase.tempo 120.0<bpm>

    let togetherCompiled = compared togetherPhrase togetherSounds togetherEvents
    renderedSame togetherCompiled 0.0<s> 3 96000 togetherSounds togetherEvents
    renderedSame togetherCompiled 0.1<s> 3 100800 togetherSounds togetherEvents

    let hitSounds = [ writtenBy 1 0.05 120.0<bpm> bell ]
    let hitEvents = [ startedAt 0 1 1 (pitched C1); releasedAt 7440 1 ]
    let hitPhrase = Phrase.hit bell C1 |> Phrase.tempo 120.0<bpm>
    let hitCompiled = compared hitPhrase hitSounds hitEvents
    renderedSame hitCompiled 0.0<s> 1 9840 hitSounds hitEvents
    renderedSame hitCompiled 0.1<s> 1 14640 hitSounds hitEvents
