module Fonia.Phrase.Tests.ApprovedLinesTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

let lead =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.8)
    |> Synth.level 0.2
    |> Delay.echo { Delay.dotted with Feedback = 0.45 }

let pad =
    Synth.saw Port.pitch
    |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ]
    |> Synth.envelope { Envelope.pad with Attack = 1.4<s> }
    |> Filter.lowPassAt 1600.0<Hz> (Q 0.7)

let kick =
    Synth.sine Port.pitch
    |> Synth.envelope { Envelope.pluck with Decay = 0.22<s> }

let riff =
    [ A4, 0.5<beat>
      C5, 0.5<beat>
      E5, 1.0<beat>
      D5, 2.0<beat> ]

/// <summary>
/// How bright a note is played: its cut-off in hertz.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The cut-off.</returns>
let brightness note =
    match note with
    | Octave octave when octave < 3 -> 800.0<Hz>
    | Raised -> 2400.0<Hz>
    | _ -> 1600.0<Hz>

let melody =
    [ for note, length in riff ->
          Phrase.note lead note length
          |> Phrase.setting Port.cutoff (brightness note) ]
    |> Phrase.after
    |> Phrase.repeat 4

let chords =
    [ [ A2; C3; E3 ], 8.0<beat>
      [ F2; A2; C3 ], 8.0<beat> ]
    |> Phrase.chords pad

let drums =
    [ for beat in 0.0<beat> .. 1.0<beat> .. 15.0<beat> -> beat, Phrase.hit kick C1 ]
    |> Phrase.at

let song =
    Phrase.together
        [ melody
          chords
          drums ]
    |> Phrase.tempo 124.0<bpm>

let short = riff |> Phrase.notes lead |> Phrase.repeat 4

/// <summary>
/// The approved lines of the sounds, the riff, the melody, the chords, the drums and the song compile against the real library as written, the song to 38 instances of three definitions.
/// </summary>
[<Fact>]
let ``the approved lines of the song compile as written to thirty-eight instances of three sounds`` () =
    let compiled = compiledOf song
    same 3 (List.length compiled.Sounds)
    same 76 (List.length compiled.Events)
    same 38 (compiled.Events |> startsOf |> List.length)
    same [ 1L; 2L; 3L ] (definitionNumbers compiled)

/// <summary>
/// The short form of the riff is the same four notes four times.
/// </summary>
[<Fact>]
let ``the short form of the riff is the melody's notes four times`` () =
    same (Phrase.notes lead riff |> Phrase.repeat 4) short
    same 16 (compiledOf (short |> Phrase.tempo 124.0<bpm>) |> _.Events |> startsOf |> List.length)

/// <summary>
/// The numbering of the song: the instances in the order they start, the ties in the order the song is written, the definitions in the order the sounds first start.
/// </summary>
[<Fact>]
let ``the song's first thirteen instances and the second chord are numbered by start and then by the order written`` () =
    let starts = compiledOf song |> _.Events |> startsOf
    let first = starts |> List.truncate 13

    same
        [ 1L, 1L; 2L, 2L; 2L, 3L; 2L, 4L; 3L, 5L
          1L, 6L
          1L, 7L; 3L, 8L
          1L, 9L; 3L, 10L
          3L, 11L
          1L, 12L; 3L, 13L ]
        first

    same [ 1L, 20L; 2L, 21L; 2L, 22L; 2L, 23L; 3L, 24L ] (starts |> List.skip 19 |> List.truncate 5)

/// <summary>
/// A hit of the kick lasts its attack and its decay and then fades by its release.
/// </summary>
[<Fact>]
let ``the kick's hit at the first beat is released after its attack and decay`` () =
    let compiled = Score.compile 48000<Hz> song |> Result.defaultWith (fun faults -> failwithf "%A" faults)

    let releases = compiled.Events |> releasesOf |> List.filter (fun (_, instance) -> instance = 5L)

    same [ 10800L, 5L ] releases

/// <summary>
/// The sixteen hits of the drums are sixteen: the range of whole beats loses none.
/// </summary>
[<Fact>]
let ``the drums line of whole beats gives sixteen hits`` () =
    let beats = [ for beat in 0.0<beat> .. 1.0<beat> .. 15.0<beat> -> beat ]
    same 16 (List.length beats)
    same 15.0<beat> (List.last beats)
    same [ 16 ] [ compiledOf (drums |> Phrase.tempo 124.0<bpm>) |> _.Events |> startsOf |> List.length ]

/// <summary>
/// The song renders offline through the engine to samples that are not silence.
/// </summary>
[<Fact>]
let ``the song renders offline to sound`` () =
    let compiled = Score.compile 22050<Hz> song |> Result.defaultWith (fun faults -> failwithf "%A" faults)

    match Score.render 0.5<s> compiled with
    | Error fault -> Assert.Fail $"the song was not rendered: %A{fault}"
    | Ok samples ->
        same true (Array.length samples > 22050 * 8)
        same true (samples |> Array.exists (fun sample -> abs sample > 0.01f))
