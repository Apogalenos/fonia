module Fonia.Phrase.Tests.ExampleTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

/// <summary>
/// Runs the examples of the documentation of the makers of a phrase, line for line.
/// </summary>
[<Fact>]
let ``the examples of the makers of a phrase run`` () =
    let tone = Synth.saw Port.pitch
    let struck = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    let filtered = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)

    let single = Phrase.note tone A4 1.0<beat>
    let hit = Phrase.hit struck C1
    let set = Phrase.note filtered A4 1.0<beat> |> Phrase.setting Port.cutoff 800.0<Hz>
    let sequence = [ Phrase.note tone A4 1.0<beat>; Phrase.note tone C5 1.0<beat> ] |> Phrase.after
    let chord = [ Phrase.note tone A4 1.0<beat>; Phrase.note tone C5 2.0<beat> ] |> Phrase.together
    let later = Phrase.note tone A4 1.0<beat> |> Phrase.shift 2.0<beat>

    let rested =
        [ Phrase.note tone A4 1.0<beat>; Phrase.rest 1.0<beat>; Phrase.note tone C5 1.0<beat> ]
        |> Phrase.after

    let repeated = Phrase.note tone A4 1.0<beat> |> Phrase.repeat 4
    let paced = Phrase.note tone A4 1.0<beat> |> Phrase.tempo 124.0<bpm>
    let run = [ A4, 0.5<beat>; C5, 0.5<beat> ] |> Phrase.notes tone
    let harmony = [ [ A2; C3; E3 ], 8.0<beat> ] |> Phrase.chords tone
    let beats = [ for beat in 0 .. 3 -> float beat * 1.0<beat>, Phrase.hit struck C1 ] |> Phrase.at
    let measured = Phrase.note tone A4 1.5<beat> |> Phrase.repeat 2 |> Phrase.length

    same single (Phrase.after [ single; Phrase.empty ])
    same (Beats.length 3.0<beat> |> Result.toOption) (measured |> Result.toOption)

    for phrase in [ single; hit; set; sequence; chord; later; rested; repeated; paced; run; harmony; beats ] do
        same true (Phrase.length phrase |> Result.isOk)

/// <summary>
/// Runs the examples of the documentation of compiling and rendering, line for line.
/// </summary>
[<Fact>]
let ``the examples of compiling and rendering run`` () =
    let tone = Synth.saw Port.pitch
    let compiled = Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm> |> Score.compile 48000<Hz>
    same true (Result.isOk compiled)

    let pluck = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

    let samples =
        Phrase.note pluck A4 1.0<beat>
        |> Phrase.tempo 120.0<bpm>
        |> Score.compile 8000<Hz>
        |> Result.map (Score.render 0.1<s>)

    match samples with
    | Ok(Ok rendered) -> same true (Array.length rendered > 4000)
    | Ok(Error fault) -> Assert.Fail $"not rendered: %A{fault}"
    | Error faults -> Assert.Fail $"not compiled: %A{faults}"
