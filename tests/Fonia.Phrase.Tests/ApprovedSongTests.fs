module Fonia.Phrase.Tests.ApprovedSongTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support
open Fonia.Phrase.Tests.ApprovedLinesTests

module Old = Fonia.Engine.Score

let swell =
    Flow.towards 4000.0<Hz>
    |> Flow.lastingBeats 8.0<beat>
    |> Flow.ease Ease.smooth

let wobble =
    Flow.sine 5.0<Hz>
    |> Flow.scale 12.0<cent>

let vibrato = Layer.named "vibrato"

let steering =
    [ 0.0<beat>, Steer.towards Port.cutoff swell
      8.0<beat>, Steer.bend Port.pitch vibrato wobble
      12.0<beat>, Steer.unmodulate Port.pitch vibrato ]

let piece =
    Phrase.together
        [ melody |> Phrase.steer steering
          chords |> Phrase.through (Reverb.hall { Reverb.medium with Wet = 0.35 })
          drums ]
    |> Phrase.tempo 124.0<bpm>

/// <summary>
/// The approved song with its steering and its group through the hall compiles as written, and the engine accepts every one of its events: the lowered score rendered with room for the one bus has no refusal in its journal.
/// </summary>
/// <remarks>
/// By hand: the third copy of the riff, beats 8 to 12, has four notes (A4 at 8, C5 at 8.5, E5 at 9, D5 at 10), and the first of the fourth copy starts at 12; the vibrato is sent to those four and inherited by the fifth, which has it taken away in the same sample, the D5 being released at 12; six notes of the chords are routed to the one bus.
/// </remarks>
[<Fact>]
let ``the approved song with steering and a group compiles as written and the engine refuses nothing`` () =
    let compiled = compiledOf piece
    same 38 (compiled.Events |> startsOf |> List.length)

    let count predicate =
        compiled.Events
        |> List.filter (fun { What = what } -> match what with Fonia.Engine.Direct event -> predicate event | _ -> false)
        |> List.length

    same 1 (count (fun event -> match event with Fonia.Engine.DeclareBus _ -> true | _ -> false))
    same 1 (count (fun event -> match event with Fonia.Engine.RemoveBus _ -> true | _ -> false))
    same 6 (count (fun event -> match event with Fonia.Engine.RouteInstance _ -> true | _ -> false))
    same 1 (count (fun event -> match event with Fonia.Engine.RemoveModulation _ -> true | _ -> false))
    same 5 (count (fun event -> match event with Fonia.Engine.SendFlow(_, _, Fonia.Engine.Layer.Ratio _, _, _, _) -> true | _ -> false))

    let last =
        compiled.Events
        |> List.map (fun { When = moment } -> match moment with Fonia.Engine.OnClock at -> int (at / 1L<Fonia.Primitives.sample>) | Fonia.Engine.InSeconds _ -> 0)
        |> List.max

    match Old.renderWithBuses 48000 40 1 0.005 512 compiled.Sounds compiled.Events (last + 48000) with
    | Ok(samples, journal) ->
        same [] (Old.refusals journal)
        same true (samples |> Array.exists (fun sample -> abs sample > 0.01f))
    | Error fault -> Assert.Fail $"the approved song was not rendered: %A{fault}"
