module Fonia.Engine.Tests.BusScoreRenderTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.BusSupport

let private events = declared "fx" echoBusId :: startedInto 0L voiceId 1 "fx"

/// <summary>
/// The offline render of the written score with room for buses is the same bits as the engine played by calls of the same length.
/// </summary>
[<Fact>]
let ``a score rendered with room for buses is what the engine gives by calls of the same length`` () =
    let heard, _, _ = playedIn (busEngineOf MixedOnly 8 4) (scheduled events) 700 3000

    match Score.renderWithBuses 48000 8 4 0.01 700 (written ()) events 3000 with
    | Ok(output, journal) ->
        sameBits "the bus render of the score" heard output
        Assert.Empty(Score.refusals journal)
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"

/// <summary>
/// A bus capacity below zero is refused as a fault of the buses, not of the engine, and a score with no bus event renders as `render` does.
/// </summary>
[<Fact>]
let ``a capacity the engine refuses is a fault of the buses and a score without buses is the same as render`` () =
    match Score.renderWithBuses 48000 8 -1 0.01 700 (written ()) events 3000 with
    | Error(BusesNotMade _) -> ()
    | other -> Assert.Fail $"expected the buses refused, got %A{other}"

    let plain = [ Score.at 0L<sample> (Score.start voiceId 1 []) ]

    match Score.render 48000 8 0.01 700 (written ()) plain 3000, Score.renderWithBuses 48000 8 4 0.01 700 (written ()) plain 3000 with
    | Ok(first, _), Ok(second, _) -> sameBits "a score with no bus" first second
    | first, second -> Assert.Fail $"a score was not rendered: %A{first} %A{second}"
