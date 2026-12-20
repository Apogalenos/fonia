module Fonia.Engine.Tests.PlacedSurfaceTests

open System
open Xunit
open Fonia.Engine
open Fonia.Kernels
open Fonia.Place
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// A point of three numbers a test knows to be in range.
/// </summary>
/// <param name="x">The first coordinate in metres.</param>
/// <param name="y">The second coordinate in metres.</param>
/// <param name="z">The third coordinate in metres.</param>
/// <returns>The point.</returns>
let private pointOf x y z =
    match Point.create x y z with
    | Ok point -> point
    | Error fault -> failwith $"a point the test wrote was refused: %A{fault}"

/// <summary>
/// The events a written list becomes at 48000 hertz.
/// </summary>
/// <param name="timed">The written list.</param>
/// <returns>The scheduled events.</returns>
let private events timed = scheduled timed |> List.map _.Event

/// <summary>
/// Starting an instance at a place is the engine's start with that place, the three numbers narrowed to single precision as a parameter is.
/// </summary>
[<Fact>]
let ``starting an instance at a place is the start with that point`` () =
    let arguments = Map.ofList [ ParameterName "pitch", 220.0f ]

    same
        [ StartPlaced(DefinitionId 1L, InstanceId 2L, arguments, pointOf (float 0.1f) 0.0 -2.0) ]
        (events [ Score.writtenAt (samples 10) (Score.startPlaced 1 2 (0.1, 0.0, -2.0) [ "pitch", 220.0 ]) ])

/// <summary>
/// Setting a place and gliding to one are the engine's events; a glide's length is written on either clock.
/// </summary>
[<Fact>]
let ``moving and gliding are the events of a place with their lengths on either clock`` () =
    same
        [ SetPlace(InstanceId 3L, pointOf 1.0 2.0 -3.0)
          RampPlace(InstanceId 3L, pointOf 0.5 0.0 -1.0, 700L<sample>)
          RampPlace(InstanceId 3L, pointOf 0.5 0.0 -1.0, 12000L<sample>) ]
        (events
            [ Score.writtenAtSecond 0.0 (Score.moveTo 3 (1.0, 2.0, -3.0))
              Score.writtenAtSecond 0.5 (Score.glideTo 3 (0.5, 0.0, -1.0) (InSeconds 0.25))
              Score.writtenAt (samples 900) (Score.glideTo 3 (0.5, 0.0, -1.0) (OnClock(samples 700))) ])

/// <summary>
/// A written place event and an ordinary event of one list keep the order of their moments, and ties keep the written order.
/// </summary>
[<Fact>]
let ``places and ordinary events of one list are sequenced together`` () =
    let written =
        [ Score.writtenAt (samples 100) (Score.moveTo 1 (1.0, 0.0, 0.0))
          Score.at (samples 50) (Score.release 1)
          Score.at (samples 100) (Score.release 2) ]

    same [ 50L; 100L; 100L ] (scheduled written |> List.map (fun each -> each.At / 1L<sample>))
    same [ 1L; 2L; 3L ] (scheduled written |> List.map _.Sequence)

    same
        [ ReleaseInstance(InstanceId 1L)
          SetPlace(InstanceId 1L, pointOf 1.0 0.0 0.0)
          ReleaseInstance(InstanceId 2L) ]
        (events written)

/// <summary>
/// A point that is not a point is refused where times are, with the position of its event, together with the times that are refused.
/// </summary>
[<Fact>]
let ``a point that is not a point is refused with its position in the list together with the refused times`` () =
    let written =
        [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.0, nan, 0.0) [])
          Score.at (samples 5) (Score.release 1)
          Score.writtenAtSecond -1.0 (Score.moveTo 1 (1.0, 0.0, 0.0))
          Score.writtenAt (samples 7) (Score.glideTo 1 (0.0, 0.0, infinity) (OnClock(samples 3)))
          Score.writtenAtSecond nan (Score.glideTo 1 (1e300, 0.0, 0.0) (InSeconds 1.0)) ]

    match Score.schedule (rateOf 48000) written with
    | Ok found -> Assert.Fail $"refusals were expected, not %A{found}"
    | Error refusals ->
        let seen =
            refusals
            |> List.map (function
                | PlaceRefused refusal -> "place", refusal.PlacePosition
                | TimeRefused refusal -> "time", refusal.EventPosition
                | PortRefused _ -> "port", -1)

        same [ "place", 0; "time", 2; "place", 3; "time", 4; "place", 4 ] seen

        match refusals with
        | PlaceRefused first :: _ ->
            match first.PlaceFault with
            | CoordinateOutsideRange coordinate -> same true (Double.IsNaN coordinate)
        | other -> Assert.Fail $"a refused place was expected first: %A{other}"

/// <summary>
/// Every refusal of a written score comes out of the one function that renders it, as a value.
/// </summary>
[<Fact>]
let ``a refused point stops a render with the events refused`` () =
    let placed = [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (nan, 0.0, 0.0) []) ]

    match Score.render 48000 4 0.01 4096 (written ()) placed 100 with
    | Error(EventsRefused [ PlaceRefused refusal ]) -> same 0 refusal.PlacePosition
    | other -> Assert.Fail $"a refused place was expected: %A{other |> Result.map ignore}"

/// <summary>
/// A place event in a score rendered to one mixed channel is the refusal the engine gives, in the journal, and the instance sounds in the bed.
/// </summary>
[<Fact>]
let ``a place event in a score rendered to one channel is refused unplaceable in the journal`` () =
    let placed =
        [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 300.0 ])
          Score.writtenAt (samples 100) (Score.moveTo 1 (0.0, 0.0, -1.0))
          Score.writtenAt (samples 150) (Score.startPlaced 1 2 (0.5, 0.0, -1.0) [ "pitch", 300.0 ])
          Score.writtenAt (samples 200) (Score.glideTo 1 (0.0, 0.0, -2.0) (OnClock(samples 50))) ]

    match Score.render 48000 4 0.01 4096 (written ()) placed 400 with
    | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
    | Ok(heard, journal) ->
        let lines = journal.Entries |> List.map (lineOf true)
        same 4 (List.length lines)
        same [ "applied"; "refused unplaceable"; "refused unplaceable"; "refused unplaceable" ] (lines |> List.map (fun line -> if line.StartsWith "applied" then "applied" else line.Substring(0, 19)))
        same 400 (Array.length heard)
        same true (heard |> Array.exists (fun each -> each <> 0.0f))

/// <summary>
/// A layout that cannot be built is the layout's own refusal, so the render never meets one.
/// </summary>
[<Fact>]
let ``loudspeakers out of one plane are the layouts own typed refusal`` () =
    match Layout.ofDegrees [ LoudspeakerAt(30.0<degree>, 0.0<degree>); LoudspeakerAt(-30.0<degree>, 20.0<degree>) ] with
    | Error(LoudspeakersShareAGreatCircle channels) -> same [ 0; 1 ] channels
    | other -> Assert.Fail $"a layout on one tilted circle was expected: %A{other |> Result.map ignore}"
