module Fonia.Engine.Tests.ScoreMomentTests

open System
open System.IO
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport

/// <summary>
/// The samples a list of moments written in seconds falls on at a rate, in the order written.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <param name="moments">The moments in seconds.</param>
/// <returns>The samples.</returns>
let private samplesOf hertz moments =
    moments
    |> List.map (fun seconds -> Score.atSecond seconds (Score.release 1))
    |> Score.schedule (rateOf hertz)
    |> function
        | Ok found -> found |> List.map _.At |> List.sort
        | Error refusals -> failwith $"a moment was refused: %A{refusals}"

/// <summary>
/// A moment in seconds is the nearest sample with halves to even, by hand at 44100, 48000 and 96000.
/// </summary>
[<Fact>]
let ``a moment in seconds is the nearest sample at 44100, 48000 and 96000`` () =
    same [ 0L<sample>; 5512L<sample>; 16538L<sample>; 22050L<sample> ] (samplesOf 44100 [ 0.0; 0.125; 0.375; 0.5 ])
    same [ 0L<sample>; 6000L<sample>; 18000L<sample>; 48000L<sample> ] (samplesOf 48000 [ 0.0; 0.125; 0.375; 1.0 ])
    same [ 0L<sample>; 960L<sample>; 12000L<sample>; 36000L<sample> ] (samplesOf 96000 [ 0.0; 0.01; 0.125; 0.375 ])

/// <summary>
/// A moment on the clock is the sample it names, whatever the rate.
/// </summary>
[<Fact>]
let ``a moment on the clock is the sample it names at every rate`` () =
    for hertz in [ 44100; 48000; 96000 ] do
        match Score.schedule (rateOf hertz) [ Score.at (samples 5500) (Score.release 1) ] with
        | Ok [ only ] -> same 5500L<sample> only.At
        | other -> Assert.Fail $"one event was expected: %A{other}"

/// <summary>
/// A ramp's duration in seconds is the nearest sample with halves to even, by hand at 44100, 48000 and 96000.
/// </summary>
[<Fact>]
let ``a ramp duration in seconds is the nearest sample at 44100, 48000 and 96000`` () =
    let lasting hertz seconds =
        match Score.schedule (rateOf hertz) [ Score.place (OnClock(samples 0)) (Score.rampOver 3 "level" 0.5 (InSeconds seconds)) ] with
        | Ok [ only ] ->
            match only.Event with
            | RampParameter(_, _, _, duration) -> duration
            | other -> failwith $"a ramp was expected: %A{other}"
        | other -> failwith $"one event was expected: %A{other}"

    same 5512L<sample> (lasting 44100 0.125)
    same 16538L<sample> (lasting 44100 0.375)
    same 12000L<sample> (lasting 48000 0.25)
    same 24000L<sample> (lasting 96000 0.25)
    same 960L<sample> (lasting 96000 0.01)
    same 0L<sample> (lasting 48000 0.0)

/// <summary>
/// A ramp written with a duration on the clock keeps the samples, and equals the plain ramp.
/// </summary>
[<Fact>]
let ``a ramp over samples is the plain ramp`` () =
    match Score.schedule (rateOf 96000) [ Score.place (OnClock(samples 7)) (Score.rampOver 3 "level" 0.5 (OnClock(samples 4000))) ] with
    | Ok [ only ] ->
        same (Score.ramp 3 "level" 0.5 (samples 4000)) only.Event
        same 7L<sample> only.At
    | other -> Assert.Fail $"one event was expected: %A{other}"

/// <summary>
/// The same score written in seconds and rendered at two rates puts its events at the same seconds within half a sample.
/// </summary>
[<Fact>]
let ``a score in seconds places its events at the same seconds at two rates`` () =
    let moments = [ 0.0; 0.003; 0.0171; 0.125; 0.25; 0.3333; 0.5; 1.2345 ]

    for hertz in [ 44100; 48000; 96000 ] do
        let placed = samplesOf hertz moments

        for each, seconds in List.zip placed moments do
            same true (abs (float (each / 1L<sample>) / float hertz - seconds) <= 0.5 / float hertz + 1e-12)

/// <summary>
/// A score with three bad times is refused whole with the three refusals, their positions and their numbers, and renders nothing.
/// </summary>
[<Fact>]
let ``a score with three bad times returns the three refusals and renders nothing`` () =
    let patch = quietTone ()

    let written =
        [ Score.atSecond 0.0 (Score.start 1 1 [])
          Score.atSecond -0.25 (Score.release 1)
          Score.at (samples 100) (Score.release 1)
          Score.atSecond nan (Score.release 1)
          Score.place (OnClock(samples 0)) (Score.rampOver 1 "level" 0.5 (InSeconds 1e300)) ]

    match Score.render 48000 4 0.01 4096 [ Score.definition 1 1 0.02 patch ] written 100 with
    | Error(EventsRefused events) ->
        let refusals = events |> List.choose (function TimeRefused refusal -> Some refusal | PlaceRefused _ -> None | PortRefused _ -> None)
        let seen = refusals |> List.map (fun each -> each.EventPosition, each.RefusedSlot, each.RefusalReason)

        same
            [ 1, EventMoment, TimeBelowZero
              3, EventMoment, TimeNotANumber
              4, RampLength, TimeTooLarge ]
            seen

        match refusals |> List.map _.RefusedTime with
        | [ InSeconds early; InSeconds missing; InSeconds long ] -> same (true, true, true) (early = -0.25, Double.IsNaN missing, long = 1e300)
        | other -> Assert.Fail $"three times in seconds were expected: %A{other}"

    | other -> Assert.Fail $"the refusals were expected: %A{other |> Result.map ignore}"

/// <summary>
/// An infinity, a time too long for the clock and a negative time are refused with their reasons, at schedule.
/// </summary>
[<Fact>]
let ``a time that cannot be a sample is refused with its reason`` () =
    let reasonOf seconds =
        match Score.schedule (rateOf 48000) [ Score.atSecond seconds (Score.release 1) ] with
        | Error [ TimeRefused only ] -> Some(only.EventPosition, only.RefusalReason)
        | _ -> None

    same (Some(0, TimeBelowZero)) (reasonOf -0.5)
    same (Some(0, TimeNotANumber)) (reasonOf nan)
    same (Some(0, TimeTooLarge)) (reasonOf infinity)
    same (Some(0, TimeTooLarge)) (reasonOf 1e300)
    same (Some(0, TimeBelowZero)) (reasonOf -infinity)

/// <summary>
/// A moment on the clock below zero is refused with its number.
/// </summary>
[<Fact>]
let ``a moment on the clock below zero is refused with its number`` () =
    match Score.schedule (rateOf 48000) [ Score.at (samples 3) (Score.release 1); Score.at (samples -5) (Score.release 1) ] with
    | Error [ TimeRefused only ] -> same (1, EventMoment, OnClock(samples -5), TimeBelowZero) (only.EventPosition, only.RefusedSlot, only.RefusedTime, only.RefusalReason)
    | other -> Assert.Fail $"one refusal was expected: %A{other |> Result.map ignore}"

/// <summary>
/// Events at the same converted sample keep the order they were written in, whichever way each was written.
/// </summary>
[<Fact>]
let ``events at one converted sample keep their written order`` () =
    let order written =
        match Score.schedule (rateOf 48000) written with
        | Ok found -> found |> List.map (fun each -> each.Sequence, each.Event)
        | Error refusals -> failwith $"a moment was refused: %A{refusals}"

    same
        [ 1L, Score.release 1; 2L, Score.release 2 ]
        (order [ Score.atSecond 0.1 (Score.release 1); Score.at (samples 4800) (Score.release 2) ])

    same
        [ 1L, Score.release 2; 2L, Score.release 1 ]
        (order [ Score.at (samples 4800) (Score.release 2); Score.atSecond 0.1 (Score.release 1) ])

/// <summary>
/// The rank is taken after conversion: a moment in seconds that falls before a sample on the clock goes first, wherever it is written.
/// </summary>
[<Fact>]
let ``the sequence is the rank after conversion, not before`` () =
    match Score.schedule (rateOf 48000) [ Score.at (samples 5000) (Score.release 1); Score.atSecond 0.1 (Score.release 2) ] with
    | Ok found ->
        same [ 4800L<sample>; 5000L<sample> ] (found |> List.map _.At)
        same [ 1L; 2L ] (found |> List.map _.Sequence)
        same [ Score.release 2; Score.release 1 ] (found |> List.map _.Event)
    | Error refusals -> Assert.Fail $"a moment was refused: %A{refusals}"

    match Score.schedule (rateOf 48000) [ Score.atSecond 0.1 (Score.release 1); Score.at (samples 4000) (Score.release 2) ] with
    | Ok found ->
        same [ 4000L<sample>; 4800L<sample> ] (found |> List.map _.At)
        same [ Score.release 2; Score.release 1 ] (found |> List.map _.Event)
    | Error refusals -> Assert.Fail $"a moment was refused: %A{refusals}"

/// <summary>
/// A permutation of events at different converted samples gives the same pending events, whichever clock each is written on.
/// </summary>
[<Fact>]
let ``a permutation of events on two clocks gives the same pending events`` () =
    let written =
        [ Score.atSecond 0.0 (Score.start 1 1 [])
          Score.at (samples 100) (Score.release 2)
          Score.atSecond 0.125 (Score.release 3)
          Score.at (samples 7000) (Score.release 4)
          Score.atSecond 0.5 (Score.release 5) ]

    let mixed = [ written[3]; written[0]; written[4]; written[2]; written[1] ]
    same (scheduled written) (scheduled mixed)

/// <summary>
/// No source file of the engine holds the lowest sample as a number with a meaning.
/// </summary>
[<Fact>]
let ``the engine holds no sentinel moment`` () =
    let root =
        DirectoryInfo AppContext.BaseDirectory
        |> Seq.unfold (fun folder -> Option.ofObj folder |> Option.map (fun each -> each, each.Parent))
        |> Seq.tryFind (fun folder -> Directory.Exists(Path.Combine(folder.FullName, "src", "Fonia.Engine")))
        |> Option.get

    let engine = Path.Combine(root.FullName, "src", "Fonia.Engine")
    let files = Directory.GetFiles(engine, "*.fs", SearchOption.AllDirectories)
    same true (files.Length > 0)
    same [] (files |> Array.filter (fun path -> File.ReadAllText(path).Contains "MinValue") |> List.ofArray)
