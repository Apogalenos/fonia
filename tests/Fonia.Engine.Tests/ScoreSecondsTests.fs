module Fonia.Engine.Tests.ScoreSecondsTests

open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScoreSupport

/// <summary>
/// A moment of a score written in seconds is the sample the rule R5 gives, by hand at four rates, halves to even.
/// </summary>
[<Fact>]
let ``a second of a score is the nearest sample with halves to even`` () =
    let sampleOf hertz seconds =
        match Score.schedule (rateOf hertz) [ Score.atSecond seconds (Score.release 1) ] with
        | Ok [ only ] -> only.At
        | other -> failwith $"one event was expected: %A{other}"

    same 0L<sample> (sampleOf 48000 0.0)
    same 48000L<sample> (sampleOf 48000 1.0)
    same 6000L<sample> (sampleOf 48000 0.125)
    same 22050L<sample> (sampleOf 44100 0.5)
    same 5512L<sample> (sampleOf 44100 0.125)
    same 16538L<sample> (sampleOf 44100 0.375)
    same 12000L<sample> (sampleOf 96000 0.125)
    same 960L<sample> (sampleOf 96000 0.01)
    same 22050L<sample> (sampleOf 44101 0.5)
    same 11025L<sample> (sampleOf 44101 0.25)
    same 33076L<sample> (sampleOf 44101 0.75)

/// <summary>
/// A moment that cannot be turned into a sample is a typed refusal of its event, never a number standing for it.
/// </summary>
[<Fact>]
let ``a second that is refused is a moment below zero`` () =
    let refused seconds =
        match Score.schedule (rateOf 48000) [ Score.atSecond seconds (Score.release 1) ] with
        | Error [ TimeRefused only ] -> Some only.RefusedTime
        | _ -> None

    same (Some(InSeconds -0.5)) (refused -0.5)
    same (Some(InSeconds infinity)) (refused infinity)
    same (Some(InSeconds 1e300)) (refused 1e300)
    same true (refused nan |> Option.exists (function InSeconds found -> System.Double.IsNaN found | OnClock _ -> false))

/// <summary>
/// A score holding a moment that was refused is not rendered: the fault names the moment.
/// </summary>
[<Fact>]
let ``a score with an event before zero is refused with that moment`` () =
    let patch = quietTone ()

    match Score.render 48000 4 0.01 4096 [ Score.definition 1 1 0.02 patch ] [ Score.atSecond -0.25 (Score.start 1 1 []) ] 100 with
    | Error(EventsRefused [ TimeRefused refusal ]) -> same (0, InSeconds -0.25, TimeBelowZero) (refusal.EventPosition, refusal.RefusedTime, refusal.RefusalReason)
    | other -> Assert.Fail $"a refused moment was expected: %A{other |> Result.map ignore}"

    match Score.render 48000 4 0.01 4096 [ Score.definition 1 1 0.02 patch ] [ Score.atSecond nan (Score.start 1 1 []) ] 100 with
    | Error(EventsRefused [ TimeRefused refusal ]) -> same TimeNotANumber refusal.RefusalReason
    | other -> Assert.Fail $"a refused moment was expected: %A{other |> Result.map ignore}"

/// <summary>
/// The release of a definition is written in seconds and kept as the number the user wrote.
/// </summary>
[<Fact>]
let ``a written definition holds its release in seconds`` () =
    let patch = quietTone ()

    same
        { WrittenKey = keyOf 1 1
          WrittenRelease = 0.02
          WrittenPatch = patch }
        (Score.definition 1 1 0.02 patch)

/// <summary>
/// The release fade of a definition made at a rate is R5 of its seconds at that rate, by hand at four rates.
/// </summary>
[<Fact>]
let ``a release in seconds is converted at the rate the definitions are made at`` () =
    let fadeAt rate seconds =
        match Score.definitions rate [ Score.definition 1 1 seconds (quietTone ()) ] with
        | Ok made ->
            match Definitions.find (keyOf 1 1) made with
            | Some found -> ReleasePolicy.duration found.Release
            | None -> failwith "the definition was not found"
        | Error faults -> failwith $"the definition was refused: %A{faults}"

    same 960L<sample> (fadeAt 48000 0.02)
    same 1920L<sample> (fadeAt 96000 0.02)
    same 882L<sample> (fadeAt 44100 0.02)
    same 2205L<sample> (fadeAt 44101 0.05)
    same 2400L<sample> (fadeAt 48000 0.05)
    same 1L<sample> (fadeAt 48000 (1.0 / 48000.0))

/// <summary>
/// The same score compiled at 96000 releases after the same seconds, within half a sample of each rate.
/// </summary>
[<Fact>]
let ``a release lasts the same seconds at two rates within half a sample`` () =
    let fadeAt rate seconds =
        match Score.definitions rate [ Score.definition 1 1 seconds (quietTone ()) ] with
        | Ok made ->
            match Definitions.find (keyOf 1 1) made with
            | Some found -> float (ReleasePolicy.duration found.Release / 1L<sample>) / float rate
            | None -> failwith "the definition was not found"
        | Error faults -> failwith $"the definition was refused: %A{faults}"

    for seconds in [ 0.003; 0.02; 0.0171; 0.5; 1.2345 ] do
        let low = fadeAt 48000 seconds
        let high = fadeAt 96000 seconds
        same true (abs (low - seconds) <= 0.5 / 48000.0 + 1e-12)
        same true (abs (high - seconds) <= 0.5 / 96000.0 + 1e-12)
        same true (abs (low - high) <= 0.5 / 48000.0 + 0.5 / 96000.0 + 1e-12)

/// <summary>
/// An instance released at a moment is removed after the release seconds, in samples of the clock.
/// </summary>
[<Fact>]
let ``an instance is removed a release in seconds after its release sample`` () =
    match Score.definitions 48000 [ Score.definition 4 1 0.02 (quietTone ()) ] with
    | Error faults -> Assert.Fail $"the definition was refused: %A{faults}"
    | Ok made ->
        match Definitions.find (keyOf 4 1) made with
        | Some found -> same 6460L<sample> (ReleasePolicy.removalSample found.Release (6000L<sample> - 500L<sample>))
        | None -> Assert.Fail "the definition was not found"

/// <summary>
/// A release that is negative, not a number, too long or rounds below one sample is a typed fault of its definition.
/// </summary>
[<Fact>]
let ``a release that is not allowed is a fault of its definition`` () =
    let faultOf seconds =
        match Score.definitions 48000 [ Score.definition 2 1 seconds (quietTone ()) ] with
        | Error [ ReleaseTimeRefused(key, fault) ] -> key, Some fault
        | _ -> keyOf 2 1, None

    same (keyOf 2 1, Some(DurationBelowOne 0L<sample>)) (faultOf 0.0)
    same (keyOf 2 1, Some(DurationBelowOne 0L<sample>)) (faultOf 1e-9)
    same (keyOf 2 1, Some(DurationNotConverted(TimeNegative -0.01))) (faultOf -0.01)
    same (keyOf 2 1, Some(DurationNotConverted(TimeTooLong 1e300))) (faultOf 1e300)

    match faultOf nan with
    | _, Some(DurationNotConverted TimeNotNumber) -> ()
    | other -> Assert.Fail $"a release that is not a number was expected: %A{other}"

/// <summary>
/// The steal's fade is written in seconds at the engine and refused with typed faults.
/// </summary>
[<Fact>]
let ``a steal fade in seconds is refused with a typed fault`` () =
    let made fade =
        match Score.definitions 48000 [ Score.definition 1 1 0.02 (quietTone ()) ] with
        | Ok definitions -> Engine.create 48000 4 fade definitions |> Result.map ignore
        | Error faults -> failwith $"the definition was refused: %A{faults}"

    same (Ok()) (made 0.01)
    same (Error(StealFadeRefused(DurationBelowOne 0L<sample>))) (made 0.0)
    same (Error(StealFadeRefused(DurationNotConverted(TimeNegative -1.0)))) (made -1.0)
    same (Error(StealFadeRefused(DurationNotConverted(TimeTooLong 1e300)))) (made 1e300)
