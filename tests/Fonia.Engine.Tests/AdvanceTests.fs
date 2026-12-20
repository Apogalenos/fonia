module Fonia.Engine.Tests.AdvanceTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.VoiceSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The events of one lone instance of `tone`, started at sample zero and released at a sample.
/// </summary>
/// <param name="pairs">The arguments of the start.</param>
/// <param name="releasedAt">The sample of the release.</param>
/// <returns>The scheduled events.</returns>
let private lone pairs releasedAt =
    [ ev 0L 1L (Score.start 1 1 pairs)
      ev releasedAt 2L (Score.release 1) ]

/// <summary>
/// The samples of a lone instance, rendered by an engine of its own.
/// </summary>
/// <param name="pairs">The arguments of the start.</param>
/// <param name="releasedAt">The sample of the release.</param>
/// <param name="total">The samples.</param>
/// <returns>The samples.</returns>
let private aloneFor pairs releasedAt total =
    let engine = engineOf 8 480
    let lent = lentFor total engine
    (play lent engine (deliveredFirst (lone pairs releasedAt) [ total ])).Heard

/// <summary>
/// A chord is the sum, from positive zero and left to right in the order of mixing, of the single renders each placed at its start.
/// </summary>
[<Fact>]
let ``a chord is the sum of the single renders shifted to their starts in the order of mixing`` () =
    let total = 12000
    let first = aloneFor [ "pitch", 261.63 ] 5000L total
    let second = aloneFor [ "pitch", 329.63 ] 5000L total
    let third = aloneFor [ "pitch", 392.0; "level", 0.5 ] 5500L total

    let expected =
        Array.init total (fun at ->
            let afterThird = 0.0f + first[at]
            let afterSecond = afterThird + second[at]
            match at >= 1000 with
            | true -> afterSecond + third[at - 1000]
            | false -> afterSecond)

    let engine = engineOf 8 480
    let lent = lentFor total engine
    let events = ScoreSupport.scheduled WrittenScores.chord
    let played = play lent engine (deliveredFirst events [ total ])
    same (patternsOf expected) (patternsOf played.Heard)

/// <summary>
/// A replaced definition leaves the instances that sound as they were: their release time is the old one, and a start after the replace has the new one.
/// </summary>
[<Fact>]
let ``a replaced definition leaves sounding instances as they were and changes later starts`` () =
    let engine = engineOf 8 480
    let lent = lentFor 16500 engine
    let events = ScoreSupport.scheduled WrittenScores.replacing
    let output = Array.zeroCreate<float32> 16500

    let removalOf number engine =
        VoiceTable.find (InstanceId number) (Engine.table engine) |> Option.map _.Life

    let entered = Engine.enter events engine
    let atEnd, _ = calledOnce lent output 0 10001 entered
    same (Some(Releasing 10400L<sample>)) (removalOf 1L atEnd)
    same (Some(Releasing 11900L<sample>)) (removalOf 2L atEnd)
    same (Some(Releasing 11200L<sample>)) (removalOf 3L atEnd)
    same (Some { Id = DefinitionId 1L; Version = 2 }) (Engine.current (DefinitionId 1L) atEnd)
    same (Some { Id = DefinitionId 1L; Version = 1 }) (VoiceTable.find (InstanceId 1L) (Engine.table atEnd) |> Option.map _.DefinedBy)
    same (Some { Id = DefinitionId 1L; Version = 2 }) (VoiceTable.find (InstanceId 3L) (Engine.table atEnd) |> Option.map _.DefinedBy)

/// <summary>
/// A call of no samples returns the engine as it is and an empty journal, even with events due.
/// </summary>
[<Fact>]
let ``a call of zero samples changes nothing and applies no event`` () =
    let engine = engineOf 8 480
    let lent = lentFor 100 engine
    let entered = Engine.enter [ ev 0L 1L (Score.start 1 1 []) ] engine

    match Advance.advance lent 0 (Memory<float32>(Array.zeroCreate<float32> 0)) entered with
    | Ok(next, journal) ->
        same [] journal.Entries
        same (factsOf entered) (factsOf next)
        same 1 (Pending.count (Engine.pending next))
    | Error fault -> Assert.Fail $"a call of zero samples was refused: %A{fault}"

/// <summary>
/// An event scheduled before the clock takes the clock's sample, and the journal holds both samples.
/// </summary>
[<Fact>]
let ``a late event takes the first sample not rendered and the journal holds both samples`` () =
    let engine = engineOf 8 480
    let lent = lentFor 200 engine
    let output = Array.zeroCreate<float32> 200
    let started, _ = calledOnce lent output 0 100 (Engine.enter [ ev 0L 1L (Score.start 1 1 []) ] engine)
    let late = Engine.enter [ ev 40L 2L (Score.set 1 "pitch" 880.0) ] started
    let _, entries = calledOnce lent output 100 100 late

    same [ "applied set 2 40 100 1 pitch 0x445c0000" ] (entries |> List.map (lineOf true))

/// <summary>
/// A call longer than the buffers, a call shorter than its output and a negative count are refused before anything is written.
/// </summary>
[<Fact>]
let ``a call the buffers cannot serve is refused before any output is written`` () =
    let engine = engineOf 8 480
    let lent = lentFor 100 engine
    let sentinel = Array.create 300 7.0f

    same (Error(CallBeyondLent(101, 100))) (Advance.advance lent 101 (Memory<float32>(sentinel)) engine |> Result.map ignore)
    same (Error(OutputTooShort(100, 50))) (Advance.advance lent 100 (Memory<float32>(sentinel, 0, 50)) engine |> Result.map ignore)
    same (Error(SpanRefused(NegativeCount -1L<sample>))) (Advance.advance lent -1 (Memory<float32>(sentinel)) engine |> Result.map ignore)
    same true (sentinel |> Array.forall (fun value -> value = 7.0f))

/// <summary>
/// An engine is refused for a rate, a capacity or a fade that is not allowed, and for a definition compiled for another rate.
/// </summary>
[<Fact>]
let ``an engine is refused for a setting that is not allowed`` () =
    let made rate voices fade = Engine.create rate voices (float fade / 48000.0) (definitions ()) |> Result.map ignore
    same (Error(RateRefused(RateNotPositive 0))) (made 0 8 480)
    same (Error(VoicesRefused(CapacityBelowOne 0))) (made 48000 0 480)
    same (Error(StealFadeRefused(DurationBelowOne 0L<sample>))) (made 48000 8 0)
    same (Error(PlanRateDiffers { Id = DefinitionId 1L; Version = 1 })) (made 44100 8 480)
    same (Ok()) (made 48000 1 1)

/// <summary>
/// A start takes the lowest registered version of its definition, and the buffers are refused for no samples.
/// </summary>
[<Fact>]
let ``a start takes the lowest version and buffers for no samples are refused`` () =
    let engine = engineOf 8 480
    same (Some { Id = DefinitionId 1L; Version = 1 }) (Engine.current (DefinitionId 1L) engine)
    same (Some { Id = DefinitionId 3L; Version = 1 }) (Engine.current (DefinitionId 3L) engine)
    same None (Engine.current (DefinitionId 99L) engine)
    same (Error(CallLengthBelowOne 0)) (Lent.make 0 1 engine |> Result.map ignore)
