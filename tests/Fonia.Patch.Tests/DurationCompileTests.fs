module Fonia.Patch.Tests.DurationCompileTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// Compiles a patch at a sample rate, with the default budgets and no moves.
/// </summary>
/// <param name="hertz">The sample rate.</param>
/// <param name="patch">The patch.</param>
/// <returns>The result of compile.</returns>
let private compiledAt hertz patch =
    Compile.compile (specificationOf { draftFor patch with RateHertz = hertz })

/// <summary>
/// A constant fed through a fixed delay: the delay is node 1.
/// </summary>
/// <param name="seconds">The delay in seconds.</param>
/// <returns>The patch.</returns>
let private delayed seconds =
    Operators.sequence (Patch.constant 1.0f) (Patch.delay (key "d") seconds)

/// <summary>
/// A constant fed through a hold: the hold is node 1.
/// </summary>
/// <param name="seconds">The period in seconds.</param>
/// <returns>The patch.</returns>
let private held seconds =
    Operators.sequence (Patch.constant 1.0f) (Patch.hold (key "h") seconds)

/// <summary>
/// A signal and a position, both constants, through a modulated delay: the delay is node 2.
/// </summary>
/// <param name="least">The least delay in seconds.</param>
/// <param name="greatest">The greatest delay in seconds.</param>
/// <returns>The patch.</returns>
let private modulated least greatest =
    Operators.sequence
        (Operators.alongside (Patch.constant 1.0f) (Patch.constant 0.02f))
        (Patch.modulatedDelay (key "m") least greatest)

/// <summary>
/// The length of the fixed delays of a plan.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The length of each delay step, in samples.</returns>
let private delayLengths plan =
    Plan.steps plan
    |> List.choose (fun step ->
        match step with
        | Step.Delay(_, length, _, _) -> Some length
        | _ -> None)

/// <summary>
/// The periods of the holds of a plan.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The period of each hold step, in samples.</returns>
let private holdPeriods plan =
    Plan.steps plan
    |> List.choose (fun step ->
        match step with
        | Step.Hold(HoldPeriod.Samples samples, _, _, _) -> Some samples
        | _ -> None)

/// <summary>
/// The rate and the range of the modulated delays of a plan.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The rate and the least and greatest delay of each modulated delay step.</returns>
let private modulatedRanges plan =
    Plan.steps plan
    |> List.choose (fun step ->
        match step with
        | Step.ModulatedDelay(rate, _, DelayRange.DelayRange(least, greatest), _, _, _) -> Some(rate, least, greatest)
        | _ -> None)

let private byHand =
    [ 44100, 441, 13230
      48000, 480, 14400
      96000, 960, 28800
      192000, 1920, 57600
      44101, 441, 13230 ]

/// <summary>
/// A hundredth of a second and three tenths of a second are the samples rule R5 gives by hand, at five rates, for a delay.
/// </summary>
[<Fact>]
let ``a delay in seconds is the samples of rule R5 at each rate`` () =
    for hertz, hundredth, threeTenths in byHand do
        same [ hundredth ] (delayLengths (planOf (compiledAt hertz (delayed 0.01))))
        same [ threeTenths ] (delayLengths (planOf (compiledAt hertz (delayed 0.3))))

/// <summary>
/// The same tables, for the period of a hold.
/// </summary>
[<Fact>]
let ``a hold period in seconds is the samples of rule R5 at each rate`` () =
    for hertz, hundredth, threeTenths in byHand do
        same [ hundredth ] (holdPeriods (planOf (compiledAt hertz (held 0.01))))
        same [ threeTenths ] (holdPeriods (planOf (compiledAt hertz (held 0.3))))

/// <summary>
/// A count of samples written as its quotient by 48000 is that count at 48000 hertz, for the counts the engine's tests use and the largest delay of the default budget.
/// </summary>
[<Fact>]
let ``a count written as seconds at 48000 hertz is that count`` () =
    for count in [ 1; 2; 5; 479; 480; 481; 1000; 4096; 4800; 65535; 96000; 1000000; 4194304 ] do
        same [ count ] (delayLengths (planOf (compiledAt 48000 (delayed (float count / 48000.0)))))

/// <summary>
/// The range of a modulated delay is converted without rounding to a whole sample, narrowed once, and the step carries the rate.
/// </summary>
[<Fact>]
let ``a modulated delay's range is rule R6 at each rate and the step carries the rate`` () =
    let expected =
        [ 44100, 441.0f, 1323.0f
          48000, 480.0f, 1440.0f
          96000, 960.0f, 2880.0f
          192000, 1920.0f, 5760.0f
          44101, 441.01f, 1323.03f ]

    for hertz, least, greatest in expected do
        same [ rateOf hertz, least, greatest ] (modulatedRanges (planOf (compiledAt hertz (modulated 0.01 0.03))))

/// <summary>
/// An envelope's segments are converted to the plan's whole samples, each end by rule R5.
/// </summary>
[<Fact>]
let ``an envelope's times are the samples of rule R5 at each rate`` () =
    let straight first last =
        { TimedSegment.StartTime = real64 first
          EndTime = real64 last
          Movement = Movement.Straight(real64 0.0, real64 1.0) }

    let envelope = Patch.envelope [ straight 0.0 0.01; straight 0.01 0.02 ]

    for hertz, hundredth, _ in byHand do
        let doubled = int (round (0.02 * float hertz))

        same
            [ [ { EnvelopeSegment.StartSample = 0L; EndSample = int64 hundredth; Movement = Movement.Straight(real64 0.0, real64 1.0) }
                { EnvelopeSegment.StartSample = int64 hundredth; EndSample = int64 doubled; Movement = Movement.Straight(real64 0.0, real64 1.0) } ] ]
            (Plan.envelopeSegments (planOf (compiledAt hertz envelope)))

/// <summary>
/// An envelope with consecutive segments between the given times, each straight from zero to one.
/// </summary>
/// <param name="times">The times in seconds, each the end of one segment and the start of the next.</param>
/// <returns>The patch.</returns>
let private envelopeThrough times =
    times
    |> List.pairwise
    |> List.map (fun (first, last) ->
        { TimedSegment.StartTime = real64 first
          EndTime = real64 last
          Movement = Movement.Straight(real64 0.0, real64 1.0) })
    |> Patch.envelope

/// <summary>
/// The clocks of the first envelope of a plan.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The start and the end sample of each segment.</returns>
let private clocksOf plan =
    Plan.envelopeSegments plan
    |> List.collect (List.map (fun segment -> segment.StartSample, segment.EndSample))

/// <summary>
/// A time is rounded to the nearest sample and not truncated, a half goes to the even sample, and a clock beyond 2^24 samples is not narrowed to a single-precision number.
/// </summary>
[<Fact>]
let ``a clock is rounded to the nearest sample, halves to even, in whole numbers`` () =
    same
        [ 0L, 0L; 0L, 2L; 2L, 2L; 2L, 4L ]
        (clocksOf (planOf (compiledAt 2 (envelopeThrough [ 0.0; 0.25; 0.75; 1.25; 1.75 ]))))

    same [ 0L, 556L ] (clocksOf (planOf (compiledAt 44100 (envelopeThrough [ 0.0; 0.0126 ]))))
    same [ 0L, 19200001L ] (clocksOf (planOf (compiledAt 192000 (envelopeThrough [ 0.0; 100.00000625 ]))))

/// <summary>
/// A line's two times are converted like any clock, so the ramp is the one the samples make.
/// </summary>
[<Fact>]
let ``a ramp's times are the samples of rule R5 at each rate`` () =
    let ramp =
        Patch.ramp
            { Line.StartTime = real64 0.0
              StartValue = real64 0.0
              EndTime = real64 0.01
              EndValue = real64 1.0 }

    for hertz, hundredth, _ in byHand do
        same
            [ rampOf 0L 0.0 (int64 hundredth) 1.0 ]
            (Plan.steps (planOf (compiledAt hertz ramp))
             |> List.choose (fun step ->
                 match step with
                 | Step.Ramp(found, _) -> Some found
                 | _ -> None))

/// <summary>
/// A delay or a hold that rounds below one sample at the rate is refused with the rate and the seconds, and accepted at a rate where it rounds to one.
/// </summary>
[<Fact>]
let ``a delay or a hold below one sample is refused with the rate and the seconds`` () =
    same [ DelayTooShort(1, 44100, 0.00001) ] (faultsOf (compiledAt 44100 (delayed 0.00001)))
    same [ HoldTooShort(1, 44100, 0.00001) ] (faultsOf (compiledAt 44100 (held 0.00001)))
    same [ DelayTooShort(1, 48000, 0.0) ] (faultsOf (compiledAt 48000 (delayed 0.0)))
    same [ 1 ] (delayLengths (planOf (compiledAt 96000 (delayed 0.00001))))
    same [ 1 ] (holdPeriods (planOf (compiledAt 96000 (held 0.00001))))

/// <summary>
/// A time that is not a number, is negative or is too long is refused with its fault, for each kind of time a patch holds.
/// </summary>
[<Fact>]
let ``a time that is not a number, negative or too long is refused for every kind of duration`` () =
    same [ DelayTimeRefused(1, TimeNotNumber) ] (faultsOf (compiledAt 48000 (delayed nan)))
    same [ DelayTimeRefused(1, TimeNegative -0.5) ] (faultsOf (compiledAt 48000 (delayed -0.5)))
    same [ DelayTimeRefused(1, TimeTooLong 1e30) ] (faultsOf (compiledAt 48000 (delayed 1e30)))
    same [ HoldTimeRefused(1, TimeNotNumber) ] (faultsOf (compiledAt 48000 (held nan)))
    same [ HoldTimeRefused(1, TimeNegative -1.0) ] (faultsOf (compiledAt 48000 (held -1.0)))
    same [ RangeTimeRefused(2, TimeNotNumber) ] (faultsOf (compiledAt 48000 (modulated nan 0.03)))
    same [ RangeTimeRefused(2, TimeNegative -0.01) ] (faultsOf (compiledAt 48000 (modulated 0.01 -0.01)))

    let line first last =
        Patch.ramp
            { Line.StartTime = real64 first
              StartValue = real64 0.0
              EndTime = real64 last
              EndValue = real64 1.0 }

    same [ LineTimeRefused(0, Whole, AtStart, TimeNotNumber) ] (faultsOf (compiledAt 48000 (line nan 0.01)))
    same [ LineTimeRefused(0, Whole, AtEnd, TimeNegative -1.0) ] (faultsOf (compiledAt 48000 (line 0.0 -1.0)))

    let segment =
        Patch.envelope
            [ { TimedSegment.StartTime = real64 0.0
                EndTime = real64 nan
                Movement = Movement.Straight(real64 0.0, real64 1.0) } ]

    same [ SegmentTimeRefused(0, 0, AtEnd, TimeNotNumber) ] (faultsOf (compiledAt 48000 segment))

/// <summary>
/// A move's line is in seconds too: its times are refused by the specification's maker with the same facts.
/// </summary>
[<Fact>]
let ``a move whose time is not a number is refused by the specification`` () =
    let draft =
        { draftFor (Patch.sine (key "s") (steady 440.0)) with
            Moves =
              [ { OfNode = 0
                  Target = SteadyFrequency
                  Line =
                    { Line.StartTime = real64 nan
                      StartValue = real64 440.0
                      EndTime = real64 0.01
                      EndValue = real64 880.0 } } ] }

    match RenderSpecification.create draft with
    | Ok _ -> Assert.Fail "a move whose time is not a number was accepted"
    | Error faults -> same [ MoveRefused(0, MoveTime(AtStart, TimeNotNumber)) ] faults
