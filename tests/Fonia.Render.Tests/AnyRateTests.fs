module Fonia.Render.Tests.AnyRateTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport

let private pinnedRates = [ 44100; 48000; 88200; 96000; 192000 ]

/// <summary>
/// A generator of rates spread evenly in the logarithm between two limits, so that a rate near the low end is as likely as one near the high end.
/// </summary>
/// <param name="lowest">The lowest rate drawn, in hertz.</param>
/// <param name="highest">The highest rate drawn, in hertz.</param>
/// <returns>The generator of whole rates.</returns>
/// <remarks>The rates of the renders run from 4000 hertz (a tone of 440 hertz has nine samples to a period, and the two-sample residual of a saw's step lies clear of the middle of its rise, where the pitch is read) to 2000000 hertz (the highest at which a render of a dozen periods of the lowest tone finishes in a moment); the rates of the arithmetic run from 1000 hertz (a tone of 440 hertz is below half the rate) to 2147483647 hertz, the largest whole rate, which is the whole range a specification can hold.</remarks>
let private ratesBetween lowest highest =
    Gen.choose (0, 1000000)
    |> Gen.map (fun step -> int (float lowest * Math.Pow(float highest / float lowest, float step / 1000000.0)))

let private renderedRates = ratesBetween 4000 2000000

let private wholeRates = ratesBetween 1000 Int32.MaxValue

/// <summary>
/// The places, in samples and fractions of one, where a signal rises through zero in the middle of its swing, found by linear interpolation between the two samples around it.
/// </summary>
/// <param name="signal">The samples.</param>
/// <returns>The places, in order.</returns>
let private risingCrossings signal =
    signal
    |> Array.pairwise
    |> Array.indexed
    |> Array.choose (fun (index, (before, after)) ->
        match before < 0.0f && after >= 0.0f && abs before < 0.5f && abs after < 0.5f with
        | true -> Some(float index + float (0.0f - before) / (float after - float before))
        | false -> None)

/// <summary>
/// The pitch of a saw of a stated frequency at a rate, as the rendered signal gives it: the number of periods between its first and its last rising zero over the samples they span, times the rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="frequency">The frequency written in the patch, in hertz.</param>
/// <returns>The measured frequency, and the number of periods it spans.</returns>
let private measuredPitch rate frequency =
    let length = int (ceil (12.5 * float rate / frequency)) + 8
    let crossings = renderedAtRate rate length (Patch.saw (key "w") (steady frequency)) |> risingCrossings
    let periods = Array.length crossings - 1
    float rate * float periods / (Array.last crossings - Array.head crossings), periods

/// <summary>
/// Checks that the pitch measured from a render is the frequency written, within the bound of the analysis.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// The bound, written before the run: the phase increment is rounded to a whole step of 2^-32 of a turn, so the true frequency of the signal is off by at most half a step, `0.5 R / 2^32` hertz, and relative to the frequency `0.5 R / (f 2^32)`; each of the two rising zeros is placed by interpolation between two single-precision samples of a straight rise, an error of at most `2^-24` of a period, so the two together over `m` periods add at most `2^-23 / m` relative. The measured periods are at least 12. The two terms are added, with a factor of `1 + 10^-9` for the double arithmetic of the measurement.
/// </remarks>
let private pitchIsIndependentOfRate rate =
    for frequency in [ 55.0; 440.0; float rate / 7.3 ] do
        let measured, periods = measuredPitch rate frequency
        let bound = (0.5 * float rate / (frequency * 4294967296.0) + 8.4e-8 / float periods) * (1.0 + 1e-9)
        let error = abs (measured - frequency) / frequency

        if not (error <= bound) then
            Assert.Fail $"a saw of {frequency} hertz at {rate} hertz measures {measured} hertz: relative error {error} over the bound {bound}"

/// <summary>
/// The pitch of a saw is the frequency written at the five pinned rates, within the analysed bound.
/// </summary>
[<Fact>]
let ``the pitch of an oscillator is the frequency written at the pinned rates`` () =
    for rate in pinnedRates do
        pitchIsIndependentOfRate rate

/// <summary>
/// The pitch of a saw is the frequency written at rates drawn across a wide range, within the analysed bound.
/// </summary>
[<Property(MaxTest = 60)>]
let ``the pitch of an oscillator is the frequency written at any rate`` () =
    Prop.forAll (Arb.fromGen renderedRates) (fun rate ->
        pitchIsIndependentOfRate rate
        true)

/// <summary>
/// Checks that the phase increment times the rate is the frequency within half a step of the phase, which is the whole of the pitch error at any rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
let private incrementTimesRateIsFrequency rate =
    for frequency in [ 20.0; 440.0; float rate / 10.0 ] do
        let (Phase.Phase steps) = PhaseIncrement.ofFrequency (rateOf rate) (frequency * 1.0<hertz>)
        let carried = float steps * float rate / 4294967296.0
        let bound = 0.5 * float rate / 4294967296.0 * (1.0 + 1e-9)

        if not (abs (carried - frequency) <= bound) then
            Assert.Fail $"{frequency} hertz at {rate} hertz is carried as {carried} hertz, further than half a step ({bound})"

/// <summary>
/// The increment times the rate is the frequency within half a step, at the pinned rates and the two ends of the whole range.
/// </summary>
[<Fact>]
let ``the increment times the rate is the frequency at the pinned rates and the ends of the range`` () =
    for rate in pinnedRates @ [ 1000; Int32.MaxValue ] do
        incrementTimesRateIsFrequency rate

/// <summary>
/// The increment times the rate is the frequency within half a step, at rates drawn from 1000 hertz to the largest whole rate.
/// </summary>
[<Property(MaxTest = 300)>]
let ``the increment times the rate is the frequency at any rate`` () =
    Prop.forAll (Arb.fromGen wholeRates) (fun rate ->
        incrementTimesRateIsFrequency rate
        true)

/// <summary>
/// The seconds that a whole number of samples makes at a rate, and the bound of the rule R5 on how far they are from the seconds asked.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="seconds">The duration asked, in seconds.</param>
/// <remarks>
/// R5 rounds the double product of the seconds and the rate to the nearest sample, so the count is within half a sample of the product, and the product is within `2^-52` of its own size of the exact one: half a sample and `seconds R 2^-52` samples, over the rate in seconds.
/// </remarks>
let private durationWithinHalfSample rate seconds =
    match Duration.samples (rateOf rate) seconds with
    | Error fault -> Assert.Fail $"{seconds} seconds at {rate} hertz are refused: %A{fault}"
    | Ok count ->
        let samples = float (int64 count)
        let bound = (0.5 + seconds * float rate * 2.0 ** -52.0) / float rate

        if not (abs (samples / float rate - seconds) <= bound) then
            Assert.Fail $"{seconds} seconds at {rate} hertz are {samples} samples, further than {bound} seconds"

/// <summary>
/// A duration in seconds is the same number of seconds within half a sample at the pinned rates, for durations from a microsecond to a minute.
/// </summary>
[<Fact>]
let ``a duration in seconds is the same seconds within half a sample at the pinned rates`` () =
    for rate in pinnedRates do
        for seconds in [ 1e-6; 3e-5; 0.01; 0.3; 1.0; 17.25; 60.0 ] do
            durationWithinHalfSample rate seconds

/// <summary>
/// A duration in seconds is the same number of seconds within half a sample, at rates drawn across the whole range and durations drawn from a microsecond to a thousand seconds.
/// </summary>
[<Property(MaxTest = 300)>]
let ``a duration in seconds is the same seconds within half a sample at any rate`` () =
    let seconds =
        Gen.choose (0, 1000000) |> Gen.map (fun step -> 1e-6 * Math.Pow(1e9, float step / 1000000.0))

    Prop.forAll (Arb.fromGen (Gen.zip wholeRates seconds)) (fun (rate, duration) ->
        durationWithinHalfSample rate duration
        true)

/// <summary>
/// The sample at which a unit impulse appears after a delay written in seconds, and the first sample at which an envelope that falls from one to zero over the same seconds reaches zero, at a rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="seconds">The seconds of the delay and of the envelope.</param>
/// <returns>The sample of the impulse and the sample of the envelope's zero.</returns>
let private delayAndEnvelope rate seconds =
    let expected = int (round (seconds * float rate))
    let length = expected + 16
    let impulse = Array.init length (fun index -> if index = 0 then 1.0f else 0.0f)

    let delayed =
        Operators.sequence (Patch.sampleSource (Clip.ofSamples rate impulse)) (Patch.delay (key "d") seconds)
        |> renderedAtRate rate length

    let falling =
        Patch.envelope [ { TimedSegment.StartTime = real64 0.0; EndTime = real64 seconds; Movement = Movement.Straight(real64 1.0, real64 0.0) } ]
        |> renderedAtRate rate length

    Array.findIndex (fun value -> value <> 0.0f) delayed, Array.findIndex (fun value -> value = 0.0f) falling

/// <summary>
/// Checks that a delay and an envelope written with the same seconds are the same count of samples, which is the count of R5, at a rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="seconds">The seconds.</param>
let private delayAndEnvelopeAligned rate seconds =
    let expected = int (Math.Round(seconds * float rate, MidpointRounding.ToEven))
    let atDelay, atEnvelope = delayAndEnvelope rate seconds

    if not (atDelay = expected && atEnvelope = expected) then
        Assert.Fail $"{seconds} seconds at {rate} hertz: the delay is {atDelay}, the envelope ends at {atEnvelope}, rule R5 gives {expected}"

    if not (abs (float atDelay / float rate - seconds) <= 0.5 / float rate * (1.0 + 1e-9)) then
        Assert.Fail $"{seconds} seconds at {rate} hertz: {atDelay} samples are further than half a sample"

/// <summary>
/// A delay and an envelope written with the same seconds stay aligned at the pinned rates, on the same count of samples.
/// </summary>
[<Fact>]
let ``a delay and an envelope of the same seconds are aligned at the pinned rates`` () =
    for rate in pinnedRates do
        for seconds in [ 0.0001; 0.01; 0.123456; 0.5 ] do
            delayAndEnvelopeAligned rate seconds

/// <summary>
/// A delay and an envelope written with the same seconds stay aligned at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 80)>]
let ``a delay and an envelope of the same seconds are aligned at any rate`` () =
    let seconds = Gen.choose (0, 100000) |> Gen.map (fun step -> 3e-4 + 0.2 * float step / 100000.0)

    Prop.forAll (Arb.fromGen (Gen.zip (ratesBetween 4000 400000) seconds)) (fun (rate, duration) ->
        delayAndEnvelopeAligned rate duration
        true)

/// <summary>
/// The four shapes of oscillator written at the same increment at two rates give the same bits: the kernel is a function of the phase and its increment, and names no rate, so what the alias measure states at 48000 hertz for an increment is what it is at the actual half rate of any other.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="increment">The phase increment, as a number of steps of 2^-32 of a turn, below a quarter of a turn.</param>
let private shapesAtSameIncrement rate increment =
    let frequencyAt hertz = increment * float hertz / 4294967296.0

    for name, shape in
        [ "saw", Patch.saw (key "o")
          "triangle", Patch.triangle (key "o")
          "pulse", Patch.pulse (key "o") 0.3
          "sine", Patch.sine (key "o") ] do
        let at hertz = renderedAtRate hertz 2048 (shape (steady (frequencyAt hertz)))
        let expected = at 48000 |> Array.map BitConverter.SingleToUInt32Bits
        let found = at rate |> Array.map BitConverter.SingleToUInt32Bits

        if expected <> found then
            Assert.Fail $"the {name} at {rate} hertz is not the {name} at 48000 hertz of the same increment {increment}"

/// <summary>
/// Oscillators of one increment give the same samples at the pinned rates and at 48000 hertz.
/// </summary>
[<Fact>]
let ``oscillators of one increment give the same samples at the pinned rates`` () =
    for rate in pinnedRates do
        for increment in [ 1048576.0; 19088743.0; 715827882.0; 1073741823.0 ] do
            shapesAtSameIncrement rate increment

/// <summary>
/// Oscillators of one increment give the same samples at rates drawn across the whole range, so the limit of their band is the half of the actual rate.
/// </summary>
[<Property(MaxTest = 100)>]
let ``oscillators of one increment give the same samples at any rate`` () =
    let increments = Gen.choose (1 <<< 20, 0x3FFFFFFF) |> Gen.map float

    Prop.forAll (Arb.fromGen (Gen.zip wholeRates increments)) (fun (rate, increment) ->
        shapesAtSameIncrement rate increment
        true)

/// <summary>
/// A rate that is not a whole number above zero is refused by the specification with a typed error and a whole rate above zero is not, up to the largest the platform holds.
/// </summary>
[<Fact>]
let ``a rate below one is refused with a typed error and any other is accepted`` () =
    for rate in [ 0; -1; -48000; Int32.MinValue ] do
        match RenderSpecification.create { draftFor (Patch.constant 1.0f) with RateHertz = rate } with
        | Error [ RateRefused(RateNotPositive refused) ] -> same rate refused
        | other -> Assert.Fail $"a rate of {rate} is not refused as it should be: %A{other}"

    for rate in [ 1; 2; 7; 1000; 22050; 44101; 1000003; Int32.MaxValue ] do
        Assert.True((RenderSpecification.create { draftFor (Patch.constant 1.0f) with RateHertz = rate }).IsOk, $"{rate} hertz is accepted")

/// <summary>
/// A rate whose coefficients cannot represent what the patch asks is refused by compile with a typed error: a cut-off of 1000 hertz is refused below 2223 hertz (0.45 of the rate is below it) and accepted from there, a delay of ten microseconds is refused below 50000 hertz (it rounds to no sample) and accepted above it; no rate in between needs a list.
/// </summary>
[<Property(MaxTest = 400)>]
let ``compile refuses the rates whose coefficients cannot hold the patch and accepts the others`` () =
    let outcome rate patch = Compile.compile (specificationOf { draftFor patch with RateHertz = rate; LengthSamples = 8L })

    let filter = Operators.sequence (Patch.sine (key "s") (steady 0.25)) (Patch.biquad (key "q") (Lowpass(1000.0, 0.7071067811865476)))
    let delay = Operators.sequence (Patch.sine (key "s") (steady 0.25)) (Patch.delay (key "d") 1e-5)

    Prop.forAll (Arb.fromGen (Gen.choose (1, 200000))) (fun rate ->
        let filterOutcome = outcome rate filter

        let filterRight =
            match rate >= 2223, filterOutcome with
            | true, Ok _ -> true
            | false, Error [ BiquadRefused(_, [ CutOffOutsideRange(1000.0, _) ]) ] -> true
            | _ -> false

        let delayOutcome = outcome rate delay

        let delayRight =
            match rate, delayOutcome with
            | 50000, _ -> true
            | _, Ok _ -> rate > 50000
            | _, Error [ DelayTooShort(_, refused, _) ] -> rate < 50000 && refused = rate
            | _ -> false

        filterRight && delayRight)

/// <summary>
/// A rate the phase cannot represent a frequency at is refused by compile with a typed error: a steady oscillator of 440 hertz is accepted from 880 hertz, which is its own half rate, and below it refused with the half rate as the highest value the role allows; an oscillator of a quarter hertz is accepted at every whole rate, so no rate is excluded for itself.
/// </summary>
[<Property(MaxTest = 300)>]
let ``compile refuses the rates whose phase cannot hold the frequency and accepts the others`` () =
    let outcome rate patch = Compile.compile (specificationOf { draftFor patch with RateHertz = rate; LengthSamples = 8L })
    let tone = Patch.sine (key "s") (steady 440.0)
    let slow = Patch.sine (key "s") (steady 0.25)

    Prop.forAll (Arb.fromGen (Gen.choose (1, 2000))) (fun rate ->
        let toneRight =
            match rate >= 880, outcome rate tone with
            | true, Ok _ -> true
            | false, Error [ ParameterRefused(_, { Violation = AboveHighest highest }) ] -> highest = float rate / 2.0
            | _ -> false

        toneRight && (outcome rate slow).IsOk)

/// <summary>
/// The root of the repository, found upward from the test's folder by the solution file.
/// </summary>
/// <returns>The root folder.</returns>
let private repositoryRoot () =
    let rec upward folder =
        match File.Exists(Path.Combine(folder, "Fonia.slnx")), Path.GetDirectoryName folder with
        | true, _ -> folder
        | false, null -> failwith "the solution file is not above the test"
        | false, parent -> upward parent

    upward AppContext.BaseDirectory

let private exemptedConstants =
    [ "src/Fonia.Instruments/Signal.fs",
      "let acceptedSoundsRate = 48000",
      "the rate the accepted sounds are made at: the resonances and noises of the instruments are worked out at it and the result is converted to any device's rate; it is neither a rate the library prefers nor a limit" ]

/// <summary>
/// Every line of every source file under `src` that writes one of the five verified rates as a literal outside documentation lines.
/// </summary>
/// <returns>The path relative to the repository with forward slashes, the line number counted from 1 and the trimmed line.</returns>
let private literalRates () =
    let literal = Text.RegularExpressions.Regex @"(?<![\w.])(44100|48000|88200|96000|192000)(\.0)?(?![\w.])"
    let root = repositoryRoot ()

    Directory.EnumerateFiles(Path.Combine(root, "src"), "*.fs", SearchOption.AllDirectories)
    |> Seq.filter (fun path -> not (path.Contains "/obj/" || path.Contains "/bin/"))
    |> Seq.collect (fun path ->
        File.ReadAllLines path
        |> Seq.indexed
        |> Seq.filter (fun (_, line) -> not (line.TrimStart().StartsWith "///") && literal.IsMatch line)
        |> Seq.map (fun (index, line) -> Path.GetRelativePath(root, path).Replace('\\', '/'), index + 1, line.Trim()))
    |> Seq.toList

/// <summary>
/// Checks that no rate is written as a literal in the code of the library outside of documentation lines, except in the stored reverberation preset and in the openly exempted constants, and that the preset is not a table of rates.
/// </summary>
/// <remarks>
/// What this proves is small and is stated so: a search of every source file under `src` for the five verified rates, as whole-number literals (44100, 48000, 88200, 96000, 192000, with or without a decimal point), outside lines that begin with `///`, finds them only in `Reverberation.fs`, on the lines that give the settings the reference render of the reverberation stores as the seconds of counts of samples at 48000 hertz (`1426.0 / 48000.0`), which are four comb delays, two all-pass delays and a decay, and on the lines of `exemptedConstants` (the file, the one line and the reason of each named constant of another specification; the test below fails on a row that matches no line, so a row cannot outlive its constant). It proves there is no list, match or comparison on those five numbers. It does not prove there is none written another way (a hexadecimal, an exponent, a product), nor that no other rate is named; the property tests over random rates are what stand for that.
/// </remarks>
[<Fact>]
let ``no verified rate is written as a literal in the library outside the stored reverberation`` () =
    let found = literalRates ()
    let isExempted (file, _, line) = exemptedConstants |> List.exists (fun (path, text, _) -> path = file && text = line)
    let reverberation = found |> List.filter (fun (file, _, _) -> file.EndsWith "/Reverberation.fs")
    let outside = found |> List.filter (fun ((file, _, _) as entry) -> not (file.EndsWith "/Reverberation.fs" || isExempted entry))
    same [] outside

    for _, _, line in reverberation do
        Assert.True(line.Contains "/ 48000.0", $"a literal rate in the reverberation preset is not the seconds of a count: {line}")

    Assert.True((List.length reverberation >= 1), "the search finds the stored reverberation, so it can find a literal")

/// <summary>
/// Every row of the exemption list matches exactly one line of the library, so a row whose constant moved or went is a failure and not a licence.
/// </summary>
[<Fact>]
let ``every exempted constant is found on exactly one line of its file`` () =
    let found = literalRates ()

    for path, text, reason in exemptedConstants do
        let matches = found |> List.filter (fun (file, _, line) -> file = path && line = text)
        Assert.True(List.length matches = 1, $"the exemption of {path} ({text}) matches {List.length matches} lines, not one")
        Assert.False(String.IsNullOrWhiteSpace reason, $"the exemption of {path} has no reason")
