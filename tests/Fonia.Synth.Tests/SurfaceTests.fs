module Fonia.Synth.Tests.SurfaceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Synth

/// <summary>
/// The key of a name, as the surface names its nodes.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The key.</returns>
let private key name = NodeKey.named name

/// <summary>
/// A steady tuning in hertz.
/// </summary>
/// <param name="frequency">The frequency.</param>
/// <returns>The tuning.</returns>
let private steady frequency = Tuning.Steady(Real64.ofNumber frequency)

/// <summary>
/// The hand-built form of two patches side by side, joined by a primitive that takes two inputs.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <param name="join">The joining patch.</param>
/// <returns>The patch the five operators build.</returns>
let private joined first second join = Operators.sequence (Operators.alongside first second) join

let private quarter = 0.25

/// <summary>
/// Fails the test unless two patches are one canonical table with one hash.
/// </summary>
/// <param name="expected">The patch built by hand.</param>
/// <param name="actual">The patch built with the surface.</param>
let private same expected actual =
    Assert.True((expected = actual), $"tables differ:\n{Print.patch expected}\n{Print.patch actual}")
    Assert.Equal(PatchHash.hash expected, PatchHash.hash actual)

let private tone = Synth.hertz 220.0

let private otherTone = Patch.sine (key "other") (steady 330.0)

/// <summary>
/// Makes a sample rate that the test knows is positive.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error fault -> failwith $"%A{fault}"

let private segments =
    [ Synth.straight 0.0 (float 100 / 48000.0) 0.0 1.0
      Synth.exponential (float 100 / 48000.0) (float 900 / 48000.0) 1.0 -6.0 ]

/// <summary>
/// Checks that hertz carries the number as it is.
/// </summary>
[<Fact>]
let ``hertz carries the number as it is`` () = Assert.Equal(220.0, float (Synth.hertz 220.0))

/// <summary>
/// Checks that times are carried in seconds and the rate counts samples, rounding halves to even.
/// </summary>
[<Fact>]
let ``times are carried in seconds and the rate counts samples, rounding halves to even`` () =
    Assert.Equal(
        { Line.StartTime = Real64.ofNumber 0.25
          StartValue = Real64.ofNumber 1.0
          EndTime = Real64.ofNumber 0.75
          EndValue = Real64.ofNumber 2.0 },
        Synth.line 0.25 0.75 1.0 2.0
    )

    let counted =
        [ for duration in [ 0.25; 0.75; 1.25; 1.75 ] ->
              match Duration.samples (rateOf 2) duration with
              | Ok count -> count / 1L<sample>
              | Error fault -> failwith $"%A{fault}" ]
    Assert.True(([ 0L; 2L; 2L; 4L ] = counted), $"%A{counted}")
    Assert.Equal(Ok 12000L<sample>, Duration.samples (rateOf 48000) 0.25)
    Assert.Equal(Ok 0L<sample>, Duration.samples (rateOf 48000) 0.0)
    Assert.Equal(Error(TimeNegative -0.25), Duration.samples (rateOf 2) -0.25)

/// <summary>
/// Checks that a sine is the sine primitive.
/// </summary>
[<Fact>]
let ``a sine is the sine primitive`` () = same (Patch.sine (key "sine") (steady 220.0)) (Synth.sine tone)

/// <summary>
/// Checks that a saw is the saw primitive.
/// </summary>
[<Fact>]
let ``a saw is the saw primitive`` () = same (Patch.saw (key "saw") (steady 220.0)) (Synth.saw tone)

/// <summary>
/// Checks that a triangle is the triangle primitive.
/// </summary>
[<Fact>]
let ``a triangle is the triangle primitive`` () =
    same (Patch.triangle (key "triangle") (steady 220.0)) (Synth.triangle tone)

/// <summary>
/// Checks that a pulse is the pulse primitive.
/// </summary>
[<Fact>]
let ``a pulse is the pulse primitive`` () =
    same (Patch.pulse (key "pulse") quarter (steady 220.0)) (Synth.pulse quarter tone)

/// <summary>
/// Checks that noise is the noise primitive of its seed on stream zero.
/// </summary>
[<Fact>]
let ``noise is the noise primitive of its seed on stream zero`` () =
    same (Patch.noise (NoiseKey.ofSeed 5UL 0UL)) (Synth.noise 5UL)

/// <summary>
/// Checks that noise of a stream is the noise primitive of the pair.
/// </summary>
[<Fact>]
let ``noise of a stream is the noise primitive of the pair`` () =
    same (Patch.noise (NoiseKey.ofSeed 5UL 3UL)) (Synth.noiseStream 5UL 3UL)

/// <summary>
/// Checks that a constant is the constant primitive.
/// </summary>
[<Fact>]
let ``a constant is the constant primitive`` () = same (Patch.constant 0.5f) (Synth.constant 0.5)

/// <summary>
/// Checks that a bank is the bank primitive of its partials.
/// </summary>
[<Fact>]
let ``a bank is the bank primitive of its partials`` () =
    let loudness = Loudness.Constant(Real32.ofNumber 0.25f)

    let partials =
        [ { PartialSpec.Tuning = steady 220.0
            Loudness = loudness
            StartSteps = 0u }
          { PartialSpec.Tuning = steady 330.0
            Loudness = loudness
            StartSteps = 0x40000000u } ]

    same
        (Patch.bank (key "bank") partials)
        (Synth.bank [ Synth.partial (Synth.hertz 220.0) loudness 0u; Synth.partial (Synth.hertz 330.0) loudness 0x40000000u ])

/// <summary>
/// Checks that a line and the two segments carry their numbers.
/// </summary>
[<Fact>]
let ``a line and the two segments carry their numbers`` () =
    Assert.Equal(
        { Line.StartTime = Real64.ofNumber 1.0
          StartValue = Real64.ofNumber 2.0
          EndTime = Real64.ofNumber 3.0
          EndValue = Real64.ofNumber 4.0 },
        Synth.line 1.0 3.0 2.0 4.0
    )

    Assert.Equal(
        { TimedSegment.StartTime = Real64.ofNumber 1.0
          EndTime = Real64.ofNumber 3.0
          Movement = Movement.Straight(Real64.ofNumber 2.0, Real64.ofNumber 4.0) },
        Synth.straight 1.0 3.0 2.0 4.0
    )

    Assert.Equal(
        { TimedSegment.StartTime = Real64.ofNumber 1.0
          EndTime = Real64.ofNumber 3.0
          Movement = Movement.Exponential(Real64.ofNumber 2.0, Real64.ofNumber -5.0) },
        Synth.exponential 1.0 3.0 2.0 -5.0
    )

/// <summary>
/// Checks that a gain is the gain primitive after the patch.
/// </summary>
[<Fact>]
let ``a gain is the gain primitive after the patch`` () =
    same (Operators.sequence (Synth.sine tone) (Patch.gain 0.5f)) (Synth.sine tone |> Synth.gain 0.5)

/// <summary>
/// Checks that a ramped gain is the ramped gain primitive after the patch.
/// </summary>
[<Fact>]
let ``a ramped gain is the ramped gain primitive after the patch`` () =
    let ramp = Synth.line 0.0 (float 500 / 48000.0) 1.0 0.0

    same (Operators.sequence (Synth.sine tone) (Patch.rampedGain ramp)) (Synth.sine tone |> Synth.rampedGain ramp)

/// <summary>
/// Checks that an envelope multiplies the patch by the envelope primitive.
/// </summary>
[<Fact>]
let ``an envelope multiplies the patch by the envelope primitive`` () =
    same (joined (Synth.sine tone) (Patch.envelope segments) Patch.multiply) (Synth.sine tone |> Synth.envelope segments)

/// <summary>
/// Checks that ring modulation multiplies the patch by the other.
/// </summary>
[<Fact>]
let ``ring modulation multiplies the patch by the other`` () =
    same (joined (Synth.sine tone) otherTone Patch.multiply) (Synth.sine tone |> Synth.ringModulate otherTone)

/// <summary>
/// Checks that amplitude modulation reads the patch as carrier and the other as modulator.
/// </summary>
[<Fact>]
let ``amplitude modulation reads the patch as carrier and the other as modulator`` () =
    same
        (joined (Synth.sine tone) otherTone (Patch.amplitudeModulate 0.5f))
        (Synth.sine tone |> Synth.amplitudeModulate 0.5 otherTone)

/// <summary>
/// Checks that modulating an operator makes the patch the modulator of a carrier.
/// </summary>
[<Fact>]
let ``modulating an operator makes the patch the modulator of a carrier`` () =
    same
        (Operators.sequence (Synth.sine tone) (Patch.operator (key "operator") (steady 110.0) 0.75f))
        (Synth.sine tone |> Synth.modulateOperator (Synth.hertz 110.0) 0.75)

/// <summary>
/// Checks that a mix adds the other to the patch, the patch first.
/// </summary>
[<Fact>]
let ``a mix adds the other to the patch, the patch first`` () =
    same (joined (Synth.sine tone) otherTone Patch.add) (Synth.sine tone |> Synth.mix otherTone)

/// <summary>
/// Checks that a chain is the composition of its stages.
/// </summary>
[<Fact>]
let ``a chain is the composition of its stages`` () =
    let first = Synth.gain 0.5
    let second = Synth.envelope segments
    let third = Synth.modulateOperator (Synth.hertz 110.0) 0.75

    same (Synth.saw tone |> first |> second |> third) (Synth.saw tone |> (first >> second >> third))
    same (Synth.saw tone |> first |> second) (Synth.saw tone |> (first >> second))

/// <summary>
/// Checks that two equal sources mixed are two nodes with distinct keys.
/// </summary>
[<Fact>]
let ``two equal sources mixed are two nodes with distinct keys`` () =
    let mixed = Synth.saw tone |> Synth.mix (Synth.saw tone)

    let keys =
        Patch.nodes mixed
        |> List.choose (fun node -> Prim.keyOf node.Prim)
        |> List.map (fun (NodeKey.NodeKey(name, copy)) -> name, copy)

    Assert.Equal<(string * int) list>([ "saw", 0; "saw", 1 ], List.sort keys)

/// <summary>
/// Checks that the same expression twice gives one table and one hash.
/// </summary>
[<Fact>]
let ``the same expression twice gives one table and one hash`` () =
    let build () =
        Synth.saw tone
        |> Synth.mix (Synth.saw tone)
        |> Synth.modulateOperator (Synth.hertz 110.0) 0.75
        |> Synth.envelope segments

    same (build ()) (build ())

/// <summary>
/// Checks that parameters outside their range are reported by compile, all of them, and the chain has no result.
/// </summary>
[<Fact>]
let ``parameters outside their range are reported by compile, all of them, and the chain has no result`` () =
    let faulty =
        Synth.sine (Synth.hertz 1.0e9)
        |> Synth.gain Double.NaN
        |> Synth.envelope [ Synth.straight (float 100 / 48000.0) (float 50 / 48000.0) 1.0 0.0 ]
        |> Synth.mix (Synth.saw (Synth.hertz Double.NaN))

    let draft =
        { RenderDraft.Patch = faulty
          RateHertz = 48000
          LengthSamples = 1000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun _ -> []) |> Result.bind Compile.compile with
    | Ok _ -> Assert.Fail "a patch with faulty parameters compiled"
    | Error errors ->
        let parameters = errors |> List.filter (function ParameterRefused _ -> true | _ -> false)
        let segmentFaults = errors |> List.filter (function EnvelopeSegmentRefused _ -> true | _ -> false)
        Assert.Equal(3, List.length parameters)
        Assert.Equal(1, List.length segmentFaults)

/// <summary>
/// Checks that a plain number beyond the single range is narrowed once to an infinity and refused by compile, not wrapped into a valid one.
/// </summary>
[<Fact>]
let ``a gain beyond the single range is refused by compile`` () =
    let draft =
        { RenderDraft.Patch = Synth.sine tone |> Synth.gain 1.0e300
          RateHertz = 48000
          LengthSamples = 1000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun _ -> []) |> Result.bind Compile.compile with
    | Ok _ -> Assert.Fail "a gain of 1e300 compiled"
    | Error errors -> Assert.Equal(1, errors |> List.filter (function ParameterRefused _ -> true | _ -> false) |> List.length)

/// <summary>
/// Checks that a clip as a source is the sample source of the patch, as a canonical table and by hash, and that it takes a stage after it.
/// </summary>
[<Fact>]
let ``a clip as a source equals the sample source and takes the stages after it`` () =
    let clip = Clip.ofSamples 48000 [| 0.5f; -0.25f; 1.0f |]
    same (Patch.sampleSource clip) (Synth.samples clip)
    same (Operators.sequence (Patch.sampleSource clip) (Patch.gain 0.5f)) (Synth.samples clip |> Synth.gain 0.5)

/// <summary>
/// Checks that a parameter is the parameter port of the patch with its default narrowed once, that it feeds a stage, and that a default beyond the single range is refused by compile.
/// </summary>
[<Fact>]
let ``a parameter is the parameter port with its default narrowed once`` () =
    same (Patch.parameterPort "cut" Level 0.5f) (Synth.parameter "cut" Level 0.5)
    same (Patch.parameterPort "cut" Level 0.1f) (Synth.parameter "cut" Level 0.1)
    same (Operators.sequence (Patch.parameterPort "p" Level 1.0f) (Patch.gain 0.5f)) (Synth.parameter "p" Level 1.0 |> Synth.gain 0.5)

    let draft =
        { RenderDraft.Patch = Synth.parameter "far" Level 1.0e300
          RateHertz = 48000
          LengthSamples = 10L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun _ -> []) |> Result.bind Compile.compile with
    | Ok _ -> Assert.Fail "a default of 1e300 compiled"
    | Error errors -> Assert.Equal(1, errors |> List.filter (function ParameterRefused _ -> true | _ -> false) |> List.length)

/// <summary>
/// Checks that a parameter's role is the port's role: a pitch is a frequency port whose default must lie within half the rate, and the same name with two roles is refused.
/// </summary>
[<Fact>]
let ``a parameter carries its role and is refused outside the role's range`` () =
    same (Patch.parameterPort "pitch" Frequency 440.0f) (Synth.parameter "pitch" Frequency 440.0)

    let compiledOk patch =
        RenderSpecification.create
            { RenderDraft.Patch = patch
              RateHertz = 48000
              LengthSamples = 10L
              Moves = []
              Budgets = Budgets.defaults
              EngineVersion = RenderSpecification.engineVersion }
        |> Result.mapError (fun _ -> [])
        |> Result.bind Compile.compile

    Assert.True((compiledOk (Synth.parameter "pitch" Frequency 24000.0)).IsOk)
    Assert.True((compiledOk (Synth.parameter "pitch" Frequency 24000.5)).IsError)
    Assert.True((compiledOk (Synth.parameter "pitch" Level 24000.5)).IsOk)

    let mixed = Operators.sequence (Operators.alongside (Synth.parameter "p" Level 1.0) (Synth.parameter "p" Frequency 1.0)) Patch.add
    Assert.True((compiledOk mixed).IsError)

/// <summary>
/// Checks that the played-pitch forms are the oscillator primitives with a driven tuning after the pitch patch, the operator taking the modulator first and the pitch second.
/// </summary>
[<Fact>]
let ``a played pitch is the oscillator with a driven tuning after the pitch patch`` () =
    let pitch = Synth.parameter "pitch" Frequency 440.0
    let port = Patch.parameterPort "pitch" Frequency 440.0f
    same (Operators.sequence port (Patch.sine (key "sine") Tuning.Driven)) (Synth.sineAt pitch)
    same (Operators.sequence port (Patch.saw (key "saw") Tuning.Driven)) (Synth.sawAt pitch)
    same (Operators.sequence port (Patch.triangle (key "triangle") Tuning.Driven)) (Synth.triangleAt pitch)
    same (Operators.sequence port (Patch.pulse (key "pulse") 0.25 Tuning.Driven)) (Synth.pulseAt 0.25 pitch)
    same (Operators.sequence port (Patch.sine (key "sine") Tuning.Driven)) (pitch |> Synth.sineAt)

    same
        (Operators.sequence (Operators.alongside otherTone port) (Patch.operator (key "operator") Tuning.Driven 0.75f))
        (otherTone |> Synth.modulateOperatorAt pitch 0.75)
