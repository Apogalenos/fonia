module Fonia.Patch.Tests.ParameterTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A sample rate that must be valid.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// A parameter field written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <param name="place">Where the number stands.</param>
/// <returns>The field.</returns>
let private fieldOf role place =
    { ParameterField.Role = role
      Place = place }

/// <summary>
/// A reading written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <param name="place">Where the number stands.</param>
/// <param name="value">The value.</param>
/// <returns>The reading.</returns>
let private readingOf role place value =
    { Reading.Field = fieldOf role place
      Value = value }

/// <summary>
/// A parameter error written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <param name="place">Where the number stands.</param>
/// <param name="found">The value found.</param>
/// <param name="violation">The bound it broke.</param>
/// <returns>The parameter error.</returns>
let private errorOf role place found violation =
    { ParameterError.Parameter = fieldOf role place
      Found = found
      Violation = violation }

/// <summary>
/// A parameter specification written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <param name="parameterUnit">The unit it is measured in.</param>
/// <param name="lowest">The least value allowed.</param>
/// <param name="highest">The greatest value allowed.</param>
/// <param name="storage">Where it is stored.</param>
/// <returns>The specification.</returns>
let private specificationOf role parameterUnit lowest highest storage =
    { ParameterSpecification.Role = role
      Unit = parameterUnit
      Range =
        { Interval.Lowest = lowest
          Highest = highest }
      Storage = storage }

/// <summary>
/// A line written by hand.
/// </summary>
/// <param name="start">The clock where the line starts.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="finish">The clock where the line ends.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The line.</returns>
let inline private lineFrom start startValue finish endValue =
    { Line.StartTime = real64 (float start / 48000.0)
      StartValue = real64 startValue
      EndTime = real64 (float finish / 48000.0)
      EndValue = real64 endValue }

let private singleMax = 3.4028234663852886E+38

let private allRoles =
    [ Level
      Factor
      Depth
      ModulationIndex
      Frequency
      FrequencyFrom
      FrequencyTo
      LevelFrom
      LevelTo
      ValueFrom
      ValueTo
      OctaveSpan
      StartSteps ]

/// <summary>
/// Every role at 48000 hertz has the unit, the range and the storage written by hand.
/// </summary>
[<Fact>]
let ``every role at 48000 hertz has the specification written by hand`` () =
    let rate = rateOf 48000

    same (specificationOf Level LinearGain (-singleMax) singleMax InStep) (Parameter.specification rate Level)
    same (specificationOf Factor LinearGain (-singleMax) singleMax InStep) (Parameter.specification rate Factor)
    same (specificationOf LevelFrom LinearGain (-singleMax) singleMax InStep) (Parameter.specification rate LevelFrom)
    same (specificationOf LevelTo LinearGain (-singleMax) singleMax InStep) (Parameter.specification rate LevelTo)
    same (specificationOf Depth ModulationRatio (-singleMax) singleMax InStep) (Parameter.specification rate Depth)

    same
        (specificationOf ModulationIndex TurnsPerUnit (-singleMax) singleMax InStep)
        (Parameter.specification rate ModulationIndex)

    same (specificationOf Frequency Hertz (-24000.0) 24000.0 InStep) (Parameter.specification rate Frequency)
    same (specificationOf FrequencyFrom Hertz (-24000.0) 24000.0 InStep) (Parameter.specification rate FrequencyFrom)
    same (specificationOf FrequencyTo Hertz (-24000.0) 24000.0 InStep) (Parameter.specification rate FrequencyTo)

    same
        (specificationOf ValueFrom Unitless (-Double.MaxValue) Double.MaxValue InStep)
        (Parameter.specification rate ValueFrom)

    same
        (specificationOf ValueTo Unitless (-Double.MaxValue) Double.MaxValue InStep)
        (Parameter.specification rate ValueTo)

    same (specificationOf OctaveSpan Octaves (-1000.0) 1000.0 InStep) (Parameter.specification rate OctaveSpan)
    same (specificationOf StartSteps PhaseSteps 0.0 4294967295.0 InitialState) (Parameter.specification rate StartSteps)

/// <summary>
/// Every frequency role at 44100 hertz is bounded by 22050 hertz in magnitude.
/// </summary>
[<Fact>]
let ``every frequency role at 44100 hertz is bounded by half the rate`` () =
    let rate = rateOf 44100

    same (specificationOf Frequency Hertz (-22050.0) 22050.0 InStep) (Parameter.specification rate Frequency)
    same (specificationOf FrequencyFrom Hertz (-22050.0) 22050.0 InStep) (Parameter.specification rate FrequencyFrom)
    same (specificationOf FrequencyTo Hertz (-22050.0) 22050.0 InStep) (Parameter.specification rate FrequencyTo)

/// <summary>
/// A value at either bound of its role and a value between them pass and come back unchanged.
/// </summary>
[<Fact>]
let ``a value at either bound of its role passes and comes back unchanged`` () =
    let rate = rateOf 48000

    allRoles
    |> List.iter (fun role ->
        let specification = Parameter.specification rate role
        let field = Parameter.whole role
        let lowest = specification.Range.Lowest
        let highest = specification.Range.Highest

        same (Ok lowest) (Parameter.check specification field lowest)
        same (Ok highest) (Parameter.check specification field highest)
        same (Ok 0.0) (Parameter.check specification field 0.0))

/// <summary>
/// One step beyond either bound of every role is refused with the bound it broke.
/// </summary>
[<Fact>]
let ``one step beyond either bound of a role is refused with that bound`` () =
    let rate = rateOf 48000

    allRoles
    |> List.iter (fun role ->
        let specification = Parameter.specification rate role
        let field = Parameter.whole role
        let lowest = specification.Range.Lowest
        let highest = specification.Range.Highest

        same
            (Error(errorOf role Whole (Double.BitDecrement lowest) (BelowLowest lowest)))
            (Parameter.check specification field (Double.BitDecrement lowest))

        same
            (Error(errorOf role Whole (Double.BitIncrement highest) (AboveHighest highest)))
            (Parameter.check specification field (Double.BitIncrement highest)))

/// <summary>
/// Not a number is refused as a non-number and both infinities as beyond the bounds, for every role.
/// </summary>
[<Fact>]
let ``not a number and both infinities are refused for every role`` () =
    let rate = rateOf 48000

    allRoles
    |> List.iter (fun role ->
        let specification = Parameter.specification rate role
        let field = Parameter.whole role
        let lowest = specification.Range.Lowest
        let highest = specification.Range.Highest

        same
            (Error(errorOf role Whole Double.PositiveInfinity (AboveHighest highest)))
            (Parameter.check specification field Double.PositiveInfinity)

        same
            (Error(errorOf role Whole Double.NegativeInfinity (BelowLowest lowest)))
            (Parameter.check specification field Double.NegativeInfinity)

        match Parameter.check specification field Double.NaN with
        | Ok returned -> Assert.Fail $"not a number of {role} is accepted as {returned}"
        | Error error ->
            same (fieldOf role Whole) error.Parameter
            Assert.True(Double.IsNaN error.Found)
            same NotANumber error.Violation)

/// <summary>
/// One fault is kept for each reading outside its specification, in the order of the readings.
/// </summary>
[<Fact>]
let ``errors keeps one fault for each bad reading in order`` () =
    let rate = rateOf 48000

    let readings =
        [ readingOf Level Whole 1.0
          readingOf Frequency Whole 25000.0
          readingOf OctaveSpan Whole (-1001.0)
          readingOf Factor Whole 2.0
          readingOf StartSteps Whole (-1.0) ]

    same
        [ errorOf Frequency Whole 25000.0 (AboveHighest 24000.0)
          errorOf OctaveSpan Whole (-1001.0) (BelowLowest (-1000.0))
          errorOf StartSteps Whole (-1.0) (BelowLowest 0.0) ]
        (Parameter.errors rate readings)

    same [] (Parameter.errors rate [ readingOf Level Whole (-1.0); readingOf Frequency Whole 24000.0 ])

/// <summary>
/// The whole of a role is the role in the whole primitive.
/// </summary>
[<Fact>]
let ``the whole of a role puts it in the whole primitive`` () =
    let expected = allRoles |> List.map (fun role -> fieldOf role Whole)
    let actual = allRoles |> List.map Parameter.whole
    same expected actual

/// <summary>
/// The clocks of a line are fine from the clock zero onward, and the start before the clock or the end before the start is refused.
/// </summary>
[<Fact>]
let ``line clocks accept a line from zero onward and refuse a negative or reversed clock`` () =
    let rate = rateOf 48000
    same [] (Parameter.lineClocks rate (lineFrom 0L 0.0 0L 1.0))
    same [] (Parameter.lineClocks rate (lineFrom 0L 0.0 10L 1.0))
    same [] (Parameter.lineClocks rate (lineFrom 5L 0.0 5L 1.0))
    same [] (Parameter.lineClocks rate (lineFrom 5L 0.0 10L 1.0))

    same
        [ ClockTimeRefused(AtStart, TimeNegative (-1.0 / 48000.0)) ]
        (Parameter.lineClocks rate (lineFrom (-1L) 0.0 10L 1.0))

    same
        [ ClockTimeRefused(AtStart, TimeNegative (-1.0 / 48000.0))
          ClockTimeRefused(AtEnd, TimeNegative (-2.0 / 48000.0)) ]
        (Parameter.lineClocks rate (lineFrom (-1L) 0.0 (-2L) 1.0))

    same
        [ ClockTimeRefused(AtStart, TimeNegative (-5.0 / 48000.0)) ]
        (Parameter.lineClocks rate (lineFrom (-5L) 0.0 0L 1.0))

    same
        [ ClockTimeRefused(AtEnd, TimeNegative (-1.0 / 48000.0)) ]
        (Parameter.lineClocks rate (lineFrom 0L 0.0 (-1L) 1.0))

    same
        [ ClockRampRefused(EndBeforeStart(10L, 5L)) ]
        (Parameter.lineClocks rate (lineFrom 10L 0.0 5L 1.0))

/// <summary>
/// The primitives with no readable parameter give no readings.
/// </summary>
[<Fact>]
let ``the primitives with no readable parameter give no readings`` () =
    same [] (Parameter.readings (Prim.Input 0))
    same [] (Parameter.readings (Prim.Noise(NoiseKey.ofSeed 7UL 2UL)))
    same [] (Parameter.readings Prim.Multiply)
    same [] (Parameter.readings Prim.Add)
    same [] (Parameter.readings (Prim.Delay(key "d", real64 (4.0 / 48000.0))))

/// <summary>
/// A constant, a gain, a ramped gain, a ramp and an amplitude modulation each give their readings in order.
/// </summary>
[<Fact>]
let ``the value primitives give their readings in order`` () =
    same [ readingOf Level Whole 0.5 ] (Parameter.readings (Prim.Constant(real32 0.5f)))
    same [ readingOf Factor Whole 2.0 ] (Parameter.readings (Prim.Gain(real32 2.0f)))
    same [ readingOf Depth Whole 0.25 ] (Parameter.readings (Prim.AmplitudeModulate(real32 0.25f)))

    same
        [ readingOf ValueFrom Whole 0.25
          readingOf ValueTo Whole 0.75 ]
        (Parameter.readings (Prim.Ramp(lineFrom 0L 0.25 100L 0.75)))

    same
        [ readingOf LevelFrom Whole 0.125
          readingOf LevelTo Whole 0.875 ]
        (Parameter.readings (Prim.RampedGain(lineFrom 0L 0.125 100L 0.875)))

/// <summary>
/// A steady or a sweeping tuning of every oscillator gives its frequency readings, and an operator adds its modulation index.
/// </summary>
[<Fact>]
let ``the oscillators give the readings of their tuning`` () =
    let sineLine = lineFrom 0L 100.0 100L 200.0
    let sawLine = lineFrom 0L 220.0 100L 440.0
    let triangleLine = lineFrom 0L 330.0 100L 660.0
    let pulseLine = lineFrom 0L 55.0 100L 110.0
    let operatorLine = lineFrom 0L 220.0 100L 440.0

    same [ readingOf Frequency Whole 440.0 ] (Parameter.readings (Prim.Sine(key "s", steady 440.0)))

    same
        [ readingOf FrequencyFrom Whole 100.0
          readingOf FrequencyTo Whole 200.0 ]
        (Parameter.readings (Prim.Sine(key "s", Tuning.Sweeping sineLine)))

    same [ readingOf Frequency Whole 110.0 ] (Parameter.readings (Prim.Saw(key "w", steady 110.0)))

    same
        [ readingOf FrequencyFrom Whole 220.0
          readingOf FrequencyTo Whole 440.0 ]
        (Parameter.readings (Prim.Saw(key "w", Tuning.Sweeping sawLine)))

    same [ readingOf Frequency Whole 330.0 ] (Parameter.readings (Prim.Triangle(key "t", steady 330.0)))

    same
        [ readingOf FrequencyFrom Whole 330.0
          readingOf FrequencyTo Whole 660.0 ]
        (Parameter.readings (Prim.Triangle(key "t", Tuning.Sweeping triangleLine)))

    same
        [ readingOf Frequency Whole 220.0 ]
        (Parameter.readings (Prim.Pulse(key "p", 1u, steady 220.0)))

    same
        [ readingOf FrequencyFrom Whole 55.0
          readingOf FrequencyTo Whole 110.0 ]
        (Parameter.readings (Prim.Pulse(key "p", 1u, Tuning.Sweeping pulseLine)))

    same
        [ readingOf Frequency Whole 220.0
          readingOf ModulationIndex Whole 3.0 ]
        (Parameter.readings (Prim.Operator(key "o", steady 220.0, real32 3.0f)))

    same
        [ readingOf FrequencyFrom Whole 220.0
          readingOf FrequencyTo Whole 440.0
          readingOf ModulationIndex Whole (-0.5) ]
        (Parameter.readings (Prim.Operator(key "o", Tuning.Sweeping operatorLine, real32 (-0.5f))))

/// <summary>
/// The segments of an envelope give their readings at the place of their index, straight or exponential, and an empty envelope gives none.
/// </summary>
[<Fact>]
let ``the segments of an envelope give their readings at their index`` () =
    same [] (Parameter.readings (Prim.Envelope []))

    same
        [ readingOf LevelFrom (InSegment 0) 0.0
          readingOf LevelTo (InSegment 0) 1.0
          readingOf LevelFrom (InSegment 1) 0.5
          readingOf OctaveSpan (InSegment 1) 2.0 ]
        (Parameter.readings (
            Prim.Envelope
                [ { TimedSegment.StartTime = real64 0.0
                    EndTime = real64 (10.0 / 48000.0)
                    Movement = Movement.Straight(real64 0.0, real64 1.0) }
                  { TimedSegment.StartTime = real64 (10.0 / 48000.0)
                    EndTime = real64 (50.0 / 48000.0)
                    Movement = Movement.Exponential(real64 0.5, real64 2.0) } ]
        ))

/// <summary>
/// The partials of a bank give their tuning, loudness and start steps at the place of their index, and an empty bank gives none.
/// </summary>
[<Fact>]
let ``the partials of a bank give their readings at their index`` () =
    same [] (Parameter.readings (Prim.Bank(key "b", [])))

    let partials =
        [ { PartialSpec.Tuning = Tuning.Steady(real64 220.0)
            Loudness = Loudness.Constant(real32 0.5f)
            StartSteps = 1024u }
          { PartialSpec.Tuning = Tuning.Sweeping(lineFrom 0L 300.0 100L 600.0)
            Loudness = Loudness.Moving(lineFrom 0L 0.25 100L 0.75)
            StartSteps = 4294967295u } ]

    same
        [ readingOf Frequency (InPartial 0) 220.0
          readingOf Level (InPartial 0) 0.5
          readingOf StartSteps (InPartial 0) 1024.0
          readingOf FrequencyFrom (InPartial 1) 300.0
          readingOf FrequencyTo (InPartial 1) 600.0
          readingOf LevelFrom (InPartial 1) 0.25
          readingOf LevelTo (InPartial 1) 0.75
          readingOf StartSteps (InPartial 1) 4294967295.0 ]
        (Parameter.readings (Prim.Bank(key "b", partials)))

/// <summary>
/// A ramp and a ramped gain hold their line in the whole primitive.
/// </summary>
[<Fact>]
let ``a ramp and a ramped gain hold their line in the whole primitive`` () =
    let rampLine = lineFrom 0L 0.25 100L 0.75
    let gainLine = lineFrom 0L 0.125 100L 0.875
    same [ (Whole, rampLine) ] (Parameter.lines (Prim.Ramp rampLine))
    same [ (Whole, gainLine) ] (Parameter.lines (Prim.RampedGain gainLine))

/// <summary>
/// Every oscillator and the operator hold their line in the whole primitive when their tuning sweeps, and none when it is steady.
/// </summary>
[<Fact>]
let ``a sweeping tuning holds its line in the whole primitive and a steady one holds none`` () =
    let sineLine = lineFrom 0L 100.0 100L 200.0
    let sawLine = lineFrom 0L 220.0 100L 440.0
    let triangleLine = lineFrom 0L 330.0 100L 660.0
    let pulseLine = lineFrom 0L 55.0 100L 110.0
    let operatorLine = lineFrom 0L 220.0 100L 440.0

    same [ (Whole, sineLine) ] (Parameter.lines (Prim.Sine(key "s", Tuning.Sweeping sineLine)))
    same [ (Whole, sawLine) ] (Parameter.lines (Prim.Saw(key "w", Tuning.Sweeping sawLine)))
    same [ (Whole, triangleLine) ] (Parameter.lines (Prim.Triangle(key "t", Tuning.Sweeping triangleLine)))
    same [ (Whole, pulseLine) ] (Parameter.lines (Prim.Pulse(key "p", 1u, Tuning.Sweeping pulseLine)))

    same
        [ (Whole, operatorLine) ]
        (Parameter.lines (Prim.Operator(key "o", Tuning.Sweeping operatorLine, real32 1.0f)))

    same [] (Parameter.lines (Prim.Sine(key "s", steady 440.0)))
    same [] (Parameter.lines (Prim.Saw(key "w", steady 110.0)))
    same [] (Parameter.lines (Prim.Triangle(key "t", steady 330.0)))
    same [] (Parameter.lines (Prim.Pulse(key "p", 1u, steady 220.0)))
    same [] (Parameter.lines (Prim.Operator(key "o", steady 220.0, real32 1.0f)))

/// <summary>
/// The lines of a bank follow its partials, the tuning line before the loudness line of the same partial.
/// </summary>
[<Fact>]
let ``the lines of a bank follow its partials`` () =
    same [] (Parameter.lines (Prim.Bank(key "b", [])))

    let tuningOne = lineFrom 0L 220.0 100L 440.0
    let loudnessOne = lineFrom 0L 0.25 100L 0.75
    let loudnessTwo = lineFrom 10L 0.125 50L 0.5
    let tuningThree = lineFrom 0L 300.0 100L 600.0

    let partials =
        [ { PartialSpec.Tuning = Tuning.Steady(real64 220.0)
            Loudness = Loudness.Constant(real32 0.5f)
            StartSteps = 0u }
          { PartialSpec.Tuning = Tuning.Sweeping tuningOne
            Loudness = Loudness.Moving loudnessOne
            StartSteps = 1u }
          { PartialSpec.Tuning = Tuning.Steady(real64 330.0)
            Loudness = Loudness.Moving loudnessTwo
            StartSteps = 2u }
          { PartialSpec.Tuning = Tuning.Sweeping tuningThree
            Loudness = Loudness.Constant(real32 0.25f)
            StartSteps = 3u } ]

    same
        [ (InPartial 1, tuningOne)
          (InPartial 1, loudnessOne)
          (InPartial 2, loudnessTwo)
          (InPartial 3, tuningThree) ]
        (Parameter.lines (Prim.Bank(key "b", partials)))

/// <summary>
/// The primitives that hold no line give none.
/// </summary>
[<Fact>]
let ``the primitives that hold no line give none`` () =
    let prims =
        [ Prim.Input 0
          Prim.Constant(real32 1.0f)
          Prim.Noise(NoiseKey.ofSeed 1UL 0UL)
          Prim.Envelope
              [ { TimedSegment.StartTime = real64 0.0
                  EndTime = real64 (10.0 / 48000.0)
                  Movement = Movement.Straight(real64 0.0, real64 1.0) } ]
          Prim.Gain(real32 1.0f)
          Prim.Multiply
          Prim.Add
          Prim.AmplitudeModulate(real32 0.5f)
          Prim.Delay(key "d", real64 (1.0 / 48000.0)) ]

    prims |> List.iter (fun prim -> same [] (Parameter.lines prim))
