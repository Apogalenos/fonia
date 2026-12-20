module Fonia.Patch.Tests.RenderSpecificationTests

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
/// A render draft written by hand around a constant patch.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="length">The length in samples.</param>
/// <param name="moves">The moves.</param>
/// <param name="budgets">The budgets.</param>
/// <param name="version">The engine version.</param>
/// <returns>The draft.</returns>
let private draft rate length moves budgets version =
    { RenderDraft.Patch = Patch.constant 1.0f
      RateHertz = rate
      LengthSamples = length
      Moves = moves
      Budgets = budgets
      EngineVersion = version }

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

/// <summary>
/// A move written by hand.
/// </summary>
/// <param name="node">The index of the node.</param>
/// <param name="target">The parameter that moves.</param>
/// <param name="line">The line it follows.</param>
/// <returns>The move.</returns>
let private moveOf node target line =
    { ParameterMove.OfNode = node
      Target = target
      Line = line }

/// <summary>
/// A field of a role in the whole primitive, written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <returns>The field.</returns>
let private whole role =
    { ParameterField.Role = role
      Place = Whole }

/// <summary>
/// A parameter error written by hand.
/// </summary>
/// <param name="role">What the number is for.</param>
/// <param name="found">The value found.</param>
/// <param name="violation">The bound it broke.</param>
/// <returns>The parameter error.</returns>
let private parameterError role found violation =
    { ParameterError.Parameter = whole role
      Found = found
      Violation = violation }

/// <summary>
/// The specification of a render draft that must be valid.
/// </summary>
/// <param name="candidate">The draft.</param>
/// <returns>The specification.</returns>
let private specificationOf candidate =
    match RenderSpecification.create candidate with
    | Ok specification -> specification
    | Error errors -> failwith $"a draft of the test is refused: %A{errors}"

/// <summary>
/// The faults of a render draft that must be refused.
/// </summary>
/// <param name="candidate">The draft.</param>
/// <returns>The faults.</returns>
let private faultsOf candidate =
    match RenderSpecification.create candidate with
    | Ok _ -> failwith "a draft of the test is accepted"
    | Error errors -> errors

/// <summary>
/// The default budgets are the limits written by hand.
/// </summary>
[<Fact>]
let ``the default budgets are the limits written by hand`` () =
    same 4096 Budgets.defaults.MostNodes
    same 4194304 Budgets.defaults.MostDelaySamples
    same 65536 Budgets.defaults.MostStateCells

/// <summary>
/// A valid draft gives a specification whose accessors return exactly the values of the draft.
/// </summary>
[<Fact>]
let ``a valid draft gives the specification of its fields`` () =
    let patch = Patch.constant 1.0f

    let original =
        { RenderDraft.Patch = patch
          RateHertz = 48000
          LengthSamples = 24000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = 1 }

    let specification = specificationOf original
    same patch (RenderSpecification.patch specification)

    match RenderSpecification.rate specification with
    | SampleRate.Hertz hertz -> same 48000 hertz

    same 24000L (RenderSpecification.length specification / 1L<sample>)
    same [] (RenderSpecification.moves specification)
    same Budgets.defaults (RenderSpecification.budgets specification)
    same 1 RenderSpecification.engineVersion

/// <summary>
/// A rate that is not positive and a negative length are refused, and a zero length and the largest length are accepted.
/// </summary>
[<Fact>]
let ``a rate that is not positive and a negative length are refused`` () =
    same [ RateRefused(RateNotPositive 0) ] (faultsOf (draft 0 24000L [] Budgets.defaults 1))
    same [ RateRefused(RateNotPositive (-1)) ] (faultsOf (draft (-1) 24000L [] Budgets.defaults 1))
    same [ LengthNegative (-1L) ] (faultsOf (draft 48000 (-1L) [] Budgets.defaults 1))

    let zeroLength = specificationOf (draft 48000 0L [] Budgets.defaults 1)
    same 0L (RenderSpecification.length zeroLength / 1L<sample>)

    let longest = specificationOf (draft 48000 Int64.MaxValue [] Budgets.defaults 1)
    same Int64.MaxValue (RenderSpecification.length longest / 1L<sample>)

/// <summary>
/// A negative budget for each resource is refused with that resource, and a budget of zero for each is accepted.
/// </summary>
[<Fact>]
let ``a negative budget is refused for its resource and zero is accepted`` () =
    let nodesNegative =
        { Budgets.MostNodes = -1
          MostDelaySamples = Budgets.defaults.MostDelaySamples
          MostStateCells = Budgets.defaults.MostStateCells }

    let delayNegative =
        { Budgets.MostNodes = Budgets.defaults.MostNodes
          MostDelaySamples = -1
          MostStateCells = Budgets.defaults.MostStateCells }

    let cellsNegative =
        { Budgets.MostNodes = Budgets.defaults.MostNodes
          MostDelaySamples = Budgets.defaults.MostDelaySamples
          MostStateCells = -1 }

    same [ BudgetNegative(Nodes, -1) ] (faultsOf (draft 48000 24000L [] nodesNegative 1))
    same [ BudgetNegative(DelayMemory, -1) ] (faultsOf (draft 48000 24000L [] delayNegative 1))
    same [ BudgetNegative(StateCells, -1) ] (faultsOf (draft 48000 24000L [] cellsNegative 1))

    let nodesZero =
        { Budgets.MostNodes = 0
          MostDelaySamples = Budgets.defaults.MostDelaySamples
          MostStateCells = Budgets.defaults.MostStateCells }

    let delayZero =
        { Budgets.MostNodes = Budgets.defaults.MostNodes
          MostDelaySamples = 0
          MostStateCells = Budgets.defaults.MostStateCells }

    let cellsZero =
        { Budgets.MostNodes = Budgets.defaults.MostNodes
          MostDelaySamples = Budgets.defaults.MostDelaySamples
          MostStateCells = 0 }

    same nodesZero (RenderSpecification.budgets (specificationOf (draft 48000 24000L [] nodesZero 1)))
    same delayZero (RenderSpecification.budgets (specificationOf (draft 48000 24000L [] delayZero 1)))
    same cellsZero (RenderSpecification.budgets (specificationOf (draft 48000 24000L [] cellsZero 1)))

    let allZero =
        { Budgets.MostNodes = 0
          MostDelaySamples = 0
          MostStateCells = 0 }

    same allZero (RenderSpecification.budgets (specificationOf (draft 48000 24000L [] allZero 1)))

/// <summary>
/// An engine version other than the current one is refused with both versions.
/// </summary>
[<Fact>]
let ``an engine version other than the current one is refused`` () =
    same [ EngineVersionDiffers(0, 1) ] (faultsOf (draft 48000 24000L [] Budgets.defaults 0))
    same [ EngineVersionDiffers(2, 1) ] (faultsOf (draft 48000 24000L [] Budgets.defaults 2))
    same 1 RenderSpecification.engineVersion

/// <summary>
/// A steady frequency move bounds its start and end with the frequency roles, and a gain factor move with the level roles.
/// </summary>
[<Fact>]
let ``the roles of a move depend on its target`` () =
    same (FrequencyFrom, FrequencyTo) (RenderSpecification.moveRoles SteadyFrequency)
    same (LevelFrom, LevelTo) (RenderSpecification.moveRoles GainFactor)

/// <summary>
/// A move from clock zero to clock 100 with values inside the bounds is accepted for a steady frequency and a gain factor.
/// </summary>
[<Fact>]
let ``a move with fitting clocks and values is accepted`` () =
    let frequencyLine = lineFrom 0L 100.0 100L 200.0
    let frequencyMove = moveOf 0 SteadyFrequency frequencyLine
    let frequencySpecification = specificationOf (draft 48000 24000L [ frequencyMove ] Budgets.defaults 1)
    same [ frequencyMove ] (RenderSpecification.moves frequencySpecification)

    let gainLine = lineFrom 0L 0.5 100L 1.0
    let gainMove = moveOf 2 GainFactor gainLine
    let gainSpecification = specificationOf (draft 48000 24000L [ gainMove ] Budgets.defaults 1)
    same [ gainMove ] (RenderSpecification.moves gainSpecification)

/// <summary>
/// A move whose line starts before the clock or ends before it starts is refused with that clock fault at its position.
/// </summary>
[<Fact>]
let ``a move with a bad clock is refused at its position`` () =
    let reversed = moveOf 0 SteadyFrequency (lineFrom 10L 100.0 5L 200.0)

    same
        [ MoveRefused(0, MoveClock(EndBeforeStart(10L, 5L))) ]
        (faultsOf (draft 48000 24000L [ reversed ] Budgets.defaults 1))

    let beforeZero = moveOf 0 SteadyFrequency (lineFrom (-1L) 100.0 100L 200.0)

    same
        [ MoveRefused(0, MoveTime(AtStart, TimeNegative (-1.0 / 48000.0))) ]
        (faultsOf (draft 48000 24000L [ beforeZero ] Budgets.defaults 1))

    let good = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 200.0)
    let secondBad = moveOf 0 SteadyFrequency (lineFrom 10L 100.0 5L 200.0)

    same
        [ MoveRefused(1, MoveClock(EndBeforeStart(10L, 5L))) ]
        (faultsOf (draft 48000 24000L [ good; secondBad ] Budgets.defaults 1))

/// <summary>
/// A move whose frequency end is above half the rate is refused with the parameter, the value and the bound.
/// </summary>
[<Fact>]
let ``a frequency above half the rate is refused with its bound`` () =
    let tooHigh = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 30000.0)

    same
        [ MoveRefused(
            0,
            MoveParameter(parameterError FrequencyTo 30000.0 (AboveHighest 24000.0))
          ) ]
        (faultsOf (draft 48000 24000L [ tooHigh ] Budgets.defaults 1))

/// <summary>
/// A gain factor move whose start is not a number is refused with the level-from role and the not-a-number violation.
/// </summary>
[<Fact>]
let ``a gain factor move that starts at not a number is refused`` () =
    let notNumber = moveOf 0 GainFactor (lineFrom 0L Double.NaN 100L 0.5)

    match faultsOf (draft 48000 24000L [ notNumber ] Budgets.defaults 1) with
    | [ MoveRefused(position, MoveParameter error) ] ->
        same 0 position
        same (whole LevelFrom) error.Parameter
        Assert.True(Double.IsNaN error.Found)
        same NotANumber error.Violation
    | found -> Assert.Fail $"expected one not-a-number fault but got %A{found}"

/// <summary>
/// A move whose node number is negative is refused with that node number.
/// </summary>
[<Fact>]
let ``a move on a negative node is refused with its node number`` () =
    let negativeNode = moveOf (-1) SteadyFrequency (lineFrom 0L 100.0 100L 200.0)

    same
        [ MoveRefused(0, MoveNodeNegative (-1)) ]
        (faultsOf (draft 48000 24000L [ negativeNode ] Budgets.defaults 1))

/// <summary>
/// Every fault of a draft is collected and ordered rate, length, moves, budgets, engine, with move clocks and values unchecked when the rate is refused.
/// </summary>
[<Fact>]
let ``every fault of a draft is collected in the order written by hand`` () =
    let firstBad = moveOf 0 SteadyFrequency (lineFrom 10L 100.0 5L 200.0)
    let good = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 200.0)
    let secondBad = moveOf 0 SteadyFrequency (lineFrom (-1L) 100.0 100L 200.0)

    let budgets =
        { Budgets.MostNodes = -1
          MostDelaySamples = Budgets.defaults.MostDelaySamples
          MostStateCells = -2 }

    same
        [ RateRefused(RateNotPositive 0)
          LengthNegative (-5L)
          BudgetNegative(Nodes, -1)
          BudgetNegative(StateCells, -2)
          EngineVersionDiffers(7, 1) ]
        (faultsOf (draft 0 (-5L) [ firstBad; good; secondBad ] budgets 7))

/// <summary>
/// When the rate is refused the values of its moves are not range-checked.
/// </summary>
[<Fact>]
let ``a refused rate leaves move values unchecked`` () =
    let tooHigh = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 30000.0)
    same [ RateRefused(RateNotPositive 0) ] (faultsOf (draft 0 24000L [ tooHigh ] Budgets.defaults 1))

/// <summary>
/// With a valid rate a move whose frequency end is above half the rate is refused with its parameter fault.
/// </summary>
[<Fact>]
let ``with a valid rate a move value out of range is refused`` () =
    let tooHigh = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 30000.0)

    same
        [ MoveRefused(
            0,
            MoveParameter(parameterError FrequencyTo 30000.0 (AboveHighest 24000.0))
          ) ]
        (faultsOf (draft 48000 24000L [ tooHigh ] Budgets.defaults 1))

/// <summary>
/// A move's frequency value is checked against the rate of the draft: 22050 hertz is accepted at 44100 and refused at 32000.
/// </summary>
[<Fact>]
let ``a move frequency is bounded by half the rate of the draft`` () =
    let edge = moveOf 0 SteadyFrequency (lineFrom 0L 100.0 100L 22050.0)

    let accepted = specificationOf (draft 44100 24000L [ edge ] Budgets.defaults 1)
    same [ edge ] (RenderSpecification.moves accepted)

    same
        [ MoveRefused(
            0,
            MoveParameter(parameterError FrequencyTo 22050.0 (AboveHighest 16000.0))
          ) ]
        (faultsOf (draft 32000 24000L [ edge ] Budgets.defaults 1))
