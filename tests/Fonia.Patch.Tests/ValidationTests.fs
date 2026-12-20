module Fonia.Patch.Tests.ValidationTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// A draft.
/// </summary>
/// <param name="inputs">The number of inputs.</param>
/// <param name="outputs">The outputs.</param>
/// <param name="nodes">The nodes.</param>
/// <returns>The draft.</returns>
let private draft inputs outputs nodes =
    { Draft.Inputs = inputs
      Outputs = outputs
      Nodes = nodes }

let private constant = Prim.Constant(real32 1.0f)
let private gain = Prim.Gain(real32 2.0f)
let private add = Prim.Add

/// <summary>
/// A patch with no input and one or two outputs has legal ports.
/// </summary>
[<Fact>]
let ``no input and one or two outputs are the legal ports`` () =
    same [] (Validation.ports (draft 0 [ 0 ] [ node constant [] ]))
    same [] (Validation.ports (draft 0 [ 0; 1 ] [ node constant []; node gain [ 0 ] ]))

/// <summary>
/// Open inputs, no output and too many outputs are each reported, with the counts.
/// </summary>
[<Fact>]
let ``open inputs no output and too many outputs are reported with their counts`` () =
    same [ InputsOpen 2; NoOutput ] (Validation.ports (draft 2 [] []))
    same [ TooManyOutputs(3, 2) ] (Validation.ports (draft 0 [ 0; 0; 0 ] [ node constant [] ]))
    same [ InputsOpen 1; TooManyOutputs(4, 2) ] (Validation.ports (draft 1 [ 0; 0; 0; 0 ] [ node constant [] ]))

/// <summary>
/// A source that is not earlier, outside a delay, is a forward reference.
/// </summary>
[<Fact>]
let ``a source that is not earlier and is not a delay's is a forward reference`` () =
    same [ ForwardReference(0, 1) ] (Validation.table (draft 0 [ 1 ] [ node gain [ 1 ]; node constant [] ]))

/// <summary>
/// A delay's source may name a later node and no fault is found on the loop that goes through it.
/// </summary>
[<Fact>]
let ``a delay's source may point forward and a loop through a delay is no fault`` () =
    let delay = Prim.Delay(key "d", real64 (3.0 / 48000.0))
    same [] (Validation.table (draft 0 [ 1 ] [ node delay [ 1 ]; node gain [ 0 ] ]))

/// <summary>
/// Two nodes reading each other have no delay on their loop; each forward read is reported and so is the loop.
/// </summary>
[<Fact>]
let ``two nodes reading each other are a forward reference and a loop without delay`` () =
    same
        [ ForwardReference(0, 1); LoopWithoutDelay [ 0; 1 ] ]
        (Validation.table (draft 0 [ 1 ] [ node gain [ 1 ]; node gain [ 0 ] ]))

/// <summary>
/// A node reading itself is a loop of one node.
/// </summary>
[<Fact>]
let ``a node reading itself is a loop of one`` () =
    same [ ForwardReference(0, 0); LoopWithoutDelay [ 0 ] ] (Validation.table (draft 0 [ 0 ] [ node gain [ 0 ] ]))

/// <summary>
/// A node that only reads a loop, or is only read by it, is not part of it.
/// </summary>
[<Fact>]
let ``nodes downstream or upstream of a loop are not in it`` () =
    let faults =
        Validation.table (
            draft
                0
                [ 3 ]
                [ node gain [ 1 ]
                  node gain [ 0 ]
                  node constant []
                  node add [ 1; 2 ] ]
        )

    same [ ForwardReference(0, 1); LoopWithoutDelay [ 0; 1 ] ] faults

/// <summary>
/// A table with several faults reports all of them: the draft's in order, then the loop.
/// </summary>
[<Fact>]
let ``a table with several faults reports every one of them`` () =
    let faults =
        Validation.table (
            draft
                0
                [ 0; 9 ]
                [ node gain [ 1 ]
                  node gain [ 0 ]
                  node (Prim.Sine(key "s", steady 440.0)) [ 5 ]
                  node (Prim.Sine(key "s", steady 440.0)) [] ]
        )

    same
        [ ForwardReference(0, 1)
          SourceCountDiffers(2, 0, 1) |> TableRefused
          SourceOutOfRange(2, 5) |> TableRefused
          KeyRepeated(key "s", 2, 3) |> TableRefused
          OutputOutOfRange(1, 9) |> TableRefused
          LoopWithoutDelay [ 0; 1 ] ]
        faults

/// <summary>
/// A node's segments that meet exactly, or meet with a jump of value, are accepted.
/// </summary>
[<Fact>]
let ``segments that meet are accepted even with a jump of value`` () =
    let segment first last startValue endValue =
        { TimedSegment.StartTime = real64 (float first / 48000.0)
          EndTime = real64 (float last / 48000.0)
          Movement = Movement.Straight(real64 startValue, real64 endValue) }

    let rate = rateOf 48000
    same [] (Validation.envelopeSequence rate 4 [ segment 0L 100L 0.0 1.0; segment 100L 200L 0.25 0.0 ])
    same [] (Validation.envelopeSequence rate 4 [])
    same [] (Validation.envelopeSequence rate 4 [ segment 5L 6L 0.0 1.0 ])

/// <summary>
/// An overlap and a gap are each reported with the number of the later segment.
/// </summary>
[<Fact>]
let ``an overlap and a gap are reported at the later segment`` () =
    let segment first last =
        { TimedSegment.StartTime = real64 (float first / 48000.0)
          EndTime = real64 (float last / 48000.0)
          Movement = Movement.Straight(real64 0.0, real64 1.0) }

    let rate = rateOf 48000
    same [ EnvelopeOverlap(7, 1) ] (Validation.envelopeSequence rate 7 [ segment 0L 100L; segment 99L 200L ])
    same [ EnvelopeGap(7, 1) ] (Validation.envelopeSequence rate 7 [ segment 0L 100L; segment 101L 200L ])

    same
        [ EnvelopeGap(7, 1); EnvelopeOverlap(7, 2); EnvelopeGap(7, 3) ]
        (Validation.envelopeSequence rate 7 [ segment 0L 10L; segment 20L 30L; segment 25L 40L; segment 50L 60L ])

/// <summary>
/// Each resource over its limit is reported, the nodes first; a need equal to the limit passes.
/// </summary>
[<Fact>]
let ``a resource over its budget is reported and one at its budget passes`` () =
    let nodes =
        [ node (Prim.Delay(key "a", real64 (6.0 / 48000.0))) [ 2 ]
          node (Prim.Delay(key "b", real64 (5.0 / 48000.0))) [ 2 ]
          node (Prim.Sine(key "s", steady 440.0)) []
          node (Prim.Bank(key "k", [])) [] ]

    let limits nodesLimit delayLimit cellLimit =
        { Budgets.MostNodes = nodesLimit
          MostDelaySamples = delayLimit
          MostStateCells = cellLimit }

    let rate = rateOf 48000
    same [] (Validation.budgets rate (limits 4 11 1) nodes)
    same [ OverBudget(Nodes, 3, 4) ] (Validation.budgets rate (limits 3 11 1) nodes)
    same [ OverBudget(DelayMemory, 10, 11) ] (Validation.budgets rate (limits 4 10 1) nodes)
    same [ OverBudget(StateCells, 0, 1) ] (Validation.budgets rate (limits 4 11 0) nodes)
    same [ OverBudget(Nodes, 1, 4); OverBudget(DelayMemory, 0, 11); OverBudget(StateCells, 0, 1) ] (Validation.budgets rate (limits 1 0 0) nodes)

/// <summary>
/// A node's parameters and clocks are all checked and every fault returned together.
/// </summary>
[<Fact>]
let ``a node with several bad parameters reports each of them`` () =
    let rate = rateOf 48000

    let faults =
        Validation.node
            rate
            3
            (Prim.Operator(key "o", Tuning.Sweeping(lineBetween 10L 30000.0 5L 100.0), real32 nanf))

    match faults with
    | [ first; ParameterRefused(3, notANumber); last ] ->
        same
            (ParameterRefused(
                3,
                { Parameter = { Role = FrequencyFrom; Place = Whole }
                  Found = 30000.0
                  Violation = AboveHighest 24000.0 }
            ))
            first

        Assert.True(
            notANumber.Parameter = { Role = ModulationIndex; Place = Whole }
            && System.Double.IsNaN notANumber.Found
            && notANumber.Violation = NotANumber
        )

        same (RampRefused(3, Whole, EndBeforeStart(10L, 5L))) last
    | other -> Assert.Fail $"expected three faults, got %A{other}"

/// <summary>
/// A good node has no fault.
/// </summary>
[<Fact>]
let ``a node whose parameters are inside their specifications has no fault`` () =
    let rate = rateOf 48000
    same [] (Validation.node rate 0 (Prim.Sine(key "s", steady 24000.0)))
    same [] (Validation.node rate 0 (Prim.Gain(real32 3.0e38f)))
    same [] (Validation.node rate 0 (Prim.Ramp(lineBetween 0L -1.0e300 100L 1.0e300)))
