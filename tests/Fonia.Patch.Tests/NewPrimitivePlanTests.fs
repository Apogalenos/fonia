module Fonia.Patch.Tests.NewPrimitivePlanTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

let private rate = rateOf 48000

/// <summary>
/// A value that a maker must give.
/// </summary>
/// <param name="result">The maker's result.</param>
/// <returns>The value.</returns>
let private made result =
    match result with
    | Ok value -> value
    | Error fault -> failwith $"a maker of the test refused: %A{fault}"

/// <summary>
/// A modulated delay primitive from delays in samples at 48000 hertz.
/// </summary>
/// <param name="name">The key's name.</param>
/// <param name="least">The least delay in samples.</param>
/// <param name="greatest">The greatest delay in samples.</param>
/// <returns>The primitive.</returns>
let private modulatedDelayOf name least greatest =
    Prim.ModulatedDelay(key name, real64 (float least / 48000.0), real64 (float greatest / 48000.0))

/// <summary>
/// A delay primitive from a delay in samples at 48000 hertz.
/// </summary>
/// <param name="name">The key's name.</param>
/// <param name="samples">The delay in samples.</param>
/// <returns>The primitive.</returns>
let private delayOf name samples =
    Prim.Delay(key name, real64 (float samples / 48000.0))

/// <summary>
/// A hold primitive from a period in samples at 48000 hertz.
/// </summary>
/// <param name="name">The key's name.</param>
/// <param name="samples">The period in samples.</param>
/// <returns>The primitive.</returns>
let private holdOf name samples =
    Prim.Hold(key name, real64 (float samples / 48000.0))

/// <summary>
/// The patch of a noise source through a chain of one-source nodes.
/// </summary>
/// <param name="prims">The primitives, each reading the one before.</param>
/// <returns>The patch.</returns>
let private chainOf prims =
    let nodes = node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) [] :: (prims |> List.mapi (fun index prim -> node prim [ index ]))
    settled { Draft.Inputs = 0; Outputs = [ List.length prims ]; Nodes = nodes }

/// <summary>
/// The plan of a patch, which must compile.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The plan.</returns>
let private planFor patch = planOf (compiled patch)

let private noiseKey = NoiseKey.ofSeed 1UL 2UL
let private biquadKind = Lowpass(1000.0, 0.7)
let private biquadPrim = Prim.Biquad(key "q", BiquadResponse.ofKind biquadKind)
let private coefficients = made (BiquadCoefficients.make rate biquadKind)
/// <summary>
/// The range of two delays, which must be made.
/// </summary>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <returns>The range.</returns>
let private rangeOf least greatest = made (DelayRange.create least greatest)

/// <summary>
/// The cells a primitive owns are as many as its state has words, each starting at zero; a modulated delay has a ring and no cell.
/// </summary>
[<Fact>]
let ``each new primitive owns the cells its state needs and all start at zero`` () =
    let cells prim = Footprint.initialCells prim

    same (List.replicate 4 Phase.zero) (cells biquadPrim)
    same [ Phase.zero ] (cells (Prim.OnePole(key "p", real32 0.9f)))
    same (List.replicate 2 Phase.zero) (cells (holdOf "h" 5))
    same (List.replicate 2 Phase.zero) (cells (Prim.LevelFollower(key "f", Decoupled, real32 0.002f, real32 0.02f)))
    same [ Phase.zero ] (cells (Prim.LevelFollower(key "f", Branching, real32 0.002f, real32 0.02f)))

    for prim in
        [ modulatedDelayOf "m" 32.0f 160.0f
          Prim.Shaper CubicCurve
          Prim.Quantiser 8
          Prim.GainCurve(real32 -20.0f, RatioSetting.Limiting, real32 6.0f)
          Prim.DecibelLevel
          Prim.DecibelGain ] do
        same [] (cells prim)

/// <summary>
/// The ring of a modulated delay holds one more than the whole part of its greatest delay; a range the maker refuses holds nothing, so that the
/// budgets are total; the other primitives hold none.
/// </summary>
[<Fact>]
let ``a modulated delay's ring holds the whole part of its greatest delay and one more`` () =
    let ring least greatest = Footprint.delaySamples rate (modulatedDelayOf "m" least greatest)

    same 161 (ring 32.0f 160.0f)
    same 2 (ring 1.0f 1.0f)
    same 101 (ring 96.5f 100.25f)
    same 159 (ring 32.0f 158.999f)
    same 0 (ring 0.5f 100.0f)
    same 0 (ring 10.0f 5.0f)
    same 0 (ring System.Single.NaN 5.0f)
    same 0 (ring 1.0f 20000000.0f)
    same 3 (Footprint.delaySamples rate (delayOf "d" 3))
    same 0 (Footprint.delaySamples rate biquadPrim)

/// <summary>
/// The longest inner block is the delay of a delay and the whole part of the least delay of a modulated one; a range that is refused allows none.
/// </summary>
[<Fact>]
let ``the block limit of a modulated delay is the whole part of its least delay`` () =
    let limit least greatest = Footprint.blockLimit rate (modulatedDelayOf "m" least greatest)

    same 32 (limit 32.0f 160.0f)
    same 96 (limit 96.5f 200.0f)
    same 1 (limit 1.0f 1.0f)
    same 1 (limit 1.999f 4.0f)
    same 0 (limit 0.5f 100.0f)
    same 7 (Footprint.blockLimit rate (delayOf "d" 7))
    same 0 (Footprint.blockLimit rate (holdOf "h" 4))

/// <summary>
/// The budget of delay memory counts the ring of a modulated delay, and the budget of state counts every cell of the new primitives.
/// </summary>
[<Fact>]
let ``the budgets count the rings and the cells of the new primitives`` () =
    let delayed =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2 ]
              Nodes =
                [ node (Prim.Noise(noiseKey)) []
                  node (Prim.Constant(real32 100.0f)) []
                  node (modulatedDelayOf "m" 32.0f 160.0f) [ 0; 1 ] ] }

    let under budgets patch = (Compile.compile (specificationOf { draftFor patch with Budgets = budgets })) |> Result.map ignore

    same (Ok()) (under { Budgets.defaults with MostDelaySamples = 161 } delayed)
    same (Error [ OverBudget(DelayMemory, 160, 161) ]) (under { Budgets.defaults with MostDelaySamples = 160 } delayed)

    let cells = chainOf [ biquadPrim ]
    same (Ok()) (under { Budgets.defaults with MostStateCells = 4 } cells)
    same (Error [ OverBudget(StateCells, 3, 4) ]) (under { Budgets.defaults with MostStateCells = 3 } cells)

    let both = chainOf [ Prim.OnePole(key "p", real32 0.9f); holdOf "h" 5 ]
    same (Error [ OverBudget(StateCells, 2, 3) ]) (under { Budgets.defaults with MostStateCells = 2 } both)
    same (Error [ OverBudget(Nodes, 2, 3) ]) (under { Budgets.defaults with MostNodes = 2 } both)

/// <summary>
/// The scratch blocks and the sources a kernel may overwrite are the kernels' own: none for the new primitives, and the output may take the
/// signal's slot for every one but the modulated delay.
/// </summary>
[<Fact>]
let ``the new kernels need no scratch and all but the modulated delay work in place`` () =
    let inPlace =
        [ biquadPrim
          Prim.OnePole(key "p", real32 0.9f)
          Prim.Shaper HardClipCurve
          Prim.Quantiser 8
          holdOf "h" 5
          Prim.LevelFollower(key "f", Decoupled, real32 0.002f, real32 0.02f)
          Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)
          Prim.DecibelLevel
          Prim.DecibelGain ]

    for prim in inPlace do
        same [ 0 ] (Liveness.inPlace prim)

    let modulated = modulatedDelayOf "m" 32.0f 160.0f
    same [] (Liveness.inPlace modulated)

    for prim in modulated :: inPlace do
        same 0 (Liveness.scratchCount prim)

/// <summary>
/// A biquad holds its coefficients as the maker gives them, made once by `compile`, and the offset of its four cells.
/// </summary>
[<Fact>]
let ``the plan of a biquad holds the coefficients and its cells`` () =
    let plan = planFor (chainOf [ biquadPrim ])

    same [ Step.Noise(noiseKey, 0); Step.Biquad(coefficients, 0, 0, 0) ] (Plan.steps plan)
    same (List.replicate 4 Phase.zero) (Plan.initialCells plan)
    same 1 (Plan.slotCount plan)
    same [ 0 ] (Plan.outputs plan)
    same [] (Plan.rings plan)
    same 128 (Plan.innerBlockCap plan)

/// <summary>
/// The cells of the nodes that own memory are laid out one after the other in the order of the table, and each step names its own.
/// </summary>
[<Fact>]
let ``the cells of several nodes follow one another in table order`` () =
    let plan = planFor (chainOf [ Prim.OnePole(key "p", real32 9197.675f); holdOf "h" 5; biquadPrim ])

    same
        [ Step.Noise(noiseKey, 0)
          Step.OnePole(made (OnePole.create (BitConverter.UInt32BitsToSingle 0x3E999999u)), 0, 0, 0)
          Step.Hold(made (HoldPeriod.create 5), 1, 0, 0)
          Step.Biquad(coefficients, 3, 0, 0) ]
        (Plan.steps plan)

    same (List.replicate 7 Phase.zero) (Plan.initialCells plan)

/// <summary>
/// The curves and the conversions hold their parameters in the validated types of their kernels and share the signal's slot.
/// </summary>
[<Fact>]
let ``the plan of the curves holds the kernels' own types`` () =
    let curve = GainCurve.make (made (Threshold.create -20.0f)) (Finite(made (Ratio.create 4.0f))) (made (KneeWidth.create 6.0f))

    let plan =
        planFor (
            chainOf
                [ Prim.Shaper CubicCurve
                  Prim.Quantiser 8
                  Prim.DecibelLevel
                  Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)
                  Prim.DecibelGain ]
        )

    same
        [ Step.Noise(noiseKey, 0)
          Step.Shaper(CubicCurve, 0, 0)
          Step.Quantiser(Quantiser.ofBitDepth (made (BitDepth.create 8)), 0, 0)
          Step.DecibelLevel(0, 0)
          Step.GainCurve(curve, 0, 0)
          Step.DecibelGain(0, 0) ]
        (Plan.steps plan)

    same [] (Plan.initialCells plan)

    let limiter = GainCurve.make (made (Threshold.create -6.0f)) Limiting (made (KneeWidth.create 0.0f))
    let limited = planFor (chainOf [ Prim.GainCurve(real32 -6.0f, RatioSetting.Limiting, real32 0.0f) ])
    same [ Step.Noise(noiseKey, 0); Step.GainCurve(limiter, 0, 0) ] (Plan.steps limited)

/// <summary>
/// A follower holds its two smoothings made once from the times and the rate, and the state of exactly its form: two cells for the decoupled
/// detector, one for the branching.
/// </summary>
[<Fact>]
let ``the plan of the followers holds the smoothings and the cells of each form`` () =
    let smoothing seconds = Smoothing.create rate (made (TimeConstant.create seconds))

    let settings attack release =
        { FollowerAttack = smoothing attack
          FollowerRelease = smoothing release }

    let plan =
        planFor (
            chainOf
                [ Prim.LevelFollower(key "d", Decoupled, real32 0.002f, real32 0.02f)
                  Prim.LevelFollower(key "b", Branching, real32 0.001f, real32 0.1f) ]
        )

    same
        [ Step.Noise(noiseKey, 0)
          Step.DecoupledFollower(settings 0.002f 0.02f, 0, 0, 0)
          Step.BranchingFollower(settings 0.001f 0.1f, 2, 0, 0) ]
        (Plan.steps plan)

    same (List.replicate 3 Phase.zero) (Plan.initialCells plan)

/// <summary>
/// A modulated delay's step holds its ring number, its range, the slot of its position and the slot of its written signal; its output is a
/// slot of its own, since the kernel does not work in place; the ring holds the greatest delay and one more, and the inner block is capped by the least.
/// </summary>
[<Fact>]
let ``the plan of a modulated delay holds its range its ring and its slots`` () =
    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (Prim.Constant(real32 100.0f)) []
                  node (modulatedDelayOf "m" 32.0f 160.0f) [ 0; 1 ] ] }

    let plan = planFor patch

    same
        [ Step.Constant(100.0f, 0)
          Step.Noise(noiseKey, 1)
          Step.ModulatedDelay(rate, 0, rangeOf 32.0f 160.0f, 0, 1, 2) ]
        (Plan.steps plan)

    same 3 (Plan.slotCount plan)
    same [ 2 ] (Plan.outputs plan)
    same [ 161 ] (Plan.rings plan)
    same 32 (Plan.innerBlockCap plan)
    same [] (Plan.initialCells plan)
    same [ { DelayWrite.Ring = 0; Source = 1; Path = OffFeedbackPath } ] (Plan.delayWrites plan)

/// <summary>
/// The least delay of the range caps the inner block as a fixed delay's length does: the least of the largest block, every delay and every least.
/// </summary>
[<Fact>]
let ``the inner block is capped by the least delay of every range`` () =
    let capOf least greatest =
        let patch =
            settled
                { Draft.Inputs = 0
                  Outputs = [ 2 ]
                  Nodes =
                    [ node (Prim.Noise noiseKey) []
                      node (Prim.Constant(real32 100.0f)) []
                      node (modulatedDelayOf "m" least greatest) [ 0; 1 ] ] }

        Plan.innerBlockCap (planFor patch)

    same 96 (capOf 96.5f 200.0f)
    same 128 (capOf 200.0f 300.0f)
    same 128 (capOf 128.0f 300.0f)
    same 127 (capOf 127.9f 300.0f)
    same 1 (capOf 1.0f 1.0f)

    let withDelay =
        settled
            { Draft.Inputs = 0
              Outputs = [ 3 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (Prim.Constant(real32 100.0f)) []
                  node (modulatedDelayOf "m" 90.0f 200.0f) [ 0; 1 ]
                  node (delayOf "d" 40) [ 2 ] ] }

    same 40 (Plan.innerBlockCap (planFor withDelay))
    same [ 40; 201 ] (Plan.rings (planFor withDelay))

/// <summary>
/// The flanger's loop compiles: the modulated delay's written source is built from its own read, the line is on a feedback path, the position
/// and the signal share a slot after the position is dead, and every slot is the one the rule of the liveness gives.
/// </summary>
[<Fact>]
let ``the loop of a flanger compiles with its line on a feedback path`` () =
    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 4 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (Prim.Constant(real32 100.0f)) []
                  node (modulatedDelayOf "m" 32.0f 160.0f) [ 4; 1 ]
                  node (Prim.Gain(real32 0.5f)) [ 2 ]
                  node Prim.Add [ 0; 3 ] ] }

    let plan = planFor patch

    same
        [ Step.Constant(100.0f, 0)
          Step.Noise(noiseKey, 1)
          Step.ModulatedDelay(rate, 0, rangeOf 32.0f 160.0f, 0, 0, 2)
          Step.Gain(0.5f, 2, 0)
          Step.Add(1, 0, 0) ]
        (Plan.steps plan)

    same 3 (Plan.slotCount plan)
    same [ 0 ] (Plan.outputs plan)
    same [ { DelayWrite.Ring = 0; Source = 0; Path = OnFeedbackPath } ] (Plan.delayWrites plan)
    same 32 (Plan.innerBlockCap plan)

/// <summary>
/// A feedback path is judged by what is written into the line. A modulated delay whose position comes from a delay that reads it is not on a
/// feedback path of its own, and the delay that reads it is.
/// </summary>
[<Fact>]
let ``a line is on a feedback path only through the signal written into it`` () =
    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 1 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (delayOf "d" 1) [ 2 ]
                  node (modulatedDelayOf "a" 2.0f 8.0f) [ 0; 1 ] ] }

    same
        [ node (Prim.Noise noiseKey) []
          node (delayOf "d" 1) [ 2 ]
          node (modulatedDelayOf "a" 2.0f 8.0f) [ 0; 1 ] ]
        (Patch.nodes patch)

    let plan = planFor patch

    same
        [ Step.Noise(noiseKey, 0)
          Step.Delay(0, 1, 2, 1)
          Step.ModulatedDelay(rate, 1, rangeOf 2.0f 8.0f, 1, 0, 2) ]
        (Plan.steps plan)

    same [ { DelayWrite.Ring = 0; Source = 2; Path = OnFeedbackPath }; { DelayWrite.Ring = 1; Source = 0; Path = OffFeedbackPath } ] (Plan.delayWrites plan)
    same [ 1; 9 ] (Plan.rings plan)
    same 1 (Plan.innerBlockCap plan)
