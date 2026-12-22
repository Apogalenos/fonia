module Fonia.Patch.Tests.CompileTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PatchGen
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// A draft with no input.
/// </summary>
/// <param name="outputs">The outputs.</param>
/// <param name="nodes">The nodes.</param>
/// <returns>The draft.</returns>
let private closed outputs nodes =
    { Draft.Inputs = 0
      Outputs = outputs
      Nodes = nodes }

/// <summary>
/// A straight segment of an envelope.
/// </summary>
/// <param name="first">The time in seconds where it starts.</param>
/// <param name="last">The time in seconds where it ends.</param>
/// <param name="startValue">The value at its start.</param>
/// <param name="endValue">The value at its end.</param>
/// <returns>The segment.</returns>
let private straight first last startValue endValue =
    { TimedSegment.StartTime = real64 first
      EndTime = real64 last
      Movement = Movement.Straight(real64 startValue, real64 endValue) }

/// <summary>
/// A sine and a gain in sequence compile to two steps that share the one slot, because a gain works in place.
/// </summary>
[<Fact>]
let ``a sine through a gain is two steps in one slot`` () =
    let patch = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.gain 0.5f)
    same [ node (Prim.Sine(key "s", steady 440.0)) []; node (Prim.Gain(real32 0.5f)) [ 0 ] ] (Patch.nodes patch)
    let plan = planOf (compiled patch)

    same
        [ Step.Sine(Pitch.held (rateOf 48000) 440.0<hertz>, 0, 0)
          Step.Gain(0.5f, 0, 0) ]
        (Plan.steps plan)

    same [ 0 ] (Plan.outputs plan)
    same 1 (Plan.slotCount plan)
    same 128 (Plan.slotLength plan)
    same 128 (Plan.innerBlockCap plan)
    same [ Phase.zero ] (Plan.initialCells plan)
    same [] (Plan.rings plan)
    same 1000L (Plan.length plan / 1L<sample>)

/// <summary>
/// Two oscillators keep their own cells of state at consecutive offsets and their own slots until the product reads them.
/// </summary>
[<Fact>]
let ``two oscillators have consecutive cells and their own slots until the product`` () =
    let patch =
        Operators.sequence
            (Operators.alongside (Patch.sine (key "a") (steady 500.0)) (Patch.sine (key "b") (steady 130.0)))
            Patch.multiply

    let plan = planOf (compiled patch)
    let rate = rateOf 48000

    same
        [ Step.Sine(Pitch.held rate 500.0<hertz>, 0, 0)
          Step.Sine(Pitch.held rate 130.0<hertz>, 1, 1)
          Step.Multiply(0, 1, 0) ]
        (Plan.steps plan)

    same 2 (Plan.slotCount plan)
    same [ Phase.zero; Phase.zero ] (Plan.initialCells plan)

/// <summary>
/// A stereo patch names two different slots as its outputs.
/// </summary>
[<Fact>]
let ``two outputs are two slots`` () =
    let patch = Operators.alongside (Patch.sine (key "l") (steady 440.0)) (Patch.sine (key "r") (steady 660.0))
    let plan = planOf (compiled patch)
    same [ 0; 1 ] (Plan.outputs plan)
    same 2 (Plan.slotCount plan)

/// <summary>
/// The echo of the reference with a delay of one sample has an inner block of one sample, and its delay's source is the sum's slot.
/// </summary>
[<Fact>]
let ``a feedback delay of one sample caps the inner block at one and reads the sum's slot`` () =
    let nodes =
        [ node (Prim.Constant(real32 1.0f)) []
          node (Prim.Delay(key "e", real64 (1.0 / 48000.0))) [ 3 ]
          node (Prim.Gain(real32 0.75f)) [ 1 ]
          node Prim.Add [ 0; 2 ] ]

    let patch = settled (closed [ 3 ] nodes)
    same nodes (Patch.nodes patch)
    let plan = planOf (compiled patch)

    same
        [ Step.Constant(1.0f, 0)
          Step.Delay(0, 1, 0, 1)
          Step.Gain(0.75f, 1, 1)
          Step.Add(0, 1, 0) ]
        (Plan.steps plan)

    same [ 0 ] (Plan.outputs plan)
    same 2 (Plan.slotCount plan)
    same 1 (Plan.innerBlockCap plan)
    same 1 (Plan.slotLength plan)
    same [ 1 ] (Plan.rings plan)

/// <summary>
/// A delay longer than the largest inner block leaves the cap at the largest.
/// </summary>
[<Fact>]
let ``a long delay leaves the inner block at its largest`` () =
    let nodes =
        [ node (Prim.Constant(real32 1.0f)) []
          node (Prim.Delay(key "e", real64 (9600.0 / 48000.0))) [ 3 ]
          node (Prim.Gain(real32 0.5f)) [ 1 ]
          node Prim.Add [ 0; 2 ] ]

    let plan = planOf (compiled (settled (closed [ 3 ] nodes)))
    same 128 (Plan.innerBlockCap plan)
    same 128 (Plan.slotLength plan)
    same [ 9600 ] (Plan.rings plan)

/// <summary>
/// With several delays the cap is the shortest of them, not the longest, and the rings are numbered in table order.
/// </summary>
[<Fact>]
let ``the cap is the shortest delay and the rings follow the table`` () =
    let nodes =
        [ node (Prim.Constant(real32 1.0f)) []
          node (Prim.Delay(key "a", real64 (300.0 / 48000.0))) [ 0 ]
          node (Prim.Delay(key "b", real64 (50.0 / 48000.0))) [ 0 ]
          node Prim.Add [ 1; 2 ] ]

    let patch = settled (closed [ 3 ] nodes)
    same nodes (Patch.nodes patch)
    let plan = planOf (compiled patch)
    same 50 (Plan.innerBlockCap plan)
    same [ 300; 50 ] (Plan.rings plan)

    same
        [ Step.Constant(1.0f, 0)
          Step.Delay(0, 300, 0, 1)
          Step.Delay(1, 50, 0, 2)
          Step.Add(1, 2, 1) ]
        (Plan.steps plan)

/// <summary>
/// A bank has a cell for each partial, started at its start phase, and two scratch slots.
/// </summary>
[<Fact>]
let ``a bank has a cell for each partial and two scratch slots`` () =
    let partials =
        [ { PartialSpec.Tuning = steady 220.0
            Loudness = Loudness.Moving(lineBetween 0L 0.2 48000L 0.0)
            StartSteps = 0u }
          { PartialSpec.Tuning = steady 440.0
            Loudness = Loudness.Constant(real32 0.5f)
            StartSteps = 0x40000000u } ]

    let plan = planOf (compiled (Patch.bank (key "b") partials))
    let rate = rateOf 48000

    let bank =
        { Bank.Rate = rate
          Partials =
            [ { Partial.Frequency = PartialFrequency.Steady 220.0<hertz>
                Level = PartialLevel.Moving(rampOf 0L 0.2 48000L 0.0)
                StartPhase = Phase.ofSteps 0u }
              { Partial.Frequency = PartialFrequency.Steady 440.0<hertz>
                Level = PartialLevel.Constant 0.5f
                StartPhase = Phase.ofSteps 0x40000000u } ] }

    same [ Step.Bank(bank, 0, 1, 2, 0) ] (Plan.steps plan)
    same 3 (Plan.slotCount plan)
    same [ Phase.ofSteps 0u; Phase.ofSteps 0x40000000u ] (Plan.initialCells plan)

/// <summary>
/// A ramped gain takes a scratch slot of its own and works in place on its source.
/// </summary>
[<Fact>]
let ``a ramped gain has a scratch slot and works in place`` () =
    let patch = Operators.sequence (Patch.noise (NoiseKey.ofSeed 1UL 0UL)) (Patch.rampedGain (lineBetween 0L 1.0 9000L 0.0))
    let plan = planOf (compiled patch)

    same
        [ Step.Noise(NoiseKey.ofSeed 1UL 0UL, 0)
          Step.RampedGain(rampOf 0L 1.0 9000L 0.0, 1, 0, 0) ]
        (Plan.steps plan)

    same 2 (Plan.slotCount plan)

/// <summary>
/// A moving frequency and a moving gain turn into a gliding pitch and a ramped gain.
/// </summary>
[<Fact>]
let ``moves turn a steady frequency into a glide and a gain into a ramped gain`` () =
    let patch = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.gain 0.5f)

    let draft =
        { draftFor patch with
            Moves =
                [ { OfNode = 0
                    Target = SteadyFrequency
                    Line = lineBetween 0L 440.0 1000L 880.0 }
                  { OfNode = 1
                    Target = GainFactor
                    Line = lineBetween 0L 1.0 1000L 0.0 } ] }

    let plan = planOf (Compile.compile (specificationOf draft))

    same
        [ Step.Sine(Pitch.gliding (rateOf 48000) (rampOf 0L 440.0 1000L 880.0), 0, 0)
          Step.RampedGain(rampOf 0L 1.0 1000L 0.0, 1, 0, 0) ]
        (Plan.steps plan)

    same 2 (Plan.slotCount plan)

/// <summary>
/// Moves that name no node, a parameter the node lacks, or one already moved are each reported with their positions.
/// </summary>
[<Fact>]
let ``moves that cannot be applied are all reported`` () =
    let patch = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.gain 0.5f)
    let line = lineBetween 0L 1.0 100L 2.0

    let draft =
        { draftFor patch with
            Moves =
                [ { OfNode = 5; Target = SteadyFrequency; Line = line }
                  { OfNode = 1; Target = SteadyFrequency; Line = line }
                  { OfNode = 0; Target = GainFactor; Line = line }
                  { OfNode = 0; Target = SteadyFrequency; Line = line }
                  { OfNode = 0; Target = SteadyFrequency; Line = line } ] }

    same
        [ MoveTargetMissing(0, 5)
          MoveTargetAbsent(1, 1, SteadyFrequency)
          MoveTargetAbsent(2, 0, GainFactor)
          MoveRepeated(4, 0, SteadyFrequency) ]
        (faultsOf (Compile.compile (specificationOf draft)))

/// <summary>
/// A patch with an open input, too many outputs, a ramp that ends first, an envelope that does not fit, a frequency
/// and a gain out of range reports every one of them.
/// </summary>
[<Fact>]
let ``a patch with many faults reports every one of them at once`` () =
    let segments =
        [ straight 0.0 (100.0 / 48000.0) 0.0 1.0
          { TimedSegment.StartTime = real64 (150.0 / 48000.0)
            EndTime = real64 (200.0 / 48000.0)
            Movement = Movement.Exponential(real64 1.0, real64 2000.0) }
          straight (190.0 / 48000.0) (300.0 / 48000.0) 1.0 0.0 ]

    let patch =
        Operators.alongside
            (Operators.alongside (Patch.gain infinityf) (Patch.sine (key "a") (steady 30000.0)))
            (Operators.alongside (Patch.ramp (lineBetween 10L 0.0 5L 1.0)) (Patch.envelope segments))

    let ramp = indexOfKind "ramp" patch
    let envelope = indexOfKind "envelope" patch
    let sine = indexOfKind "sine" patch
    let gain = indexOfKind "gain" patch

    let expected =
        [ InputsOpen 1
          TooManyOutputs(4, 2) ]
        @ ([ RampRefused(ramp, Whole, EndBeforeStart(10L, 5L))
             ParameterRefused(
                 envelope,
                 { Parameter = { Role = OctaveSpan; Place = InSegment 1 }
                   Found = 2000.0
                   Violation = AboveHighest 1000.0 }
             )
             EnvelopeGap(envelope, 1)
             EnvelopeOverlap(envelope, 2)
             ParameterRefused(
                 sine,
                 { Parameter = { Role = Frequency; Place = Whole }
                   Found = 30000.0
                   Violation = AboveHighest 24000.0 }
             )
             ParameterRefused(
                 gain,
                 { Parameter = { Role = Factor; Place = Whole }
                   Found = Double.PositiveInfinity
                   Violation = AboveHighest(float Single.MaxValue) }
             ) ]
           |> List.sortBy (fun fault ->
               match fault with
               | RampRefused(index, _, _)
               | ParameterRefused(index, _)
               | EnvelopeGap(index, _)
               | EnvelopeOverlap(index, _) -> index
               | InputsOpen _
               | NoOutput
               | TooManyOutputs _
               | TableRefused _
               | ForwardReference _
               | LoopWithoutDelay _
               | LineTimeRefused _
               | SegmentTimeRefused _
               | DelayTimeRefused _
               | DelayTooShort _
               | RangeTimeRefused _
               | HoldTimeRefused _
               | HoldTooShort _
               | EnvelopeSegmentRefused _
               | MoveTargetMissing _
               | MoveTargetAbsent _
               | MoveRepeated _
               | OverBudget _
               | ClipRateRefused _
               | DelayLengthRefused _
               | DutyRefused _
               | DelayRangeRefused _
               | BiquadRefused _
               | PoleRefused _
               | BitDepthRefused _
               | HoldPeriodRefused _
               | TimeConstantRefused _
               | ThresholdRefused _
               | RatioRefused _
               | KneeRefused _
               | StateVariableRefused _
               | CutOffRefused _
               | DrivenPartialRefused _
               | PortNameRefused _
               | PortDefaultsDiffer _
               | PortRolesDiffer _
               | FlowFromNowRefused _
               | FlowPlanRefused _
               | StringRefused _
               | ModalRefused _
               | PickupRefused _ -> -1))

    same expected (faultsOf (compiled patch))

/// <summary>
/// A patch over each of its budgets is refused with all of them, and one exactly at its budgets passes.
/// </summary>
[<Fact>]
let ``every budget over is reported and one at the limit passes`` () =
    let nodes =
        [ node (Prim.Constant(real32 1.0f)) []
          node (Prim.Delay(key "e", real64 (7.0 / 48000.0))) [ 3 ]
          node (Prim.Gain(real32 0.75f)) [ 1 ]
          node Prim.Add [ 0; 2 ]
          node (Prim.Sine(key "s", steady 440.0)) [] ]

    let patch = settled (closed [ 3 ] nodes)

    let within =
        { Budgets.MostNodes = 5
          MostDelaySamples = 7
          MostStateCells = 1 }

    let planned limits =
        Compile.compile (specificationOf { draftFor patch with Budgets = limits })

    Assert.True(Result.isOk (planned within))
    same [ OverBudget(Nodes, 4, 5) ] (faultsOf (planned { within with MostNodes = 4 }))
    same [ OverBudget(DelayMemory, 6, 7) ] (faultsOf (planned { within with MostDelaySamples = 6 }))
    same [ OverBudget(StateCells, 0, 1) ] (faultsOf (planned { within with MostStateCells = 0 }))

    same
        [ OverBudget(Nodes, 0, 5); OverBudget(DelayMemory, 0, 7); OverBudget(StateCells, 0, 1) ]
        (faultsOf (planned { MostNodes = 0; MostDelaySamples = 0; MostStateCells = 0 }))

/// <summary>
/// The default budgets are the ones written down.
/// </summary>
[<Fact>]
let ``the default budgets are 4096 nodes 2 to the 22 samples of delay and 65536 cells`` () =
    same { Budgets.MostNodes = 4096; MostDelaySamples = 4194304; MostStateCells = 65536 } Budgets.defaults

/// <summary>
/// An empty patch has no output and so is refused; a patch with an input is refused with the count.
/// </summary>
[<Fact>]
let ``the empty patch and a patch with an open input are refused`` () =
    same [ NoOutput ] (faultsOf (compiled Patch.empty))
    same [ InputsOpen 1 ] (faultsOf (compiled Patch.wire))

/// <summary>
/// A moment of the build: the same specification compiles to the same plan.
/// </summary>
[<Fact>]
let ``compiling the same specification twice gives equal results`` () =
    let patch = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.gain 0.5f)
    same (compiled patch) (compiled patch)

/// <summary>
/// The five reference patches compile, and each plan has the shape the reference needs.
/// </summary>
[<Fact>]
let ``the pm pair compiles with two oscillators in two cells`` () =
    let nodes =
        [ node (Prim.Sine(key "mod", steady 480.0)) []
          node (Prim.Envelope [ { TimedSegment.StartTime = real64 0.0; EndTime = real64 0.5; Movement = Movement.Exponential(real64 1.0, real64 -10.0) } ]) []
          node (Prim.Operator(key "pm", steady 240.0, real32 (BitConverter.Int32BitsToSingle 0x3EA2F983))) [ 0 ]
          node Prim.Multiply [ 2; 1 ] ]

    let plan = planOf (compiled (settled (closed [ 3 ] nodes)))
    same 4 (List.length (Plan.steps plan))
    same [ Phase.zero; Phase.zero ] (Plan.initialCells plan)
    same 128 (Plan.innerBlockCap plan)

/// <summary>
/// The bell is one bank of eight partials.
/// </summary>
[<Fact>]
let ``the bell compiles to one bank of eight cells`` () =
    let frequencies = [ 220.0; 440.0; 520.52; 662.64; 880.0; 1106.16; 1171.28; 1320.0 ]
    let levels = [ 0.20; 0.25; 0.18; 0.15; 0.10; 0.06; 0.04; 0.02 ]
    let ends = [ 48000L; 44000L; 36000L; 30000L; 24000L; 18000L; 12000L; 6000L ]
    let phases = [ 0x00000000u; 0x40000000u; 0x80000000u; 0xC0000000u; 0x20000000u; 0x60000000u; 0xA0000000u; 0xE0000000u ]

    let partials =
        List.zip3 (List.zip frequencies levels) ends phases
        |> List.map (fun ((frequency, level), last, phase) ->
            { PartialSpec.Tuning = steady frequency
              Loudness = Loudness.Moving(lineBetween 0L level last 0.0)
              StartSteps = phase })

    let plan = planOf (compiled (Patch.bank (key "bell") partials))
    same 1 (List.length (Plan.steps plan))
    same (phases |> List.map Phase.ofSteps) (Plan.initialCells plan)
    same 3 (Plan.slotCount plan)

/// <summary>
/// The noise burst, the ring pair at 44100 hertz and the two echoes compile.
/// </summary>
[<Fact>]
let ``the noise burst the ring pair and the echoes compile`` () =
    let burst =
        settled (closed [ 1 ] [ node (Prim.Noise(NoiseKey.ofSeed 1UL 0UL)) []; node (Prim.RampedGain(lineBetween 0L 1.0 9000L 0.0)) [ 0 ] ])

    same 2 (List.length (Plan.steps (planOf (compiled burst))))

    let ring =
        settled (
            closed
                [ 4 ]
                [ node (Prim.Sine(key "a", steady 500.0)) []
                  node (Prim.Sine(key "b", steady 130.0)) []
                  node Prim.Multiply [ 0; 1 ]
                  node (Prim.Envelope [ straight 0.0 0.05 0.0 1.0; straight 0.05 0.5 1.0 0.0 ]) []
                  node Prim.Multiply [ 2; 3 ] ]
        )

    let ringPlan = planOf (Compile.compile (specificationOf { draftFor ring with RateHertz = 44100 }))
    same 5 (List.length (Plan.steps ringPlan))
    same 3 (Plan.slotCount ringPlan)

    let echo samples gain =
        settled (
            closed
                [ 5 ]
                [ node (Prim.Sine(key "osc", steady 880.0)) []
                  node (Prim.Envelope [ straight 0.0 0.05 1.0 0.0 ]) []
                  node Prim.Multiply [ 0; 1 ]
                  node (Prim.Delay(key "echo", real64 (float samples / 48000.0))) [ 5 ]
                  node (Prim.Gain(real32 gain)) [ 3 ]
                  node Prim.Add [ 2; 4 ] ]
        )

    let long = planOf (compiled (echo 9600 0.5f))
    same 128 (Plan.innerBlockCap long)
    same [ 9600 ] (Plan.rings long)
    let one = planOf (compiled (echo 1 0.75f))
    same 1 (Plan.innerBlockCap one)
    same [ 1 ] (Plan.rings one)

/// <summary>
/// The slots a step names.
/// </summary>
/// <param name="step">The step.</param>
/// <returns>Every slot the step reads or writes.</returns>
let private slotsNamed step =
    match step with
    | Step.Constant(_, output)
    | Step.Ramp(_, output)
    | Step.Noise(_, output)
    | Step.SampleSource(_, output)
    | Step.ParameterPort(_, output)
    | Step.Flow(_, output)
    | Step.Envelope(_, output) -> [ output ]
    | Step.Gain(_, source, output) -> [ source; output ]
    | Step.RampedGain(_, scratch, source, output) -> [ scratch; source; output ]
    | Step.Multiply(first, second, output)
    | Step.Add(first, second, output) -> [ first; second; output ]
    | Step.AmplitudeModulate(_, carrier, modulator, output) -> [ carrier; modulator; output ]
    | Step.Sine(_, _, output)
    | Step.Saw(_, _, output)
    | Step.Triangle(_, _, output) -> [ output ]
    | Step.AdditiveWave(_, _, _, _, output) -> [ output ]
    | Step.Operator(_, _, modulator, _, output) -> [ modulator; output ]
    | Step.Pulse(_, _, _, output) -> [ output ]
    | Step.DrivenSine(_, frequency, _, output)
    | Step.DrivenSaw(_, frequency, _, output)
    | Step.DrivenTriangle(_, frequency, _, output) -> [ frequency; output ]
    | Step.DrivenAdditiveWave(_, _, frequency, _, output) -> [ frequency; output ]
    | Step.DrivenOperator(_, _, modulator, frequency, _, output) -> [ modulator; frequency; output ]
    | Step.DrivenPulse(_, _, frequency, _, output) -> [ frequency; output ]
    | Step.Bank(_, _, first, second, output) -> [ first; second; output ]
    | Step.Delay(_, _, source, output) -> [ source; output ]
    | Step.ModulatedDelay(_, _, _, driving, source, output) -> [ driving; source; output ]
    | Step.StringLoop(_, _, _, excitation, pitch, output) -> [ excitation; pitch; output ]
    | Step.BowedString(_, _, _, velocity, grip, pitch, output) -> [ velocity; grip; pitch; output ]
    | Step.ModalBank(_, _, source, output) -> [ source; output ]
    | Step.Pickup(_, _, _, signal, pitch, output) -> [ signal; pitch; output ]
    | Step.StateVariable(_, _, _, _, cutOffs, scratch, source, output) -> [ cutOffs; scratch; source; output ]
    | Step.Biquad(_, _, source, output)
    | Step.OnePole(_, _, source, output)
    | Step.Shaper(_, source, output)
    | Step.Quantiser(_, source, output)
    | Step.Hold(_, _, source, output)
    | Step.DecoupledFollower(_, _, source, output)
    | Step.BranchingFollower(_, _, source, output)
    | Step.GainCurve(_, source, output)
    | Step.DecibelLevel(source, output)
    | Step.DecibelGain(source, output) -> [ source; output ]

/// <summary>
/// On generated patches that can be rendered, compile succeeds with one step for each node, every slot named is a slot the
/// plan counts, and the cap is the least of 128, the delays' lengths and the least delay, two samples, of each modulated delay
/// the generator draws, whose ring holds ten (the range 2 to 9).
/// </summary>
[<Property(MaxTest = 300)>]
let ``compile of generated closed patches gives a consistent plan`` () =
    let closedPatches =
        patchOf "p" 3
        |> Gen.filter (fun patch ->
            Patch.inputCount patch = 0 && Patch.outputCount patch >= 1 && Patch.outputCount patch <= 2)

    Prop.forAll (Arb.fromGen closedPatches) (fun patch ->
        let reaches =
            Patch.nodes patch
            |> List.choose (fun each ->
                match each.Prim.IsModulatedDelay, delaySamplesOf each.Prim with
                | true, _ -> Some(2, 10)
                | false, Some samples -> Some(samples, samples)
                | false, None -> None)

        match compiled patch with
        | Error _ -> false
        | Ok plan ->
            List.length (Plan.steps plan) = List.length (Patch.nodes patch)
            && Plan.steps plan |> List.collect slotsNamed |> List.forall (fun slot -> slot >= 0 && slot < Plan.slotCount plan)
            && Plan.outputs plan |> List.forall (fun slot -> slot < Plan.slotCount plan)
            && Plan.innerBlockCap plan = List.fold min 128 (List.map fst reaches)
            && Plan.rings plan = List.map snd reaches)
