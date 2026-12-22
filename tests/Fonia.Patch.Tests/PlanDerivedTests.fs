module Fonia.Patch.Tests.PlanDerivedTests

open Xunit
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// A segment that moves in a straight line.
/// </summary>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="first">The value at the start.</param>
/// <param name="last">The value at the end.</param>
/// <returns>The segment.</returns>
let private straight startSample endSample first last =
    { EnvelopeSegment.StartSample = startSample
      EndSample = endSample
      Movement = Movement.Straight(real64 first, real64 last) }

/// <summary>
/// A segment in seconds that moves in a straight line.
/// </summary>
/// <param name="startSample">The clock in samples where it starts.</param>
/// <param name="endSample">The clock in samples where it ends.</param>
/// <param name="first">The value at the start.</param>
/// <param name="last">The value at the end.</param>
/// <returns>The segment.</returns>
let private timedStraight startSample endSample first last =
    { TimedSegment.StartTime = real64 (float startSample / 48000.0)
      EndTime = real64 (float endSample / 48000.0)
      Movement = Movement.Straight(real64 first, real64 last) }

/// <summary>
/// A patch with an envelope of two segments and one of one segment gives its segments, step by step.
/// </summary>
[<Fact>]
let ``the envelope steps give their segments in the order of the steps`` () =
    let two = [ straight 0L 10L 0.0 1.0; straight 10L 20L 1.0 0.0 ]
    let one = [ straight 0L 5L 1.0 1.0 ]
    let timedTwo = [ timedStraight 0L 10L 0.0 1.0; timedStraight 10L 20L 1.0 0.0 ]
    let timedOne = [ timedStraight 0L 5L 1.0 1.0 ]
    let patch = Operators.sequence (Operators.alongside (Patch.envelope timedTwo) (Patch.envelope timedOne)) Patch.multiply
    let plan = planOf (compiled patch)
    let found = Plan.envelopeSegments plan |> List.sortBy List.length
    same [ one; two ] found

/// <summary>
/// A patch with no envelope has none.
/// </summary>
[<Fact>]
let ``a patch without an envelope gives no segments`` () =
    same 0 (List.length (Plan.envelopeSegments (planOf (compiled (Patch.constant 1.0f)))))

/// <summary>
/// A delay's write names the slot of its source, and the rings are numbered in order.
/// </summary>
[<Fact>]
let ``each delay writes its source's slot into its ring`` () =
    let feedback =
        Operators.recursion
            (key "loop")
            (LoopThrough.Delay(real64 (5.0 / 48000.0)))
            (Operators.sequence (Operators.alongside (Patch.gain 0.5f) Patch.wire) Patch.add)

    let plan = planOf (compiled (Operators.sequence (Patch.constant 1.0f) feedback))

    let sources =
        Plan.steps plan
        |> List.choose (fun step ->
            match step with
            | Step.Delay(ring, _, source, _) -> Some { DelayWrite.Ring = ring; Source = source; Path = OnFeedbackPath }
            | Step.Constant _
            | Step.Ramp _
            | Step.Noise _
            | Step.SampleSource _
            | Step.ParameterPort _
            | Step.Flow _
            | Step.Envelope _
            | Step.Gain _
            | Step.RampedGain _
            | Step.Multiply _
            | Step.Add _
            | Step.AmplitudeModulate _
            | Step.Sine _
            | Step.Operator _
            | Step.Saw _
            | Step.Pulse _
            | Step.Triangle _
            | Step.AdditiveWave _
            | Step.DrivenSine _
            | Step.DrivenOperator _
            | Step.DrivenSaw _
            | Step.DrivenPulse _
            | Step.DrivenTriangle _
            | Step.DrivenAdditiveWave _
            | Step.Bank _
            | Step.ModulatedDelay _
            | Step.Biquad _
            | Step.OnePole _
            | Step.StateVariable _
            | Step.Shaper _
            | Step.Quantiser _
            | Step.Hold _
            | Step.StringLoop _
            | Step.BowedString _
            | Step.ModalBank _
            | Step.Pickup _
            | Step.DecoupledFollower _
            | Step.BranchingFollower _
            | Step.GainCurve _
            | Step.DecibelLevel _
            | Step.DecibelGain _ -> None)

    same sources (Plan.delayWrites plan)
    same 1 (List.length (Plan.delayWrites plan))

/// <summary>
/// Two delays are written in the order of their ring numbers.
/// </summary>
[<Fact>]
let ``two delays are written in the order of their ring numbers`` () =
    let patch =
        Operators.sequence
            (Operators.alongside
                (Operators.sequence (Patch.constant 1.0f) (Patch.delay (key "a") (4.0 / 48000.0)))
                (Operators.sequence (Patch.constant 2.0f) (Patch.delay (key "b") (9.0 / 48000.0))))
            Patch.add

    let writes = Plan.delayWrites (planOf (compiled patch))
    same [ 0; 1 ] (writes |> List.map (fun each -> each.Ring))

/// <summary>
/// The length of each delay of a plan beside the path its write is on, in ascending order of the length.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>One pair for each delay line: its length in samples and its path.</returns>
let private pathsByLength plan =
    List.zip (Plan.rings plan) (Plan.delayWrites plan |> List.map (fun each -> each.Path))
    |> List.sortBy fst

/// <summary>
/// A feedback loop with a gain, summed with its source.
/// </summary>
/// <param name="name">The name that keys the delay.</param>
/// <param name="samples">The delay.</param>
/// <returns>The patch of one input and one output.</returns>
let private loopOf name samples =
    Operators.recursion
        (key name)
        (LoopThrough.Delay(real64 (float samples / 48000.0)))
        (Operators.sequence (Operators.alongside (Patch.gain 0.5f) Patch.wire) Patch.add)

/// <summary>
/// A delay inside a loop is on a feedback path.
/// </summary>
[<Fact>]
let ``a delay inside a loop is on a feedback path`` () =
    let plan = planOf (compiled (Operators.sequence (Patch.constant 1.0f) (loopOf "loop" 5)))
    same [ 5, OnFeedbackPath ] (pathsByLength plan)

/// <summary>
/// A delay whose output reaches nothing that returns to its source is off every feedback path.
/// </summary>
[<Fact>]
let ``a delay that feeds forward is off every feedback path`` () =
    let patch = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.delay (key "f") (7.0 / 48000.0))
    same [ 7, OffFeedbackPath ] (pathsByLength (planOf (compiled patch)))

/// <summary>
/// A patch with a loop and a feed-forward delay side by side has one of each.
/// </summary>
[<Fact>]
let ``a loop and a feed-forward delay in one patch are told apart`` () =
    let looped = Operators.sequence (Patch.constant 1.0f) (loopOf "loop" 5)
    let forward = Operators.sequence (Patch.sine (key "s") (steady 440.0)) (Patch.delay (key "f") (7.0 / 48000.0))
    let plan = planOf (compiled (Operators.sequence (Operators.alongside looped forward) Patch.add))
    same [ 5, OnFeedbackPath; 7, OffFeedbackPath ] (pathsByLength plan)

/// <summary>
/// A feed-forward delay in the body of a loop is off the feedback path when its own source does not depend on its output.
/// </summary>
[<Fact>]
let ``a feed-forward delay inside the body of a loop is off the feedback path`` () =
    let tapped = Operators.sequence (Patch.sine (key "s") (steady 300.0)) (Patch.delay (key "ff") (9.0 / 48000.0))

    let body = Operators.sequence (Operators.alongside (Patch.gain 0.5f) tapped) Patch.add
    let plan = planOf (compiled (Operators.recursion (key "loop") (LoopThrough.Delay(real64 (5.0 / 48000.0))) body))
    same [ 5, OnFeedbackPath; 9, OffFeedbackPath ] (pathsByLength plan)

/// <summary>
/// Two delays on one loop are both on a feedback path.
/// </summary>
[<Fact>]
let ``two delays on one loop are both on a feedback path`` () =
    let body = Operators.sequence (Patch.delay (key "inner") (4.0 / 48000.0)) (Patch.gain 0.5f)
    let plan = planOf (compiled (Operators.recursion (key "loop") (LoopThrough.Delay(real64 (5.0 / 48000.0))) body))
    same [ 4, OnFeedbackPath; 5, OnFeedbackPath ] (pathsByLength plan)

/// <summary>
/// A delay that reads a loop's output but whose own output returns to nothing is off every feedback path.
/// </summary>
[<Fact>]
let ``a delay after a loop is off the feedback path`` () =
    let looped = Operators.sequence (Patch.constant 1.0f) (loopOf "loop" 5)
    let plan = planOf (compiled (Operators.sequence looped (Patch.delay (key "tap") (11.0 / 48000.0))))
    same [ 5, OnFeedbackPath; 11, OffFeedbackPath ] (pathsByLength plan)

/// <summary>
/// A delay that reads itself is on a feedback path.
/// </summary>
[<Fact>]
let ``a delay that reads its own output is on a feedback path`` () =
    let plan = planOf (compiled (Operators.recursion (key "self") (LoopThrough.Delay(real64 (6.0 / 48000.0))) Patch.wire))
    same [ 6, OnFeedbackPath ] (pathsByLength plan)

/// <summary>
/// A delay before a loop, whose output feeds the loop but is not fed by it, is off the feedback path.
/// </summary>
[<Fact>]
let ``a delay that feeds a loop without being fed by it is off the feedback path`` () =
    let source = Operators.sequence (Patch.constant 1.0f) (Patch.delay (key "before") (3.0 / 48000.0))
    let plan = planOf (compiled (Operators.sequence source (loopOf "loop" 5)))
    same [ 3, OffFeedbackPath; 5, OnFeedbackPath ] (pathsByLength plan)
