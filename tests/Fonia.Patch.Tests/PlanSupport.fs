module Fonia.Patch.Tests.PlanSupport

open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Xunit.Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A sample rate that must be valid.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// A line from one clock and value to another.
/// </summary>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The line.</returns>
let inline lineBetween startSample startValue endSample endValue =
    { Line.StartTime = real64 (float startSample / 48000.0)
      StartValue = real64 startValue
      EndTime = real64 (float endSample / 48000.0)
      EndValue = real64 endValue }

/// <summary>
/// The draft of a render specification at 48000 hertz for 1000 samples, with the default budgets.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The draft.</returns>
let draftFor patch =
    { RenderDraft.Patch = patch
      RateHertz = 48000
      LengthSamples = 1000L
      Moves = []
      Budgets = Budgets.defaults
      EngineVersion = RenderSpecification.engineVersion }

/// <summary>
/// A render specification that must be valid.
/// </summary>
/// <param name="draft">The draft.</param>
/// <returns>The specification.</returns>
let specificationOf draft =
    match RenderSpecification.create draft with
    | Ok specification -> specification
    | Error errors -> failwith $"a specification of the test is refused: %A{errors}"

/// <summary>
/// Compiles a patch at 48000 hertz with the default budgets and no moves.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The result of compile.</returns>
let compiled patch = Compile.compile (specificationOf (draftFor patch))

/// <summary>
/// The faults of compiling a patch, which the test expects to be refused.
/// </summary>
/// <param name="outcome">The result of compile.</param>
/// <returns>The faults; the test fails when the patch compiled.</returns>
let faultsOf outcome =
    match outcome with
    | Ok plan -> failwith $"compile accepted a patch that must be refused: %A{Plan.steps plan}"
    | Error faults -> faults

/// <summary>
/// The plan of a result of compile, which the test expects to have passed.
/// </summary>
/// <param name="outcome">The result of compile.</param>
/// <returns>The plan; the test fails when compile refused the patch.</returns>
let planOf outcome =
    match outcome with
    | Ok plan -> plan
    | Error faults -> failwith $"compile refused a patch that must pass: %A{faults}"

/// <summary>
/// The name of a primitive's kind.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>A lower-case name, one for each case.</returns>
let kindOf prim =
    match prim with
    | Prim.Input _ -> "input"
    | Prim.Constant _ -> "constant"
    | Prim.Ramp _ -> "ramp"
    | Prim.Noise _ -> "noise"
    | Prim.SampleSource _ -> "sample-source"
    | Prim.Envelope _ -> "envelope"
    | Prim.Gain _ -> "gain"
    | Prim.RampedGain _ -> "ramped-gain"
    | Prim.Multiply -> "multiply"
    | Prim.Add -> "add"
    | Prim.AmplitudeModulate _ -> "amplitude-modulate"
    | Prim.Sine _ -> "sine"
    | Prim.Operator _ -> "operator"
    | Prim.Saw _ -> "saw"
    | Prim.Pulse _ -> "pulse"
    | Prim.Triangle _ -> "triangle"
    | Prim.AdditiveWave _ -> "additive-wave"
    | Prim.Bank _ -> "bank"
    | Prim.Delay _ -> "delay"
    | Prim.ModulatedDelay _ -> "modulated-delay"
    | Prim.Biquad _ -> "biquad"
    | Prim.OnePole _ -> "one-pole"
    | Prim.StateVariableFilter _ -> "state-variable"
    | Prim.Shaper _ -> "shaper"
    | Prim.Quantiser _ -> "quantiser"
    | Prim.Hold _ -> "hold"
    | Prim.StringLoop _ -> "string"
    | Prim.ShapedString _ -> "shaped-string"
    | Prim.BowedString _ -> "bowed-string"
    | Prim.ModalBank _ -> "modal-bank"
    | Prim.Pickup _ -> "pickup"
    | Prim.LevelFollower _ -> "level-follower"
    | Prim.GainCurve _ -> "gain-curve"
    | Prim.DecibelLevel -> "decibel-level"
    | Prim.DecibelGain -> "decibel-gain"
    | Prim.ParameterPort _ -> "parameter-port"
    | Prim.Flow _ -> "flow"

/// <summary>
/// The index of the one node of a kind in a patch.
/// </summary>
/// <param name="kind">The name of the kind.</param>
/// <param name="patch">The patch.</param>
/// <returns>The index of the first node of that kind.</returns>
let indexOfKind kind patch =
    Patch.nodes patch |> List.findIndex (fun each -> kindOf each.Prim = kind)

/// <summary>
/// The samples of a delay primitive.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>The length for a delay, none for any other primitive.</returns>
let delaySamplesOf prim =
    match prim with
    | Prim.Delay(_, Real64.Real64 seconds) ->
        match Duration.samples (rateOf 48000) seconds with
        | Ok samples -> Some(int (samples / 1L<sample>))
        | Error _ -> None
    | Prim.Input _
    | Prim.ParameterPort _
    | Prim.Flow _
    | Prim.Constant _
    | Prim.Ramp _
    | Prim.Noise _
    | Prim.SampleSource _
    | Prim.Envelope _
    | Prim.Gain _
    | Prim.RampedGain _
    | Prim.Multiply
    | Prim.Add
    | Prim.AmplitudeModulate _
    | Prim.Sine _
    | Prim.Operator _
    | Prim.Saw _
    | Prim.Pulse _
    | Prim.Triangle _
    | Prim.AdditiveWave _
    | Prim.Bank _
    | Prim.ModulatedDelay _
    | Prim.Biquad _
    | Prim.OnePole _
    | Prim.StateVariableFilter _
    | Prim.Shaper _
    | Prim.Quantiser _
    | Prim.Hold _
    | Prim.StringLoop _
    | Prim.ShapedString _
    | Prim.BowedString _
    | Prim.ModalBank _
    | Prim.Pickup _
    | Prim.LevelFollower _
    | Prim.GainCurve _
    | Prim.DecibelLevel
    | Prim.DecibelGain -> None
