namespace Fonia.Patch

open Fonia.Kernels
open Fonia.Primitives

module Footprint =

    /// <summary>
    /// The cells of flat state a primitive owns (ADR-0013 rule 6).
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The initial value of each cell, in order: the phase of an oscillator, the phase of each partial of a bank, nothing for any other primitive.</returns>
    let initialCells prim =
        match prim with
        | Prim.Biquad _ -> List.replicate 4 Phase.zero
        | Prim.OnePole _ -> [ Phase.zero ]
        | Prim.StateVariableFilter _ -> List.replicate 2 Phase.zero
        | Prim.Hold _ -> List.replicate 2 Phase.zero
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _ -> []
        | Prim.ModalBank(_, modes) -> List.replicate (2 * List.length modes) Phase.zero
        | Prim.LevelFollower(_, FollowerForm.Decoupled, _, _) -> List.replicate 2 Phase.zero
        | Prim.LevelFollower(_, FollowerForm.Branching, _, _) -> [ Phase.zero ]
        | Prim.ModulatedDelay _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> []
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _ -> [ Phase.zero ]
        | Prim.Bank(_, partials) -> partials |> List.map (fun partial -> Phase.ofSteps partial.StartSteps)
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
        | Prim.Delay _ -> []

    /// <summary>
    /// The samples a primitive's string line holds, both rings of a bowed string together.
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The capacity of the line of a string, or zero for any other primitive and for a string whose setting `compile` refuses.</returns>
    let stringCapacity rate prim =
        match prim with
        | Prim.StringLoop(_, read, Real32.Real32 loss, Real32.Real32 decay, Real32.Real32 lowest) ->
            let (SampleRate.Hertz hertz) = rate

            match StringLoop.setting (float32 hertz) read loss decay lowest with
            | Ok(_, capacity) -> capacity
            | Error _ -> 0
        | Prim.ShapedString(_, read, Real32.Real32 loss, Real32.Real32 decay, Real32.Real32 lowest, Real32.Real32 drive) ->
            let (SampleRate.Hertz hertz) = rate

            match StringLoop.shapedSetting (float32 hertz) read loss decay lowest drive with
            | Ok(_, capacity) -> capacity
            | Error _ -> 0
        | Prim.BowedString(_,
                           read,
                           Real32.Real32 loss,
                           Real32.Real32 decay,
                           Real32.Real32 lowest,
                           Real32.Real32 place,
                           Real32.Real32 contrast,
                           Real32.Real32 slip) ->
            let (SampleRate.Hertz hertz) = rate

            match BowedString.setting (float32 hertz) read loss decay lowest place contrast slip with
            | Ok(_, capacity) -> 2 * capacity
            | Error _ -> 0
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
        | Prim.Delay _
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.ModalBank _
        | Prim.Pickup _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> 0

    /// <summary>
    /// The samples a primitive's pick-up line holds.
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The capacity of the line of a pick-up, or zero for any other primitive and for a pick-up whose setting `compile` refuses.</returns>
    let pickupCapacity rate prim =
        match prim with
        | Prim.Pickup(_, read, Real32.Real32 position, response, Real32.Real32 lowest) ->
            let (SampleRate.Hertz hertz) = rate

            match Pickup.setting (float32 hertz) read position response lowest with
            | Ok(_, capacity) -> capacity
            | Error _ -> 0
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
        | Prim.Delay _
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> 0

    /// <summary>
    /// The cells of state a primitive owns at a rate: its own cells, and for a string the samples of its line, the two words of its count of samples written, and its two last reads.
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The initial phase of each cell, in order.</returns>
    /// <remarks>
    /// A string's state is kept in the flat cells as single-precision patterns, as a biquad's is as double-precision ones, so that the state record, the way a call copies it and what it allocates are the same for every patch.
    /// </remarks>
    let stateCells rate prim =
        match stringCapacity rate prim, pickupCapacity rate prim with
        | 0, 0 -> initialCells prim
        | capacity, 0 -> List.replicate (capacity + 4) Phase.zero
        | _, capacity -> List.replicate (capacity + 3) Phase.zero

    /// <summary>
    /// The longest inner block a primitive allows: the samples it reads from its own ring that are older than the block.
    /// </summary>
    /// <param name="rate">The sample rate the times are converted at.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The length of a delay, the whole part of the least delay of a modulated delay, zero for every other primitive and for a time that cannot be converted.</returns>
    let blockLimit rate prim =
        match prim with
        | Prim.Delay(_, seconds) ->
            match Times.count rate seconds with
            | Ok samples -> samples
            | Error _ -> 0
        | Prim.ModulatedDelay(_, least, greatest) ->
            match Times.range rate least greatest with
            | Ok(first, second) ->
                match DelayRange.create first second with
                | Ok range -> DelayRange.longestBlock range
                | Error _ -> 0
            | Error _ -> 0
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
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> 0

    /// <summary>
    /// The samples of delay a primitive holds in its ring.
    /// </summary>
    /// <param name="rate">The sample rate the times are converted at.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The length of a delay, zero for every other primitive and for a time that cannot be converted.</returns>
    let delaySamples rate prim =
        match prim with
        | Prim.ModulatedDelay(_, least, greatest) ->
            match Times.range rate least greatest with
            | Ok(first, second) ->
                match DelayRange.create first second with
                | Ok range -> DelayRange.ringCapacity range
                | Error _ -> 0
            | Error _ -> 0
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> 0
        | Prim.Delay(_, seconds) ->
            match Times.count rate seconds with
            | Ok samples -> samples
            | Error _ -> 0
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
        | Prim.Bank _ -> 0
