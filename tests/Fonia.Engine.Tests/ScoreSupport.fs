module Fonia.Engine.Tests.ScoreSupport

open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth

/// <summary>
/// A sample from a plain number.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The sample.</returns>
let samples count = int64 count * 1L<sample>

/// <summary>
/// The key of a definition as a test writes it by hand.
/// </summary>
/// <param name="id">The identity.</param>
/// <param name="version">The version.</param>
/// <returns>The key.</returns>
let keyOf id version =
    { DefinitionKey.Id = DefinitionId(int64 id)
      Version = version }

/// <summary>
/// The level port as the tests write it; when a port's role or maker changes this and the next are the places that change.
/// </summary>
/// <param name="defaultValue">The default as a plain number.</param>
/// <returns>The patch of the port.</returns>
let levelPort defaultValue = Synth.parameter "level" Level defaultValue

/// <summary>
/// The pitch port as the tests write it, a frequency in hertz.
/// </summary>
/// <param name="defaultValue">The default in hertz as a plain number.</param>
/// <returns>The patch of the port.</returns>
let pitchPort defaultValue = Synth.parameter "pitch" Frequency defaultValue

/// <summary>
/// What a plan lists for a port.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="role">The role.</param>
/// <param name="defaultValue">The default.</param>
/// <returns>The port's specification.</returns>
let portSpec name role defaultValue =
    { PortName = name
      PortRole = role
      PortDefault = defaultValue }

/// <summary>
/// A sound with a level port and a pitch port that the sound does not yet follow (a driven pitch is P5.S10).
/// </summary>
/// <returns>The patch.</returns>
let toneLike () =
    Synth.sine (Synth.hertz 440.0)
    |> Synth.envelope [ Synth.straight 0.0 (float 240 / 48000.0) 0.0 1.0 ]
    |> Synth.ringModulate (levelPort 1.0)
    |> Synth.mix (pitchPort 440.0 |> Synth.gain 0.0)

/// <summary>
/// A sound with a level port and a delay, which the second definition of a test uses.
/// </summary>
/// <returns>The patch.</returns>
let quietTone () = Synth.sine (Synth.hertz 880.0) |> Synth.ringModulate (levelPort 1.0)

/// <summary>
/// A patch with four faults: three parameters out of range and a segment that runs backwards.
/// </summary>
/// <returns>The patch.</returns>
let faultyPatch () =
    Synth.sine (Synth.hertz 1.0e9)
    |> Synth.gain nan
    |> Synth.envelope [ Synth.straight (float 100 / 48000.0) (float 50 / 48000.0) 1.0 0.0 ]
    |> Synth.mix (Synth.saw (Synth.hertz nan))

/// <summary>
/// What the engine's definitions hold for a patch compiled by hand.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="patch">The patch.</param>
/// <returns>The plan, which must compile.</returns>
let planOf rate patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = rate
          LengthSamples = 0L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun _ -> []) |> Result.bind Compile.compile with
    | Ok plan -> plan
    | Error faults -> failwith $"the patch of the test did not compile: %A{faults}"

/// <summary>
/// The seconds a number of samples last at 48000 hertz, as a test writes a duration it knows in samples.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The duration in seconds.</returns>
let secondsAt48000 count = float count / 48000.0

/// <summary>
/// A sample rate from a number of hertz a test knows to be allowed.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The sample rate.</returns>
let rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error fault -> failwith $"the rate was refused: %A{fault}"

/// <summary>
/// A written list scheduled at 48000 hertz, for a test that holds only moments on the clock or moments that are allowed.
/// </summary>
/// <param name="timed">The events in the order written.</param>
/// <returns>The scheduled events.</returns>
let scheduled timed =
    match Score.schedule (rateOf 48000) timed with
    | Ok found -> found
    | Error refusals -> failwith $"a moment was refused: %A{refusals}"
