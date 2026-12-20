namespace Fonia.Effects

open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// One all-pass of the reverberation.
/// </summary>
type AllPassStage =
    {
        /// The delay in seconds.
        StageDelay: float
        /// The gain.
        StageGain: float
    }

/// <summary>
/// What a Schroeder reverberation is made of.
/// </summary>
type ReverbSettings =
    {
        /// The delays of the parallel combs in seconds.
        CombDelays: float list
        /// The all-passes in sequence.
        AllPassStages: AllPassStage list
        /// The time the tail takes to fall by sixty decibels, in seconds.
        DecayLength: float
    }

module Reverberation =

    let storedSettings =
        { CombDelays = [ 1426.0 / 48000.0; 1781.0 / 48000.0; 1973.0 / 48000.0; 2098.0 / 48000.0 ]
          AllPassStages =
            [ { StageDelay = 240.0 / 48000.0
                StageGain = 0.7 }
              { StageDelay = 82.0 / 48000.0
                StageGain = 0.7 } ]
          DecayLength = 96000.0 / 48000.0 }

    /// <summary>
    /// The stored delays of the reverberation with a decay length of the caller's choosing.
    /// </summary>
    /// <param name="decay">The time the tail takes to fall by sixty decibels, in seconds.</param>
    /// <returns>The settings with the four comb delays and the two all-passes of `storedSettings`, which are the seconds of the counts of samples that were stored at 48000 hertz.</returns>
    let settingsOfDecay decay =
        { storedSettings with DecayLength = decay }

    /// <summary>
    /// The gain of a comb whose echoes fall by sixty decibels in the decay length.
    /// </summary>
    /// <param name="decay">The decay length in seconds.</param>
    /// <param name="delay">The comb's delay in seconds.</param>
    /// <returns>Ten to the power of minus three times the delay over the decay length, from the engine's power-of-two kernel.</returns>
    /// <remarks>
    /// The ratio of the two times does not depend on the rate, so the gain is made without one.
    /// </remarks>
    let combGain decay delay =
        let exponent = ((-3.0 * delay) / decay) * 3.321928094887362

        PowerOfTwo.number (float32 exponent)

    /// <summary>
    /// Appends a Schroeder reverberation after a patch: the combs side by side, their sum, then the all-passes in sequence.
    /// </summary>
    /// <param name="settings">The delays, the all-passes and the decay length.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let schroeder settings patch =
        let bank =
            settings.CombDelays
            |> List.map (fun delay -> Echo.echo delay (float (combGain settings.DecayLength delay)) Patch.wire)
            |> List.fold Operators.alongside Patch.empty

        let merged = Operators.merge (Operators.split Patch.wire bank) Patch.wire

        let tail =
            settings.AllPassStages
            |> List.map (fun stage -> Comb.allPass stage.StageDelay stage.StageGain Patch.wire)
            |> List.fold Operators.sequence Patch.wire

        Operators.sequence patch (Operators.sequence merged tail)
