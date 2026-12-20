namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// What a compressor or a limiter needs besides its ratio.
/// </summary>
type LevelSettings =
    {
        /// The threshold in decibels, narrowed once when the side chain is built.
        ThresholdDecibels: float
        /// The width of the soft knee in decibels.
        KneeDecibels: float
        /// The attack time in seconds.
        AttackSeconds: float
        /// The release time in seconds.
        ReleaseSeconds: float
        /// The form of the level detector.
        Detector: FollowerForm
    }

module Dynamics =

    /// <summary>
    /// Builds the side chain that turns a level into the gain of its reduction.
    /// </summary>
    /// <param name="ratio">The ratio, or a limiter.</param>
    /// <param name="settings">The threshold, knee, attack, release and detector.</param>
    /// <returns>The patch with one input and one output, the gain.</returns>
    let private sideChain ratio settings =
        [ Patch.decibelLevel
          Patch.gainCurve (float32 settings.ThresholdDecibels) ratio (float32 settings.KneeDecibels)
          Patch.levelFollower
              (NodeKey.named "follower")
              settings.Detector
              (float32 settings.AttackSeconds)
              (float32 settings.ReleaseSeconds)
          Patch.decibelGain ]
        |> List.reduce Operators.sequence

    /// <summary>
    /// Appends a compressor of a given ratio setting after a patch.
    /// </summary>
    /// <param name="ratio">The ratio setting, or a limiter.</param>
    /// <param name="settings">The threshold, knee, attack, release and detector.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let private compressed ratio settings patch =
        let branches =
            Operators.split Patch.wire (Operators.alongside Patch.wire (sideChain ratio settings))

        Operators.sequence patch (Operators.sequence branches Patch.multiply)

    /// <summary>
    /// Appends the gain a compressor applies, as a signal, after a patch.
    /// </summary>
    /// <param name="ratio">The ratio, or a limiter.</param>
    /// <param name="settings">The threshold, knee, attack, release and detector.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let gainComputer ratio settings patch =
        Operators.sequence patch (sideChain ratio settings)

    /// <summary>
    /// Appends a compressor after a patch.
    /// </summary>
    /// <param name="ratio">The ratio as a plain number, narrowed once.</param>
    /// <param name="settings">The threshold, knee, attack, release and detector.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let compress ratio settings patch =
        compressed (RatioSetting.finite (float32 (ratio * 1.0))) settings patch

    /// <summary>
    /// Appends a limiter after a patch.
    /// </summary>
    /// <param name="settings">The threshold, knee, attack, release and detector.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let limit settings patch =
        compressed RatioSetting.Limiting settings patch
