namespace Fonia

open Fonia.Kernels

/// <summary>
/// Why a sound cannot be pitched.
/// </summary>
type PitchFault = NotPitchable

/// <summary>
/// A sound whose pitch is steered by one port, and the port.
/// </summary>
type Steerable =
    {
        /// The sound, whose oscillator takes its frequency from the port.
        SteeredSound: Sound
        /// The port, whose default is the frequency the sound had.
        SteeredPort: Port<Hz>
    }

module Pitching =

    /// <summary>
    /// The factor a frequency is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's own kernel.</returns>
    let ratio cents =
        float (PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// Makes a sound steerable by one pitch port.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound whose oscillator reads its frequency from a port, or that it has no oscillator.</returns>
    let steerable sound =
        match Sound.origin sound with
        | Origin.Oscillator(waveform, Source.Held frequency) ->
            let pitchPort = { Port.pitch with Default = frequency }

            let rebuilt =
                Sound.starting (Origin.Oscillator(waveform, Source.Driven pitchPort))
                |> fun started -> Sound.stages sound |> List.fold (fun current stage -> Sound.followedBy stage current) started

            Ok { SteeredSound = rebuilt; SteeredPort = pitchPort }
        | Origin.Oscillator(_, Source.Driven port) -> Ok { SteeredSound = sound; SteeredPort = port }
        | Origin.Lifted _
        | Origin.Lasting _ -> Error NotPitchable

    /// <summary>
    /// The start argument that raises a steerable sound by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <param name="steerable">The sound and its port.</param>
    /// <returns>The name of the port and the frequency to start with.</returns>
    let argument cents steerable =
        steerable.SteeredPort.Name, float steerable.SteeredPort.Default * ratio cents
