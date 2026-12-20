namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module Tremolo =

    /// <summary>
    /// Appends a tremolo after a patch: an amplitude modulation by a sine, then a constant gain.
    /// </summary>
    /// <param name="depth">The depth, from nothing to one.</param>
    /// <param name="frequency">The frequency of the modulating sine.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let tremolo depth frequency patch =
        let sine =
            Patch.sine (NodeKey.named "tremolo") (Tuning.Steady(Real64.ofNumber (frequency / 1.0<hertz>)))

        let modulated =
            Operators.sequence
                (Operators.alongside patch sine)
                (Patch.amplitudeModulate (float32 (depth / (2.0 - depth))))

        Operators.sequence modulated (Patch.gain (float32 (1.0 - depth / 2.0)))
