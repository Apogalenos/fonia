namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module Distortion =

    /// <summary>
    /// Appends a waveshaper of a curve after a patch: a soft curve or the hard clip.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let shape curve patch =
        Operators.sequence patch (Patch.shaper curve)

    /// <summary>
    /// Appends a bit crusher after a patch: the quantiser, then the hold.
    /// </summary>
    /// <param name="bits">The bit depth, from one to twenty-four.</param>
    /// <param name="period">The seconds each value is held, at least one sample at the render's rate.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let bitCrush bits period patch =
        Operators.sequence
            patch
            (Operators.sequence (Patch.quantiser bits) (Patch.hold (NodeKey.named "hold") period))
