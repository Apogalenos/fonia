namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module StateVariable =

    /// <summary>
    /// Appends a state-variable filter whose cut-off is the output of a patch after a patch.
    /// </summary>
    /// <param name="output">The response written.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="cutOff">The patch of no input and one output that gives the cut-off of each sample in hertz.</param>
    /// <param name="patch">The patch filtered.</param>
    /// <returns>The patch.</returns>
    let private stage output quality cutOff patch =
        Operators.sequence
            (Operators.alongside patch cutOff)
            (Patch.stateVariableFilter (NodeKey.named "state-variable") output quality)

    /// <summary>
    /// Appends a low-pass state-variable filter at a fixed cut-off after a patch.
    /// </summary>
    /// <param name="cutOff">The cut-off in hertz, below 0.45 of the rate of the render it is compiled for.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let lowPass cutOff quality patch =
        stage LowPassOutput quality (Patch.constant (float32 (cutOff / 1.0<hertz>))) patch

    /// <summary>
    /// Appends a band-pass state-variable filter at a fixed cut-off after a patch.
    /// </summary>
    /// <param name="cutOff">The centre in hertz, below 0.45 of the rate of the render it is compiled for.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let bandPass cutOff quality patch =
        stage BandPassOutput quality (Patch.constant (float32 (cutOff / 1.0<hertz>))) patch

    /// <summary>
    /// Appends a high-pass state-variable filter at a fixed cut-off after a patch.
    /// </summary>
    /// <param name="cutOff">The cut-off in hertz, below 0.45 of the rate of the render it is compiled for.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let highPass cutOff quality patch =
        stage HighPassOutput quality (Patch.constant (float32 (cutOff / 1.0<hertz>))) patch

    /// <summary>
    /// Appends a low-pass state-variable filter whose cut-off is given by another patch of hertz after a patch.
    /// </summary>
    /// <param name="cutOffHertz">The patch of no input and one output that gives the cut-off of each sample in hertz.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let sweptLowPass cutOffHertz quality patch = stage LowPassOutput quality cutOffHertz patch

    /// <summary>
    /// Appends a band-pass state-variable filter whose cut-off is given by another patch of hertz after a patch.
    /// </summary>
    /// <param name="cutOffHertz">The patch of no input and one output that gives the cut-off of each sample in hertz.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let sweptBandPass cutOffHertz quality patch = stage BandPassOutput quality cutOffHertz patch

    /// <summary>
    /// Appends a high-pass state-variable filter whose cut-off is given by another patch of hertz after a patch.
    /// </summary>
    /// <param name="cutOffHertz">The patch of no input and one output that gives the cut-off of each sample in hertz.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let sweptHighPass cutOffHertz quality patch = stage HighPassOutput quality cutOffHertz patch
