namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module Filter =

    /// <summary>
    /// Appends a biquad of a kind built from a cut-off after a patch.
    /// </summary>
    /// <param name="cutOff">The cut-off.</param>
    /// <param name="makeKind">The kind given the cut-off in plain hertz.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let private stage cutOff makeKind patch =
        Operators.sequence
            patch
            (Patch.biquad (NodeKey.named "biquad") (makeKind (cutOff / 1.0<hertz>)))

    /// <summary>
    /// Appends a low-pass biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The cut-off.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let lowPass cutOff quality patch =
        stage cutOff (fun frequency -> Lowpass(frequency, quality)) patch

    /// <summary>
    /// Appends a high-pass biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The cut-off.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let highPass cutOff quality patch =
        stage cutOff (fun frequency -> Highpass(frequency, quality)) patch

    /// <summary>
    /// Appends a band-pass biquad of constant skirt gain after a patch.
    /// </summary>
    /// <param name="cutOff">The centre.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let bandPassSkirt cutOff quality patch =
        stage cutOff (fun frequency -> BandpassSkirt(frequency, quality)) patch

    /// <summary>
    /// Appends a band-pass biquad of constant peak gain after a patch.
    /// </summary>
    /// <param name="cutOff">The centre.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let bandPassPeak cutOff quality patch =
        stage cutOff (fun frequency -> BandpassPeak(frequency, quality)) patch

    /// <summary>
    /// Appends a notch biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The centre.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let notch cutOff quality patch =
        stage cutOff (fun frequency -> Notch(frequency, quality)) patch

    /// <summary>
    /// Appends an all-pass biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The centre.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let allPass cutOff quality patch =
        stage cutOff (fun frequency -> Allpass(frequency, quality)) patch

    /// <summary>
    /// Appends a peaking biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The centre.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="gainDecibels">The gain at the centre in decibels.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let peaking cutOff quality gainDecibels patch =
        stage cutOff (fun frequency -> Peaking(frequency, quality, gainDecibels)) patch

    /// <summary>
    /// Appends a low shelf biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The corner.</param>
    /// <param name="gainDecibels">The gain below the corner in decibels.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let lowShelf cutOff gainDecibels patch =
        stage cutOff (fun frequency -> Lowshelf(frequency, gainDecibels)) patch

    /// <summary>
    /// Appends a high shelf biquad after a patch.
    /// </summary>
    /// <param name="cutOff">The corner.</param>
    /// <param name="gainDecibels">The gain above the corner in decibels.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let highShelf cutOff gainDecibels patch =
        stage cutOff (fun frequency -> Highshelf(frequency, gainDecibels)) patch
