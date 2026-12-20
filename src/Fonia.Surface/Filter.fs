namespace Fonia

module Filter =

    /// <summary>
    /// A low-pass filter whose cut-off is a port.
    /// </summary>
    /// <param name="cutoff">The port, in hertz.</param>
    /// <param name="quality">The quality, which must be positive and finite.</param>
    /// <param name="sound">The sound filtered.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    /// </code>
    /// </example>
    let lowPass cutoff quality sound =
        Sound.followedBy (Stage.LowPassed(Source.Driven cutoff, quality)) sound

    /// <summary>
    /// A low-pass filter at a fixed cut-off.
    /// </summary>
    /// <param name="cutoff">The cut-off.</param>
    /// <param name="quality">The quality, which must be positive and finite.</param>
    /// <param name="sound">The sound filtered.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Filter.lowPassAt 1600.0&lt;Hz&gt; (Q 0.7)
    /// </code>
    /// </example>
    let lowPassAt cutoff quality sound =
        Sound.followedBy (Stage.LowPassed(Source.Held cutoff, quality)) sound
