namespace Fonia

module Score =

    /// <summary>
    /// Plays a phrase on the default output device of the running system, and returns when it has been played and the device closed.
    /// </summary>
    /// <param name="song">The phrase, which has one tempo.</param>
    /// <returns>Unit, or why it was not played: no device, a phrase that does not compile, a device that stalled.</returns>
    /// <remarks>
    /// The phrase is compiled for the rate the device grants. On a system with no backend it is the fault NoBackendForThisSystem. With the environment variable FONIA_DEVICE set to simulated:48000: and a rate in hertz, such as simulated:48000 nothing is heard.
    /// </remarks>
    /// <example>
    /// <code>
    /// let played = Phrase.note (Synth.saw Port.pitch) A4 1.0&lt;beat&gt; |> Phrase.tempo 120.0&lt;bpm&gt; |> Score.play
    /// </code>
    /// </example>
    let play song = Playing.score (Backends.forThisSystem 1.0f) PlaySettings.standard song

module Audio =

    /// <summary>
    /// Plays a sound on the default output device of the running system for two seconds, held and then released, and returns when it has been played and the device closed.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit, or why it was not played.</returns>
    /// <remarks>
    /// The two seconds are the default of `PlaySettings.standard`: the surface does not say how long a sound with no length is held.
    /// </remarks>
    /// <example>
    /// <code>
    /// let played = Synth.sawNote A4 |> Audio.play
    /// </code>
    /// </example>
    let play sound = Playing.sound (Backends.forThisSystem 1.0f) PlaySettings.standard sound
    /// <summary>
    /// Opens the default output device of the running system once and keeps it open, so that sounds can be fired onto it, overlapping, from any thread.
    /// </summary>
    /// <returns>The output, or why no device was opened.</returns>
    /// <remarks>
    /// Provisional name. The ring is small (1024 frames, 21 milliseconds at 48 000 hertz) and the output has 32 voices. With the environment variable FONIA_DEVICE set to simulated: and a rate, nothing is heard.
    /// </remarks>
    /// <example>
    /// <code>
    /// let output = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    /// </code>
    /// </example>
    let openOutput () =
        Firing.openWith OutputSettings.standard (Backends.forThisSystem 1.0f)

    /// <summary>
    /// Makes a sound ready on an output, so that the first time it is fired nothing is compiled.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit, also for a sound that was ready already, or why not.</returns>
    /// <example>
    /// <code>
    /// let ready = SystemSound.tap |> Audio.prepare output
    /// </code>
    /// </example>
    let prepare output sound = Firing.prepare sound output

    /// <summary>
    /// Fires a sound onto an output without waiting for it to be heard; several sounds overlap.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit when the sound was handed to the output, or why not.</returns>
    /// <example>
    /// <code>
    /// let fired = SystemSound.tap |> Audio.fire output
    /// </code>
    /// </example>
    let fire output sound = Firing.fire sound output

    /// <summary>
    /// Closes an output and releases its device.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>Unit, or why the player did not stop.</returns>
    /// <example>
    /// <code>
    /// let closed = output |> Audio.closeOutput
    /// </code>
    /// </example>
    let closeOutput output =
        Firing.close output |> Result.map ignore
