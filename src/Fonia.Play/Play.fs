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
    /// Provisional name. The output plays on the device's own channels where it has a standard layout, and on headphones only when the program states them with `openOutputWith Headphones`; a device of a count with no standard layout falls back to the one-channel output. A sound fired is heard about eighty milliseconds later: fifty milliseconds of sound are handed to the system ahead of time, so that the sound goes on while the program is held up for a moment, and the rest is the ring and the system's own buffers; `OutputSettings` states both. The output has 32 voices. With the environment variable FONIA_DEVICE set to simulated: and a rate, nothing is heard.
    /// </remarks>
    /// <example>
    /// <code>
    /// let output = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    /// </code>
    /// </example>
    let openOutput () =
        match Firing.openPlacedWith OutputSettings.standard None (Backends.placedForThisSystem ()) with
        | Error(NoStandardLayout _) -> Firing.openWith OutputSettings.standard (Backends.forThisSystem 1.0f)
        | Ok output -> Ok output
        | Error fault -> Error fault

    /// <summary>
    /// Opens the default output device of the running system once in a stated layout and keeps it open, so that sounds can be placed and fired onto it, overlapping, from any thread.
    /// </summary>
    /// <param name="layout">The layout the program states: the device's own channels, or headphones.</param>
    /// <returns>The output, or why no device was opened.</returns>
    /// <example>
    /// <code>
    /// let output = Audio.openOutputWith Headphones |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    /// </code>
    /// </example>
    let openOutputWith layout =
        Firing.openPlacedWith OutputSettings.standard (Some layout) (Backends.placedForThisSystem ())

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
    /// Fires a sound onto an output at a stated point, without waiting for it to be heard.
    /// </summary>
    /// <param name="place">The point.</param>
    /// <param name="output">The output.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit when the sound was handed to the output, or why not.</returns>
    /// <example>
    /// <code>
    /// let fired = SystemSound.tap |> Audio.fireAt place output
    /// </code>
    /// </example>
    let fireAt place output sound = Firing.firePlaced place sound output

    /// <summary>
    /// Fires a sound onto an output placed where a control is and pitched by its size, without waiting for it to be heard.
    /// </summary>
    /// <param name="control">The control in its window.</param>
    /// <param name="output">The output.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit when the sound was handed to the output, or why not.</returns>
    /// <remarks>A sound with no oscillator to pitch keeps its own pitch and is placed all the same.</remarks>
    /// <example>
    /// <code>
    /// let fired = SystemSound.tap |> Audio.fireFrom control output
    /// </code>
    /// </example>
    let fireFrom control output sound = Firing.fireFrom control sound output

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
