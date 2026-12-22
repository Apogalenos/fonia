namespace Fonia

open Fonia.Music

module Synth =

    /// <summary>
    /// A saw oscillator whose pitch is a port.
    /// </summary>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch
    /// </code>
    /// </example>
    let saw pitch = Sound.starting (Origin.Oscillator(Waveform.Saw, Source.Driven pitch))

    /// <summary>
    /// A saw oscillator at a fixed frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sawAt 440.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let sawAt frequency = Sound.starting (Origin.Oscillator(Waveform.Saw, Source.Held frequency))

    /// <summary>
    /// A saw oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sawNote A4 |&gt; Audio.play
    /// </code>
    /// </example>
    let sawNote note = sawAt (Note.frequency Tuning.standard note)

    /// <summary>
    /// A sine oscillator whose pitch is a port.
    /// </summary>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sine Port.pitch
    /// </code>
    /// </example>
    let sine pitch = Sound.starting (Origin.Oscillator(Waveform.Sine, Source.Driven pitch))

    /// <summary>
    /// A sine oscillator at a fixed frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sineAt 440.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let sineAt frequency = Sound.starting (Origin.Oscillator(Waveform.Sine, Source.Held frequency))

    /// <summary>
    /// A sine oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sineNote A4 |&gt; Audio.play
    /// </code>
    /// </example>
    let sineNote note = sineAt (Note.frequency Tuning.standard note)

    /// <summary>
    /// A triangle oscillator whose pitch is a port.
    /// </summary>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.triangle Port.pitch
    /// </code>
    /// </example>
    let triangle pitch = Sound.starting (Origin.Oscillator(Waveform.Triangle, Source.Driven pitch))

    /// <summary>
    /// A triangle oscillator at a fixed frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.triangleAt 440.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let triangleAt frequency = Sound.starting (Origin.Oscillator(Waveform.Triangle, Source.Held frequency))

    /// <summary>
    /// A triangle oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.triangleNote A4 |&gt; Audio.play
    /// </code>
    /// </example>
    let triangleNote note = triangleAt (Note.frequency Tuning.standard note)

    /// <summary>
    /// An additive saw oscillator whose pitch is a port: the note's saw as a sum of partials.
    /// </summary>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    let additiveSaw pitch = Sound.starting (Origin.Oscillator(Waveform.AdditiveSaw, Source.Driven pitch))

    /// <summary>
    /// An additive saw oscillator at a fixed frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    let additiveSawAt frequency = Sound.starting (Origin.Oscillator(Waveform.AdditiveSaw, Source.Held frequency))

    /// <summary>
    /// An additive saw oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    let additiveSawNote note = additiveSawAt (Note.frequency Tuning.standard note)

    /// <summary>
    /// An additive triangle oscillator whose pitch is a port: the note's triangle as its sum of odd partials.
    /// </summary>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    let additiveTriangle pitch = Sound.starting (Origin.Oscillator(Waveform.AdditiveTriangle, Source.Driven pitch))

    /// <summary>
    /// An additive triangle oscillator at a fixed frequency.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    let additiveTriangleAt frequency = Sound.starting (Origin.Oscillator(Waveform.AdditiveTriangle, Source.Held frequency))

    /// <summary>
    /// An additive triangle oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    let additiveTriangleNote note = additiveTriangleAt (Note.frequency Tuning.standard note)

    /// <summary>
    /// An additive pulse oscillator whose pitch is a port: the note's pulse as two readings of the saw sum.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period, strictly between nothing and one.</param>
    /// <param name="pitch">The port, in hertz.</param>
    /// <returns>The sound.</returns>
    let additivePulse duty pitch = Sound.starting (Origin.Oscillator(Waveform.AdditivePulse duty, Source.Driven pitch))

    /// <summary>
    /// An additive pulse oscillator at a fixed frequency.
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period, strictly between nothing and one.</param>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The sound.</returns>
    let additivePulseAt duty frequency = Sound.starting (Origin.Oscillator(Waveform.AdditivePulse duty, Source.Held frequency))

    /// <summary>
    /// An additive pulse oscillator at the frequency of a note in the standard tuning (concert A at 440 hertz).
    /// </summary>
    /// <param name="duty">The duty as a fraction of the period, strictly between nothing and one.</param>
    /// <param name="note">The note.</param>
    /// <returns>The sound.</returns>
    let additivePulseNote duty note = additivePulseAt duty (Note.frequency Tuning.standard note)

    /// <summary>
    /// Replaces the oscillator of a sound by one oscillator for each offset in cents, added together.
    /// </summary>
    /// <param name="offsets">The offsets, at least one; an offset of nothing is the oscillator as it stands.</param>
    /// <param name="sound">The sound, which must be an oscillator and nothing else yet.</param>
    /// <returns>The sound.</returns>
    /// <remarks>
    /// The sum is not scaled: it is as loud as the oscillators added together, so three of them are louder than one (see the tests for how much). An empty list, or a sound that has had another stage, is a fault found when the sound is compiled.
    /// </remarks>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Synth.detune [ -8.0&lt;cent&gt;; 0.0&lt;cent&gt;; 8.0&lt;cent&gt; ]
    /// </code>
    /// </example>
    let detune offsets sound = Sound.followedBy (Stage.Detuned offsets) sound

    /// <summary>
    /// Scales a sound by a level.
    /// </summary>
    /// <param name="factor">The level as a plain number, one being unchanged.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Synth.level 0.2
    /// </code>
    /// </example>
    let level factor sound = Sound.followedBy (Stage.Levelled factor) sound

    /// <summary>
    /// Shapes the loudness of a sound over a note with an envelope.
    /// </summary>
    /// <param name="settings">The attack, decay, sustain and release.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Synth.envelope { Envelope.pad with Attack = 1.4&lt;s&gt; }
    /// </code>
    /// </example>
    let envelope settings sound = Sound.followedBy (Stage.Enveloped settings) sound
