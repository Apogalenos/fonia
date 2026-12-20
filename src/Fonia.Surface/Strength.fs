namespace Fonia

module Strength =

    /// <summary>
    /// Leaves a sound as it is: the strength of an ordinary sound.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound itself, the same value.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sawNote A4 |> Strength.normal
    /// </code>
    /// </example>
    let normal sound = sound

    /// <summary>
    /// Makes a sound softer: quieter and a little darker.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound followed by a high shelf of minus four decibels above 3000 hertz and a level of minus six decibels.</returns>
    /// <remarks>
    /// Below the corner the change is the level alone, six decibels down; above it, ten decibels down. The factor is the literal 0.501187233627272, the tenth power of minus three tenths, so that it is the same bits on every platform.
    /// </remarks>
    /// <example>
    /// <code>
    /// let sound = Synth.sawNote A4 |> Strength.soft
    /// </code>
    /// </example>
    let soft sound =
        sound
        |> Sound.followedBy (Stage.Shelved(3000.0<Hz>, -4.0<dB>))
        |> Sound.followedBy (Stage.Levelled 0.501187233627272)

    /// <summary>
    /// Makes a sound stronger: louder and a little brighter.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound followed by a high shelf of plus three decibels above 3000 hertz and a level of plus four decibels.</returns>
    /// <remarks>
    /// Below the corner the change is the level alone, four decibels up; above it, seven decibels up. The factor is the literal 1.584893192461113, the tenth power of two tenths. Strengths stack: a soft sound made soft again is twelve decibels down.
    /// </remarks>
    /// <example>
    /// <code>
    /// let sound = Synth.sawNote A4 |> Strength.strong
    /// </code>
    /// </example>
    let strong sound =
        sound
        |> Sound.followedBy (Stage.Shelved(3000.0<Hz>, 3.0<dB>))
        |> Sound.followedBy (Stage.Levelled 1.584893192461113)
