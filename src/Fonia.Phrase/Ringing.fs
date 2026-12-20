namespace Fonia

open System
open Fonia.Effects

/// <summary>
/// How long an effect rings after its input has stopped: a time, or never.
/// </summary>
type internal Ring =
    | Dies of seconds: float
    | Never

module internal Ringing =

    let private fallen = 0.001

    /// <summary>
    /// The number of repeats of a loop that it takes for a repeat to fall to a thousandth of the input, minus sixty decibels.
    /// </summary>
    /// <param name="size">The gain of the loop, above nothing and below one.</param>
    /// <returns>The least count of repeats, one or more, whose gain to that power is at most a thousandth.</returns>
    let private repeatsUntilFallen size =
        let estimate = int64 (ceil (log fallen / log size))

        [ max 1L (estimate - 1L); max 1L estimate; max 1L (estimate + 1L) ]
        |> List.tryFind (fun count -> Math.Pow(size, float count) <= fallen)
        |> Option.defaultValue (estimate + 1L)

    /// <summary>
    /// How long a loop of one delay and one gain rings: its delay times the repeats it takes to fall by sixty decibels.
    /// </summary>
    /// <param name="delay">The delay in seconds.</param>
    /// <param name="gain">The gain fed back, which may be of either sign.</param>
    /// <returns>Nothing for a gain of nothing, never for a gain of one or more or one that is not a number, else the time.</returns>
    let private loop delay gain =
        let size = abs gain

        match Double.IsFinite size, size with
        | false, _ -> Never
        | true, 0.0 -> Dies 0.0
        | true, found when found >= 1.0 -> Never
        | true, found -> Dies(max 0.0 delay * float (repeatsUntilFallen found))

    /// <summary>
    /// The longer of two rings, which is never when either is.
    /// </summary>
    /// <param name="first">The first ring.</param>
    /// <param name="second">The second ring.</param>
    /// <returns>The ring.</returns>
    let private longer first second =
        match first, second with
        | Dies one, Dies other -> Dies(max one other)
        | Never, _
        | _, Never -> Never

    /// <summary>
    /// The two rings one after the other, which is never when either is.
    /// </summary>
    /// <param name="first">The first ring.</param>
    /// <param name="second">The second ring.</param>
    /// <returns>The ring.</returns>
    let private afterwards first second =
        match first, second with
        | Dies one, Dies other -> Dies(one + other)
        | Never, _
        | _, Never -> Never

    /// <summary>
    /// How long a hall rings: its longest comb, then its all-passes one after the other, each by the rule of a loop, from the delays and gains the reverberation itself is made of.
    /// </summary>
    /// <param name="decay">The seconds the tail of the hall takes to fall by sixty decibels.</param>
    /// <returns>The ring.</returns>
    let private hallRing decay =
        let reverberation = Reverberation.settingsOfDecay (decay / 1.0<s>)

        let combs =
            reverberation.CombDelays
            |> List.map (fun delay -> loop delay (float (Reverberation.combGain reverberation.DecayLength delay)))
            |> List.fold longer (Dies 0.0)

        reverberation.AllPassStages
        |> List.map (fun stage -> loop stage.StageDelay stage.StageGain)
        |> List.fold afterwards combs

    /// <summary>
    /// How long a stage rings.
    /// </summary>
    /// <param name="tempo">The beats a minute, which a delay in beats is turned to seconds at.</param>
    /// <param name="stage">The stage.</param>
    /// <returns>The ring of an echo or a hall; no ring for any other stage.</returns>
    let private ofStage tempo stage =
        match stage with
        | Stage.Echoed settings ->
            let delay =
                match settings.Time with
                | Interval.Seconds length -> length / 1.0<s>
                | Interval.Beats beats -> Sound.beatsToSeconds beats tempo / 1.0<s>

            loop delay settings.Feedback
        | Stage.Hall settings -> hallRing settings.Decay
        | Stage.Detuned _
        | Stage.LowPassed _
        | Stage.Levelled _
        | Stage.Shelved _
        | Stage.Enveloped _ -> Dies 0.0

    /// <summary>
    /// How long the effect a sound is rings after its input has stopped: the rings of its stages one after the other.
    /// </summary>
    /// <param name="tempo">The beats a minute.</param>
    /// <param name="sound">The effect, as a sound.</param>
    /// <returns>The ring.</returns>
    /// <remarks>
    /// The rule: a repeat has fallen when its gain is at most a thousandth of the input, minus sixty decibels, which is the measure the reverberation's own decay length is stated in. An echo rings its delay times the least number of repeats whose feedback to that power has fallen; each comb of a hall does the same with its own delay and the gain that gives the stated decay, so that the longest comb rings as long as the decay or one delay more; each all-pass of the hall does the same with its own delay and gain, one after the other. The wet is not counted, which makes the ring longer than it need be. A stage that has no feedback, a filter and a level, adds nothing. A feedback of one or more never dies away.
    /// </remarks>
    let seconds tempo sound =
        Sound.stages sound
        |> List.map (ofStage tempo)
        |> List.fold afterwards (Dies 0.0)
