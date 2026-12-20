namespace Fonia.Place

open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// Why a head is refused.
/// </summary>
type HeadFault =
    | RadiusOutsideRange of metres: float
    | SpeedOfSoundOutsideRange of metresPerSecond: float
    | RateOutsideRange of hertz: float
    | LongestDelayRefused of DelayRangeError

/// <summary>
/// A spherical head: its radius, the speed of sound and the sample rate, with the delay between the ears worked once.
/// </summary>
/// <remarks>
/// Private representation, one maker: the radius is from 1 cm to 1 m, the speed of sound from 100 to 10000 metres a second, the rate from 8000 to 768000 hertz.
/// The delay a source straight to one side gives is at most (a / c)(pi/2 + 1) seconds, and the read range of the delay line
/// is from one sample to one more than that rounded up.
/// </remarks>
type HeadModel =
    private
        {
            /// The head's radius in metres.
            HeadRadius: float
            /// The speed of sound in metres a second.
            SoundSpeed: float
            /// The sample rate in hertz.
            SampleRate: float
            /// The delay of one radian of lateral angle in samples, a / c times the rate.
            SamplesPerRadian: float
            /// The range a read of an ear's delay is held in.
            EarRange: DelayRange
        }

/// <summary>
/// What one ear does to a sound beyond its delay: a value of a type that a response with a memory can join later.
/// </summary>
/// <remarks>
/// One case now, a gain from the lateral share (HeadShadow); a minimum-phase response is another case of this type, with
/// its own memory in the renderer's slot.
/// </remarks>
type EarFilter = private | HeadShadow of depth: float32

/// <summary>
/// Why an ear filter is refused.
/// </summary>
type EarFault = FarGainOutsideRange of gain: float32

module HeadModel =

    /// <summary>
    /// The default radius, 0.0875 m (research note A.5, Woodworth 1938 and Brown and Duda 1998 as the note gives them).
    /// </summary>
    /// <returns>The radius in metres.</returns>
    let defaultRadius () = 0.0875

    /// <summary>
    /// The default speed of sound, 343 m/s (research note A.5).
    /// </summary>
    /// <returns>The speed in metres a second.</returns>
    let defaultSpeedOfSound () = 343.0

    /// <summary>
    /// Makes a head.
    /// </summary>
    /// <param name="radius">The radius in metres.</param>
    /// <param name="speedOfSound">The speed of sound in metres a second.</param>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <returns>The head, or what is outside its range.</returns>
    let create radius speedOfSound rate =
        let inside low high value = value >= low && value <= high

        if not (inside 0.01 1.0 radius) then
            Error(RadiusOutsideRange radius)
        elif not (inside 100.0 10000.0 speedOfSound) then
            Error(SpeedOfSoundOutsideRange speedOfSound)
        elif not (inside 8000.0 768000.0 rate) then
            Error(RateOutsideRange rate)
        else
            let perRadian = (radius / speedOfSound) * rate
            let longest = perRadian * (0x3FF921FB54442D18LF + 1.0)

            DelayRange.create 1.0f (1.0f + float32 (ceil longest))
            |> Result.mapError LongestDelayRefused
            |> Result.map (fun range ->
                { HeadRadius = radius
                  SoundSpeed = speedOfSound
                  SampleRate = rate
                  SamplesPerRadian = perRadian
                  EarRange = range })

    /// <summary>
    /// The range an ear's delay is read in, from one sample up to the longest delay between the ears plus one.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <returns>The range.</returns>
    let earRange head = head.EarRange

    /// <summary>
    /// The sample rate the head was made for.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <returns>The rate in hertz.</returns>
    let rate head = head.SampleRate

module Woodworth =

    /// <summary>
    /// The delay between the ears of a spherical head for a source whose direction has a given lateral share, in samples.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <param name="share">The share of the unit direction along the axis through the ears, to the right positive, from minus one to one.</param>
    /// <returns>(a / c) * rate * (theta + sin theta) with sin theta = share and theta = asin(share): positive when the source is to the right, so that the left ear is the late one.</returns>
    /// <remarks>
    /// R. S. Woodworth, Experimental Psychology (1938), as in A. Brown and R. Duda, "A structural model for binaural sound
    /// synthesis", IEEE Trans. Speech Audio Process. 6(5), 1998 (research note A.5; both from memory there: not verified here).
    /// The lateral angle theta is the angle between the direction and the median plane, so the formula holds for every
    /// direction on a cone of confusion alike. The arcsine is the kernel ArcSine.ofShare (within 3.1e-9 radian), the
    /// product and sum are in double, and the result is odd bit for bit up to a zero of either sign. The error against the
    /// exact formula is at most (a / c) * rate * 3.1e-9 samples, 3.8e-8 for the defaults at 48000 hertz.
    /// </remarks>
    let delaySamples head share = head.SamplesPerRadian * (ArcSine.ofShare share + share)

module EarFilter =

    /// <summary>
    /// The ear filter that is a gain from the lateral share: the far ear is lowered by the square of the share.
    /// </summary>
    /// <param name="farGain">The gain of the far ear for a source straight to one side, from zero to one.</param>
    /// <returns>The filter, or the gain outside its range.</returns>
    /// <remarks>
    /// Fonia's own law, recorded in DIVERGENCES.md: gain of the ear facing away = 1 - (1 - farGain) * p * p with p the share of
    /// the direction towards the other side, held at zero where the source is on this ear's side; the near ear is one.
    /// A smooth (no kink at the middle) broadband stand-in for the head's shadow, which Brown and Duda model by a filter
    /// whose pole and zero move with the angle: that is what a later case of this type is for.
    /// </remarks>
    let headShadow farGain =
        if farGain >= 0.0f && farGain <= 1.0f then
            Ok(HeadShadow(1.0f - farGain))
        else
            Error(FarGainOutsideRange farGain)

    /// <summary>
    /// The gain of the left ear for a source of a given lateral share.
    /// </summary>
    /// <param name="filter">The filter.</param>
    /// <param name="share">The lateral share, to the right positive.</param>
    /// <returns>One when the source is on the left, else 1 - depth * share * share.</returns>
    let leftGain filter share =
        match filter with
        | HeadShadow depth ->
            let away = max share 0.0f
            let squared = away * away
            let lowered = depth * squared
            1.0f - lowered

    /// <summary>
    /// The gain of the right ear for a source of a given lateral share.
    /// </summary>
    /// <param name="filter">The filter.</param>
    /// <param name="share">The lateral share, to the right positive.</param>
    /// <returns>One when the source is on the right, else 1 - depth * share * share.</returns>
    let rightGain filter share =
        match filter with
        | HeadShadow depth ->
            let away = max (-share) 0.0f
            let squared = away * away
            let lowered = depth * squared
            1.0f - lowered
