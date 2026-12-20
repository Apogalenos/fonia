namespace Fonia.Place

/// <summary>
/// An azimuth in degrees, held between minus one hundred and eighty and one hundred and eighty.
/// </summary>
type Azimuth =
    private
        {
            /// The azimuth in degrees.
            AzimuthDegrees: float32
        }

module Azimuth =

    /// <summary>
    /// Makes an azimuth, holding a number beyond the ends at the end.
    /// </summary>
    /// <param name="degrees">The azimuth.</param>
    /// <returns>The azimuth, or the fault when the number is not a number.</returns>
    /// <remarks>
    /// Web Audio API, section 6.3.1: the azimuth is clamped to minus one hundred and eighty and one hundred and eighty.
    /// </remarks>
    let create degrees =
        let plain = degrees / 1.0f<degree>

        if System.Single.IsNaN plain then Error PanNotANumber
        elif plain <= -180.0f then Ok { AzimuthDegrees = -180.0f }
        elif plain >= 180.0f then Ok { AzimuthDegrees = 180.0f }
        else Ok { AzimuthDegrees = plain }

    /// <summary>
    /// The azimuth, for matching in place of an accessor.
    /// </summary>
    /// <param name="azimuth">The azimuth.</param>
    /// <returns>The degrees.</returns>
    let (|Degrees|) azimuth = azimuth.AzimuthDegrees * 1.0f<degree>

module Panner =

    /// <summary>
    /// The azimuth folded into minus ninety to ninety degrees, the side of a source behind mirrored to the front.
    /// </summary>
    /// <param name="azimuth">The azimuth.</param>
    /// <returns>The folded azimuth in degrees.</returns>
    let private folded azimuth =
        let (Azimuth.Degrees degrees) = azimuth
        let plain = degrees / 1.0f<degree>

        if plain < -90.0f then -180.0f - plain
        elif plain > 90.0f then 180.0f - plain
        else plain

    /// <summary>
    /// The gains of the equal-power panner for a mono input at an azimuth.
    /// </summary>
    /// <param name="azimuth">The azimuth.</param>
    /// <returns>The gain of each output channel.</returns>
    /// <remarks>
    /// Web Audio API, section 6.3.1: the azimuth is folded into minus ninety to ninety degrees and x = (azimuth + 90) / 180
    /// goes through the equal-power law.
    /// </remarks>
    let monoFromAzimuth azimuth =
        PanLaw.gains EqualPower { PositionFraction = (folded azimuth + 90.0f) / 180.0f }

    /// <summary>
    /// The mix of the equal-power panner for a stereo input at an azimuth.
    /// </summary>
    /// <param name="azimuth">The azimuth.</param>
    /// <returns>What each output takes from each input.</returns>
    /// <remarks>
    /// Web Audio API, section 6.3.1: the azimuth is folded; at or below zero x = (azimuth + 90) / 90 and the right input
    /// joins the left output, above zero x = azimuth / 90 and the left input joins the right output.
    /// </remarks>
    let stereoFromAzimuth azimuth =
        let degrees = folded azimuth

        if degrees <= 0.0f then
            StereoMix.leftHalf (PanLaw.gains EqualPower { PositionFraction = (degrees + 90.0f) / 90.0f })
        else
            StereoMix.rightHalf (PanLaw.gains EqualPower { PositionFraction = degrees / 90.0f })

    /// <summary>
    /// The sine and the absolute cosine of the folded azimuth of a source, from its aspect, with no angle.
    /// </summary>
    /// <param name="aspect">The aspect.</param>
    /// <returns>The lateral share, from minus one to one, and the front share, from zero to one, of a unit horizontal direction.</returns>
    /// <remarks>
    /// The horizontal shares are scaled by the larger first, so that their squares neither overflow nor vanish; a source
    /// with no horizontal direction is heard from the front (azimuth zero, as the specification states).
    /// </remarks>
    let private lateral aspect =
        match aspect with
        | Unplaced
        | Overhead
        | Underfoot -> 0.0, 1.0
        | Sighted sight ->
            let largest = max (abs sight.SightRight) (abs sight.SightFront)

            if largest = 0.0 then
                0.0, 1.0
            else
                let right, front = sight.SightRight / largest, abs sight.SightFront / largest
                let size = sqrt (right * right + front * front)
                right / size, front / size

    /// <summary>
    /// The gains of the equal-power panner for a mono input from the aspect of a source, with no angle.
    /// </summary>
    /// <param name="aspect">The aspect.</param>
    /// <returns>The gain of each output channel.</returns>
    /// <remarks>
    /// The same gains as monoFromAzimuth at the aspect's azimuth, by the half-angle form: with r the sine of the folded
    /// azimuth, cos(45 degrees + azimuth / 2) squared is (1 - r) / 2, so the gains are sqrt((1 - r) / 2) and
    /// sqrt((1 + r) / 2), computed in double and rounded once to float32.
    /// </remarks>
    let monoFromAspect aspect =
        let lateralShare, _ = lateral aspect

        { LeftGain = float32 (sqrt ((1.0 - lateralShare) / 2.0))
          RightGain = float32 (sqrt ((1.0 + lateralShare) / 2.0)) }

    /// <summary>
    /// The mix of the equal-power panner for a stereo input from the aspect of a source, with no angle.
    /// </summary>
    /// <param name="aspect">The aspect.</param>
    /// <returns>What each output takes from each input.</returns>
    /// <remarks>
    /// The same mix as stereoFromAzimuth at the aspect's azimuth: the gains of the specification are cos(azimuth) and
    /// the absolute sine of the folded azimuth, which are the front share and the lateral share.
    /// </remarks>
    let stereoFromAspect aspect =
        let lateralShare, frontShare = lateral aspect

        if lateralShare <= 0.0 then
            StereoMix.leftHalf { LeftGain = float32 (abs lateralShare); RightGain = float32 frontShare }
        else
            StereoMix.rightHalf { LeftGain = float32 frontShare; RightGain = float32 lateralShare }
