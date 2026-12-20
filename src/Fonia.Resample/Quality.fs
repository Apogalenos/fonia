namespace Fonia.Resample

/// <summary>
/// What a conversion promises and the length it needs to keep the promise.
/// </summary>
/// <remarks>
/// The figures are the Kaiser design of J. F. Kaiser, "Nonrecursive digital filter design using the I0-sinh window
/// function", Proc. IEEE ISCAS, 1974: the window parameter beta = 0.1102 (A - 8.7) for an attenuation A above 50 dB, and
/// the length N - 1 = (A - 7.95) / (2.285 d), where d is the width of the transition band in radians per sample. The
/// transition band lies between the pass-band edge and the Nyquist frequency of the lower of the two rates, and the
/// cut-off is the middle of it. The half length of the filter is a multiple of M, the larger of the two factors, so that
/// the transition band is the same fraction of that Nyquist frequency whatever the ratio. A later setting is one more
/// value of this record, not a change of any signature. The first setting, Quality.standard, asks for at least 120 dB of
/// stop-band and a pass band to 0.90 of the lower Nyquist frequency. Kaiser's length for A = 120 and a transition of
/// 0.1 of that Nyquist frequency is a half length of 78.04 M samples, taken as 79 M, so the transition band is a little
/// narrower than asked; the ripple the design gives is about 10^(-A/20), that is 1e-6. The aim is 120 and the design figure is 121:
/// the design figure 121 is chosen because the formula at 120 measures 119.56 dB in float64 (the fit's own error, not
/// the narrowing); at 121 it measures 120.5 dB (Plan.make states the rule). The setting was
/// decided on 18 December 2026, where the specification is silent, and may be changed.
/// </remarks>
type Quality =
    {
        /// The stop-band attenuation the conversion must measure at least, in decibels: the aim, not the design figure.
        StopBandDecibels: float
        /// The pass-band edge as a number of twentieths of the lower Nyquist frequency.
        PassBandTwentieths: int
        /// The half length of the filter in units of M samples of the intermediate rate, rounded up from the formula.
        HalfLengthPerRatio: int
    }

module Quality =

    let standard =
        { StopBandDecibels = 120.0
          PassBandTwentieths = 18
          HalfLengthPerRatio = 79 }
