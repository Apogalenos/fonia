namespace Fonia.Kernels

/// <summary>
/// The reasons a frequency ratio is refused.
/// </summary>
type RatioError =
    | RatioNotPositive of carrier: int * modulator: int
    | RatioPartBeyondLimit of carrier: int * modulator: int

/// <summary>
/// The reasons a modulation spectrum is not computed.
/// </summary>
type SpectrumError =
    | IndexRefused of BesselError
    | HarmonicCountNotPositive of harmonics: int
    | HarmonicCountBeyondLimit of harmonics: int

/// <summary>
/// The ratio of a carrier frequency to a modulator frequency, in lowest terms.
/// </summary>
/// <remarks>
/// Both parts are positive and share no factor, so the fundamental of the tone is the frequency whose multiples the
/// carrier and the modulator are, and the harmonics of a spectrum are counted in it. The representation is private; the
/// one maker reduces the parts by their greatest common divisor.
/// </remarks>
type FrequencyRatio =
    private
        {
            /// The carrier's part, positive.
            CarrierPart: int
            /// The modulator's part, positive and coprime with the carrier's.
            ModulatorPart: int
        }

/// <summary>
/// The coefficients b(h) of sin(2 pi h f t), for h from 1 to a highest harmonic, in the tone
/// sin(2 pi C f t + I sin(2 pi M f t)).
/// </summary>
/// <remarks>
/// The representation is private; the one maker is the function that computes it from a ratio, an index and a highest
/// harmonic.
/// </remarks>
type ModulationSpectrum =
    private
        {
            /// The modulation index the spectrum was computed for.
            ModulationIndex: float
            /// The coefficients of the harmonics 1, 2, 3 and so on.
            HarmonicCoefficients: float list
        }

module FrequencyRatio =

    let partLimit = 1000

    /// <summary>
    /// The greatest common divisor of two positive numbers, by Euclid's algorithm.
    /// </summary>
    /// <param name="first">The first number, positive.</param>
    /// <param name="second">The second number, not negative.</param>
    /// <returns>The greatest common divisor.</returns>
    [<TailCall>]
    let rec private divisor first second =
        match second with
        | 0 -> first
        | _ -> divisor second (first % second)

    /// <summary>
    /// The ratio of a carrier to a modulator, reduced to lowest terms.
    /// </summary>
    /// <param name="carrier">The carrier's part, from 1 to 1000.</param>
    /// <param name="modulator">The modulator's part, from 1 to 1000.</param>
    /// <returns>The ratio, or the reason the parts are refused.</returns>
    /// <remarks>
    /// 2:4 is 1:2: what is reduced away is the fundamental, and the spectrum counts its harmonics in the fundamental
    /// that remains. The limit on the parts keeps every sideband frequency within a 32-bit integer.
    /// </remarks>
    let create carrier modulator =
        match carrier, modulator with
        | positive, _ when positive < 1 -> Error(RatioNotPositive(carrier, modulator))
        | _, positive when positive < 1 -> Error(RatioNotPositive(carrier, modulator))
        | large, _ when large > partLimit -> Error(RatioPartBeyondLimit(carrier, modulator))
        | _, large when large > partLimit -> Error(RatioPartBeyondLimit(carrier, modulator))
        | _ ->
            let common = divisor carrier modulator

            Ok
                { CarrierPart = carrier / common
                  ModulatorPart = modulator / common }

    /// <summary>
    /// The parts of a ratio, for matching in place of an accessor.
    /// </summary>
    /// <param name="ratio">The ratio.</param>
    /// <returns>The carrier's part and the modulator's part, in lowest terms.</returns>
    let (|Ratio|) ratio = ratio.CarrierPart, ratio.ModulatorPart

module ModulationSpectrum =

    let harmonicLimit = 16384
    let sidebandOrder = 150

    /// <summary>
    /// The coefficient of the sideband of an order, J(n)(I), for a negative order too.
    /// </summary>
    /// <param name="magnitudes">The values J(0)(I), J(1)(I) and so on.</param>
    /// <param name="order">The sideband's order, from -150 to 150.</param>
    /// <returns>J(n)(I); for a negative order (-1)^n J(|n|)(I).</returns>
    let private amplitudeOf magnitudes order =
        let value = List.item (abs order) magnitudes

        match order < 0 && abs order % 2 = 1 with
        | true -> -value
        | false -> value

    /// <summary>
    /// The harmonic and the signed coefficient a sideband adds to the spectrum.
    /// </summary>
    /// <param name="carrier">The carrier's part of the ratio.</param>
    /// <param name="modulator">The modulator's part of the ratio.</param>
    /// <param name="order">The sideband's order.</param>
    /// <param name="amplitude">The sideband's coefficient, J(n)(I).</param>
    /// <returns>The harmonic C + nM and the coefficient; a negative frequency is reflected, which subtracts; zero
    /// frequency adds nothing.</returns>
    let private contribution carrier modulator order amplitude =
        match carrier + order * modulator with
        | 0 -> ValueNone
        | frequency when frequency < 0 -> ValueSome(-frequency, -amplitude)
        | frequency -> ValueSome(frequency, amplitude)

    /// <summary>
    /// The spectrum of the tone sin(2 pi C f t + I sin(2 pi M f t)) as the coefficients of sin(2 pi h f t).
    /// </summary>
    /// <param name="ratio">The carrier to modulator ratio, in lowest terms.</param>
    /// <param name="index">The modulation index I, of magnitude up to 30.</param>
    /// <param name="highestHarmonic">The highest harmonic h wanted, from 1 to 16384.</param>
    /// <returns>The coefficients of the harmonics 1 to the highest, or the reason the request is refused.</returns>
    /// <remarks>
    /// The Jacobi-Anger expansion: sin(a + I sin b) = sum over n of J(n)(I) sin(a + n b), so the sideband of order n
    /// sits at the frequency C + nM and has the amplitude J(n)(I). A negative frequency reflects (sin(-x) = -sin x) and
    /// subtracts, the frequency zero vanishes, and sidebands that fall on the same harmonic are summed, in increasing
    /// order n from -150 to 150, from a start of zero. The orders beyond 150 are not summed: J(n)(30) there is below
    /// 1e-80. Sidebands above the highest harmonic are left out. The Bessel functions are those of
    /// <c>Bessel.firstKind</c>, so the index is refused outside its domain.
    /// </remarks>
    let create ratio index highestHarmonic =
        match highestHarmonic with
        | harmonics when harmonics < 1 -> Error(HarmonicCountNotPositive harmonics)
        | harmonics when harmonics > harmonicLimit -> Error(HarmonicCountBeyondLimit harmonics)
        | _ ->
            Bessel.firstKind index sidebandOrder
            |> Result.mapError IndexRefused
            |> Result.map (fun (Bessel.Orders magnitudes) ->
                let (FrequencyRatio.Ratio(carrier, modulator)) = ratio

                let sums =
                    [ -sidebandOrder..sidebandOrder ]
                    |> List.fold
                        (fun sums order ->
                            match contribution carrier modulator order (amplitudeOf magnitudes order) with
                            | ValueSome(harmonic, amplitude) when harmonic <= highestHarmonic ->
                                Map.change
                                    harmonic
                                    (fun earlier -> Some(Option.defaultValue 0.0 earlier + amplitude))
                                    sums
                            | ValueSome _ -> sums
                            | ValueNone -> sums)
                        Map.empty

                { ModulationIndex = index
                  HarmonicCoefficients =
                    [ 1..highestHarmonic ]
                    |> List.map (fun harmonic -> Map.tryFind harmonic sums |> Option.defaultValue 0.0) })

    /// <summary>
    /// The coefficients, for matching in place of an accessor.
    /// </summary>
    /// <param name="spectrum">The spectrum.</param>
    /// <returns>The coefficients of the harmonics 1, 2, 3 and so on.</returns>
    let (|Coefficients|) spectrum = spectrum.HarmonicCoefficients

    /// <summary>
    /// The index the spectrum was computed for.
    /// </summary>
    /// <param name="spectrum">The spectrum.</param>
    /// <returns>The modulation index, as it was given.</returns>
    let index spectrum = spectrum.ModulationIndex

    /// <summary>
    /// The highest harmonic held.
    /// </summary>
    /// <param name="spectrum">The spectrum.</param>
    /// <returns>The highest harmonic.</returns>
    let highestHarmonic spectrum = List.length spectrum.HarmonicCoefficients

    /// <summary>
    /// The coefficient of one harmonic.
    /// </summary>
    /// <param name="harmonic">The harmonic, from 1.</param>
    /// <param name="spectrum">The spectrum.</param>
    /// <returns>The coefficient, or nothing when the harmonic is below 1 or above the highest held.</returns>
    let coefficient harmonic spectrum =
        List.tryItem (harmonic - 1) spectrum.HarmonicCoefficients |> ValueOption.ofOption
