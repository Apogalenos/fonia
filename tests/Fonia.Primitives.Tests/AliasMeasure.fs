module Fonia.Primitives.Tests.AliasMeasure

open System
open System.Numerics
open Fonia.Analysis

/// <summary>
/// A tone whose alias level is measured: the saw, a pulse with its duty threshold, the triangle, or a tone of odd harmonics only (a sine through an odd shaper) with the power of its ideal fundamental.
/// </summary>
type Tone =
    | SawTone
    | PulseTone of threshold: uint32
    | TriangleTone
    | OddHarmonicTone of fundamentalPower: float

/// <summary>
/// The two levels of the alias measure, in decibels relative to the ideal fundamental.
/// </summary>
type Levels =
    {
        /// The total alias energy in decibels.
        Total: float
        /// The largest alias component in decibels.
        Largest: float
    }

/// <summary>
/// A band of the spectrum below a fixed edge in hertz, at a sample rate.
/// </summary>
type Band =
    {
        /// The sample rate in hertz, positive.
        Rate: int
        /// The band edge in hertz, positive and independent of the rate.
        EdgeHertz: int
    }

/// <summary>
/// The planted wrong answers of the band logic, one at a time.
/// </summary>
type BandFault =
    | NoFault
    | EdgeOneBinAbove
    | EdgeOneBinBelow
    | FromTheTop
    | WantedCounted
    | ReferenceInBand

/// <summary>
/// The parameters of the steady bin measure that the planted wrong answers vary one at a time.
/// </summary>
type Variant =
    {
        /// The half-width of a wanted harmonic's lobe, in bins.
        HalfWidth: int
        /// The periodic window, one value per sample of the analysed span.
        Window: float[]
        /// The factor multiplying the base-ten logarithm of a power ratio.
        DecibelFactor: float
        /// The planted wrong answer of the band figures, or none.
        Fault: BandFault
    }

let private windowLength = 16384

let private frameLength = 512

let private binCount = windowLength / 2 + 1

let private halfRateProduct = 2147483648UL

let private binNormaliser = 262144.0

let private twoPi = 2.0 * Math.PI

let private windowCoefficients =
    [ 0.27105140069342
      0.43329793923448
      0.21812299954311
      0.06592544638803
      0.01081174209837
      0.00077658482522
      0.00001388721735 ]

/// <summary>
/// The periodic seven-term cosine-sum window of a given length, w[n] = sum from m = 0 to 6 of (-1)^m c_m cos(2 pi m n / length).
/// </summary>
/// <param name="length">The number of samples of the window.</param>
/// <returns>The window values from n = 0 to length less one.</returns>
let sevenTermWindow length =
    let terms = windowCoefficients |> List.mapi (fun order coefficient -> order, coefficient)

    Array.init length (fun index ->
        terms
        |> List.map (fun (order, coefficient) ->
            let sign =
                match order % 2 with
                | 0 -> 1.0
                | _ -> -1.0

            sign * coefficient * Math.Cos(twoPi * float order * float index / float length))
        |> List.fold (+) 0.0)

let standard =
    { HalfWidth = 7
      Window = sevenTermWindow windowLength
      DecibelFactor = 10.0
      Fault = NoFault }

/// <summary>
/// The power of the ideal fundamental of a tone, P1 = a1^2 / 2, from its Fourier series.
/// </summary>
/// <param name="tone">The tone: saw, pulse with its duty threshold, triangle, or odd harmonics with their stated power.</param>
/// <returns>The fundamental power, positive.</returns>
let fundamentalPower tone =
    match tone with
    | SawTone -> 2.0 / (Math.PI * Math.PI)
    | PulseTone threshold ->
        let duty = float threshold / 4294967296.0
        let sine = Math.Sin(Math.PI * duty)
        8.0 * sine * sine / (Math.PI * Math.PI)
    | TriangleTone -> 32.0 / (Math.PI * Math.PI * Math.PI * Math.PI)
    | OddHarmonicTone power -> power

/// <summary>
/// The wanted harmonics of a tone at an increment, from DC to the largest wanted harmonic.
/// </summary>
/// <param name="tone">The tone.</param>
/// <param name="inc">The positive phase increment.</param>
/// <returns>The wanted harmonic numbers in increasing order, DC included and odd only for the triangle.</returns>
let private wantedHarmonics tone inc =
    match inc with
    | 0u -> failwith "the increment must be positive"
    | _ ->
        let largest = int ((halfRateProduct - 1UL) / uint64 inc)

        let adjusted =
            match tone, largest % 2 with
            | (TriangleTone | OddHarmonicTone _), 0 -> largest - 1
            | _ -> largest

        let maximum = max adjusted 0

        match tone with
        | TriangleTone
        | OddHarmonicTone _ -> 0 :: [ 1 .. 2 .. maximum ]
        | SawTone -> [ 0 .. maximum ]
        | PulseTone _ -> [ 0 .. maximum ]

/// <summary>
/// For each bin from zero to half the window length, whether it lies within the half-width of a wanted harmonic.
/// </summary>
/// <param name="tone">The tone.</param>
/// <param name="inc">The positive phase increment.</param>
/// <param name="halfWidth">The half-width of a wanted harmonic's lobe, in bins.</param>
/// <returns>True for each wanted bin, false for each alias bin.</returns>
let private wantedMask tone inc halfWidth =
    let betas =
        wantedHarmonics tone inc
        |> List.map (fun harmonic -> float (uint64 harmonic * uint64 inc) / binNormaliser)

    let width = float halfWidth

    Array.init binCount (fun bin ->
        let position = float bin
        betas |> List.exists (fun beta -> abs (position - beta) <= width))

/// <summary>
/// The sum of an array in increasing index order.
/// </summary>
/// <param name="values">The values to sum.</param>
/// <returns>The sum, accumulated from index zero upwards.</returns>
let private orderedSum values = Array.fold (+) 0.0 values

/// <summary>
/// A power ratio in decibels, using the given factor times the base-ten logarithm, and negative infinity for zero power.
/// </summary>
/// <param name="factor">The factor before the base-ten logarithm.</param>
/// <param name="ratio">The power ratio.</param>
/// <returns>The level in decibels, or negative infinity when the ratio is not positive.</returns>
let private decibels factor ratio =
    match ratio <= 0.0 with
    | true -> Double.NegativeInfinity
    | false -> factor * Math.Log10 ratio

/// <summary>
/// The one-sided power of each bin of a windowed signal, Q[b] = c_b |X[b]|^2 / (L S).
/// </summary>
/// <param name="variant">The variant holding the window.</param>
/// <param name="signal">The samples, at least one window long; the first window is used.</param>
/// <returns>The power of bins zero to half the window length.</returns>
let private binPowers variant signal =
    match Array.length signal < windowLength with
    | true -> failwith "the signal has fewer samples than one window"
    | false -> ()

    let window = variant.Window

    match Array.length window <> windowLength with
    | true -> failwith "the window does not have one window's length"
    | false -> ()

    let windowEnergy =
        Array.init windowLength (fun index -> window[index] * window[index])
        |> orderedSum

    let transform =
        match PointCount.create windowLength with
        | Ok count ->
            Block.init count (fun index -> Complex(window[index] * signal[index], 0.0))
            |> Fourier.forward
            |> Block.points
        | Error error -> failwith $"the window length is refused: %A{error}"

    let scale = float windowLength * windowEnergy

    Array.init binCount (fun bin ->
        let point = transform[bin]
        let squared = point.Real * point.Real + point.Imaginary * point.Imaginary

        let weight =
            match bin = 0 || bin = binCount - 1 with
            | true -> 1.0
            | false -> 2.0

        weight * squared / scale)

/// <summary>
/// The largest sum of alias-bin power over a window of the given half-width around any bin, clipped to the bins of the window.
/// </summary>
/// <param name="power">The power of each bin.</param>
/// <param name="wanted">Whether each bin is wanted.</param>
/// <param name="halfWidth">The half-width of the window, in bins.</param>
/// <returns>The largest alias power in any window, zero when there are no alias bins.</returns>
let private largestAliasPower power wanted halfWidth =
    let lastBin = binCount - 1
    let hasAlias = wanted |> Array.exists (fun isWanted -> not isWanted)

    match hasAlias with
    | false -> 0.0
    | true ->
        Array.init binCount (fun centre ->
            let low = max 0 (centre - halfWidth)
            let high = min lastBin (centre + halfWidth)

            [ low .. high ]
            |> List.fold
                (fun total index ->
                    match Array.item index wanted with
                    | true -> total
                    | false -> total + Array.item index power)
                0.0)
        |> Array.fold
            (fun largest value ->
                match value > largest with
                | true -> value
                | false -> largest)
            0.0

/// <summary>
/// The steady bin measure of a signal: the total alias energy and the largest alias component, in decibels relative to the ideal fundamental.
/// </summary>
/// <param name="variant">The half-width, window and decibel factor of the measure.</param>
/// <param name="tone">The tone whose wanted harmonics are excluded from the alias bins.</param>
/// <param name="inc">The phase increment of the pitch.</param>
/// <param name="signal">The rendered samples, at least one window long; the first window is analysed.</param>
/// <returns>The total alias level and the largest alias component, in decibels relative to the ideal fundamental.</returns>
let binLevelsWith variant tone inc signal =
    let power = binPowers variant signal
    let wanted = wantedMask tone inc variant.HalfWidth

    let aliasTotal =
        power
        |> Array.indexed
        |> Array.fold
            (fun total (index, value) ->
                match wanted[index] with
                | true -> total
                | false -> total + value)
            0.0

    let largest = largestAliasPower power wanted variant.HalfWidth
    let reference = fundamentalPower tone

    { Total = decibels variant.DecibelFactor (aliasTotal / reference)
      Largest = decibels variant.DecibelFactor (largest / reference) }

/// <summary>
/// The steady bin measure of a signal with the standard variant.
/// </summary>
/// <param name="tone">The tone whose wanted harmonics are excluded from the alias bins.</param>
/// <param name="inc">The phase increment of the pitch.</param>
/// <param name="signal">The rendered samples, at least one window long; the first window is analysed.</param>
/// <returns>The total alias level and the largest alias component, in decibels relative to the ideal fundamental.</returns>
let binLevels tone inc signal = binLevelsWith standard tone inc signal

/// <summary>
/// The difference measure of a rendered signal against a stored reference over the reference's length.
/// </summary>
/// <param name="tone">The tone whose ideal fundamental is the reference power.</param>
/// <param name="reference">The stored reference samples.</param>
/// <param name="signal">The rendered samples, at least as long as the reference.</param>
/// <returns>The total difference level over the span and the largest component over frames of 512 samples, in decibels relative to the ideal fundamental; the largest is not a number when the reference is shorter than one frame.</returns>
let differenceLevels tone reference signal =
    match Array.length signal < Array.length reference with
    | true -> failwith "the rendered signal is shorter than its reference"
    | false -> ()

    let count = Array.length reference
    let referencePower = fundamentalPower tone

    let squares =
        Array.init count (fun index ->
            let difference = signal[index] - reference[index]
            difference * difference)

    let meanSquare = orderedSum squares / float count
    let total = decibels 10.0 (meanSquare / referencePower)
    let frames = count / frameLength

    match frames with
    | 0 -> { Total = total; Largest = Double.NaN }
    | _ ->
        let worst =
            Array.init frames (fun frame ->
                let start = frame * frameLength
                squares[start .. start + frameLength - 1] |> orderedSum |> fun sum -> sum / float frameLength)
            |> Array.fold
                (fun largest value ->
                    match value > largest with
                    | true -> value
                    | false -> largest)
                0.0

        { Total = total
          Largest = decibels 10.0 (worst / referencePower) }

/// <summary>
/// The edge bin of a band for a transform of a given length: the largest bin whose centre frequency is at most the edge, and never beyond half the length.
/// </summary>
/// <param name="length">The number of samples of the transform.</param>
/// <param name="band">The band: its rate and its edge in hertz.</param>
/// <returns>The edge bin, computed in exact integer arithmetic; half the length when the edge is at or above half the rate.</returns>
let edgeBin length band =
    match band.Rate > 0 && band.EdgeHertz > 0 with
    | false -> failwith "the rate and the edge of a band must be positive"
    | true -> int (min (int64 (length / 2)) (int64 band.EdgeHertz * int64 length / int64 band.Rate))

/// <summary>
/// The edge bin a variant uses for a band at the bin method's window length, moved by the planted fault if there is one.
/// </summary>
/// <param name="variant">The variant carrying the fault.</param>
/// <param name="band">The band.</param>
/// <returns>The edge bin used by the figures.</returns>
let private variantEdge variant band =
    let edge = edgeBin windowLength band

    match variant.Fault with
    | EdgeOneBinAbove -> edge + 1
    | EdgeOneBinBelow -> edge - 1
    | NoFault
    | FromTheTop
    | WantedCounted
    | ReferenceInBand -> edge

/// <summary>
/// Whether a bin lies in the band, by the variant's fault.
/// </summary>
/// <param name="variant">The variant carrying the fault.</param>
/// <param name="edge">The edge bin in use.</param>
/// <param name="bin">The bin.</param>
/// <returns>True when the bin is counted as inside the band.</returns>
let private inBand variant edge bin =
    match variant.Fault with
    | FromTheTop -> bin > edge
    | NoFault
    | EdgeOneBinAbove
    | EdgeOneBinBelow
    | WantedCounted
    | ReferenceInBand -> bin <= edge

/// <summary>
/// The reference power of a band figure: the ideal fundamental's power, or for the planted wrong answer only when its bin lies in the band.
/// </summary>
/// <param name="variant">The variant carrying the fault.</param>
/// <param name="tone">The tone.</param>
/// <param name="inc">The phase increment of the pitch.</param>
/// <param name="edge">The edge bin in use.</param>
/// <returns>The power the band figures are relative to.</returns>
let private bandReference variant tone inc edge =
    let ideal = fundamentalPower tone

    match variant.Fault, float inc / binNormaliser <= float edge with
    | ReferenceInBand, false -> 0.0
    | ReferenceInBand, true
    | NoFault, _
    | EdgeOneBinAbove, _
    | EdgeOneBinBelow, _
    | FromTheTop, _
    | WantedCounted, _ -> ideal

/// <summary>
/// The band figures of the steady bin measure for several bands: the total alias energy and the largest alias component below each edge.
/// </summary>
/// <param name="variant">The half-width, window, decibel factor and planted fault of the measure.</param>
/// <param name="bands">The bands, each a rate and an edge in hertz.</param>
/// <param name="tone">The tone whose wanted harmonics are excluded before the band is cut.</param>
/// <param name="inc">The phase increment of the pitch.</param>
/// <param name="signal">The rendered samples, at least one window long; the first window is analysed.</param>
/// <returns>For each band, in order, the total and the largest alias level in decibels relative to the ideal fundamental, which is never restricted to the band.</returns>
let binBandLevelsWith variant bands tone inc signal =
    let power = binPowers variant signal
    let wanted = wantedMask tone inc variant.HalfWidth

    bands
    |> List.map (fun band ->
        let edge = variantEdge variant band

        let counted =
            Array.init binCount (fun bin ->
                let lobe =
                    match variant.Fault with
                    | WantedCounted -> false
                    | NoFault
                    | EdgeOneBinAbove
                    | EdgeOneBinBelow
                    | FromTheTop
                    | ReferenceInBand -> wanted[bin]

                inBand variant edge bin && not lobe)

        let total =
            power
            |> Array.indexed
            |> Array.fold
                (fun sum (index, value) ->
                    match counted[index] with
                    | true -> sum + value
                    | false -> sum)
                0.0

        let largest = largestAliasPower power (counted |> Array.map not) variant.HalfWidth
        let reference = bandReference variant tone inc edge

        { Total = decibels variant.DecibelFactor (total / reference)
          Largest = decibels variant.DecibelFactor (largest / reference) })

/// <summary>
/// The band figures of the steady bin measure with the standard variant.
/// </summary>
/// <param name="bands">The bands, each a rate and an edge in hertz.</param>
/// <param name="tone">The tone whose wanted harmonics are excluded before the band is cut.</param>
/// <param name="inc">The phase increment of the pitch.</param>
/// <param name="signal">The rendered samples, at least one window long; the first window is analysed.</param>
/// <returns>For each band, in order, the total and the largest alias level in decibels relative to the ideal fundamental.</returns>
let binBandLevels bands tone inc signal = binBandLevelsWith standard bands tone inc signal

/// <summary>
/// The cosine and sine of 2 pi i / n for i from zero to n less one.
/// </summary>
/// <param name="count">The number of points n of the circle.</param>
/// <returns>The cosines and the sines, indexed by i.</returns>
let private circle count =
    let angle index = twoPi * float index / float count
    Array.init count (fun index -> Math.Cos(angle index)), Array.init count (fun index -> Math.Sin(angle index))

/// <summary>
/// The band figures of the difference method for an exact divisor: the lines of the difference's transform up to the edge.
/// </summary>
/// <param name="tone">The tone whose ideal fundamental is the reference power.</param>
/// <param name="band">The band: its rate and its edge in hertz.</param>
/// <param name="divisor">The number of samples N of one period.</param>
/// <param name="reference">The stored reference samples.</param>
/// <param name="signal">The rendered samples; both are cut to a whole number of periods.</param>
/// <returns>The total over the lines from DC to the edge and the largest single line from the first to the edge, in decibels relative to the ideal fundamental; the largest is negative infinity when no line but DC lies in the band.</returns>
let periodicBandLevels tone band divisor reference signal =
    let available = min (Array.length reference) (Array.length signal)
    let spanLength = available / divisor * divisor

    match spanLength with
    | 0 -> failwith "the span holds no whole period"
    | _ ->
        let cosines, sines = circle divisor
        let difference index = signal[index] - reference[index]
        let lastLine = int (min (int64 (divisor / 2)) (int64 band.EdgeHertz * int64 divisor / int64 band.Rate))

        let linePower line =
            let real, imaginary =
                [ 0 .. spanLength - 1 ]
                |> List.fold
                    (fun (real, imaginary) index ->
                        let slot = int (int64 line * int64 index % int64 divisor)
                        real + difference index * cosines[slot], imaginary - difference index * sines[slot])
                    (0.0, 0.0)

            let weight =
                match line = 0 || 2 * line = divisor with
                | true -> 1.0
                | false -> 2.0

            weight * (real * real + imaginary * imaginary) / (float spanLength * float spanLength)

        let powers = [ 0..lastLine ] |> List.map linePower
        let referencePower = fundamentalPower tone

        let largest =
            match powers with
            | []
            | [ _ ] -> 0.0
            | _ :: lines -> List.max lines

        { Total = decibels 10.0 (List.fold (+) 0.0 powers / referencePower)
          Largest = decibels 10.0 (largest / referencePower) }

let private frameWindow = sevenTermWindow frameLength

/// <summary>
/// The band figures of the difference method for a swept tone: the band power of seven-term-windowed frames of 512 samples.
/// </summary>
/// <param name="tone">The tone whose ideal fundamental is the reference power.</param>
/// <param name="band">The band: its rate and its edge in hertz.</param>
/// <param name="reference">The stored reference samples.</param>
/// <param name="signal">The rendered samples, at least as long as the reference.</param>
/// <returns>The mean over the frames and the largest frame of the power in the bins up to the edge bin of 512, in decibels relative to the ideal fundamental; both not a number when the reference is shorter than one frame.</returns>
let frameBandLevels tone band reference signal =
    match Array.length signal < Array.length reference with
    | true -> failwith "the rendered signal is shorter than its reference"
    | false -> ()

    let frames = Array.length reference / frameLength
    let edge = edgeBin frameLength band
    let referencePower = fundamentalPower tone

    match frames with
    | 0 -> { Total = Double.NaN; Largest = Double.NaN }
    | _ ->
        let windowEnergy = frameWindow |> Array.map (fun value -> value * value) |> orderedSum

        let framePower frame =
            let start = frame * frameLength

            let transform =
                match PointCount.create frameLength with
                | Ok count ->
                    Block.init count (fun index ->
                        Complex(frameWindow[index] * (signal[start + index] - reference[start + index]), 0.0))
                    |> Fourier.forward
                    |> Block.points
                | Error error -> failwith $"the frame length is refused: %A{error}"

            [ 0..edge ]
            |> List.fold
                (fun sum bin ->
                    let point = transform[bin]

                    let weight =
                        match bin = 0 || 2 * bin = frameLength with
                        | true -> 1.0
                        | false -> 2.0

                    sum + weight * (point.Real * point.Real + point.Imaginary * point.Imaginary) / (float frameLength * windowEnergy))
                0.0

        let powers = Array.init frames framePower

        { Total = decibels 10.0 (orderedSum powers / float frames / referencePower)
          Largest = decibels 10.0 (Array.max powers / referencePower) }
