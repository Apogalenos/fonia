module Fonia.Primitives.Tests.AliasMeasureTests

open System
open System.IO
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.AliasMeasure
open Fonia.Primitives.Tests.ShapeSupport
open Fonia.Primitives.Tests.StoredVectors
open Fonia.Vectors

let private windowLength = 16384

let private frameLength = 512

let private steadyIncrement = 89872191u

let private idealFundamental = 2.0 / (Math.PI * Math.PI)

let private twoPi = 2.0 * Math.PI

let private plantedPhase = 0.3

let private float32Positions = [ 300.37; 2500.5; 6000.13 ]

let private float32Levels = [ -40.0; -60.0; -80.0; -100.0 ]

/// <summary>
/// Loads a stored one-dimensional vector.
/// </summary>
/// <param name="name">The vector's name under the vectors folder.</param>
/// <returns>The stored doubles in order.</returns>
let private loadVector name =
    let root = Path.Combine(AppContext.BaseDirectory, "vectors")

    match Vector.load root name with
    | Ok values -> values
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The tolerance in decibels between two implementations of the same definition, the sum of their floors.
/// </summary>
/// <param name="level">The stored level in decibels.</param>
/// <returns>The allowed absolute difference in decibels.</returns>
/// <remarks>
/// The two implementations each add a floor of about -160 dB relative to the ideal fundamental, so a difference of
/// figures at level L is bounded by 10 log10 (1 + 2 * 10^((-160 - L) / 10)) plus 1e-8 dB for the transform rounding.
/// The bound is about 1e-8 dB at -40 dB, 9e-4 dB at -120 dB, and a few dB only at the floor itself, near -160 dB.
/// </remarks>
let private allowedDifference level =
    10.0 * Math.Log10(1.0 + 2.0 * Math.Pow(10.0, (-160.0 - level) / 10.0)) + 1e-8

/// <summary>
/// Whether a computed level agrees with a stored figure within the allowed difference.
/// </summary>
/// <param name="computed">The level the measure produced, in decibels.</param>
/// <param name="stored">The stored figure, in decibels.</param>
/// <returns>True when the difference is within the allowed tolerance.</returns>
let private agrees computed stored = abs (computed - stored) <= allowedDifference stored

/// <summary>
/// The violation of a tolerance check, or nothing when two levels agree.
/// </summary>
/// <param name="name">The figure's name for the report.</param>
/// <param name="computed">The level the measure produced.</param>
/// <param name="stored">The stored figure.</param>
/// <returns>The description of the violation, or an empty list when it agrees.</returns>
let private levelViolation name computed stored =
    match agrees computed stored with
    | true -> []
    | false -> [ $"{name}: computed {computed} dB, stored {stored} dB, allowed {allowedDifference stored} dB" ]

/// <summary>
/// The amplitude of a planted tone at a level in decibels relative to the ideal fundamental, a = sqrt(2 P1 10^(level / 10)).
/// </summary>
/// <param name="level">The planted level in decibels relative to P1.</param>
/// <returns>The peak amplitude of the tone.</returns>
let private toneAmplitude level =
    Math.Sqrt(2.0 * idealFundamental * Math.Pow(10.0, level / 10.0))

/// <summary>
/// A reference signal with a steady tone added in double, a sin(2 pi (position n / 16384) + phase).
/// </summary>
/// <param name="reference">The reference samples.</param>
/// <param name="position">The position of the tone in bins.</param>
/// <param name="level">The planted level in decibels relative to P1.</param>
/// <param name="phase">The phase of the tone in radians.</param>
/// <returns>The reference plus the tone, in double.</returns>
let private plantSteady reference position level phase =
    let amplitude = toneAmplitude level

    Array.init (Array.length reference) (fun index ->
        let angle = twoPi * (position * float index / float windowLength) + phase
        reference[index] + amplitude * Math.Sin angle)

/// <summary>
/// A reference signal with a chirp added in double, a sin(2 pi (f_a n + (f_b - f_a) n^2 / (2 n_s)) + phase).
/// </summary>
/// <param name="reference">The reference samples.</param>
/// <param name="startFrequency">The chirp's start frequency in cycles per sample.</param>
/// <param name="endFrequency">The chirp's end frequency in cycles per sample.</param>
/// <param name="level">The planted level in decibels relative to P1.</param>
/// <param name="phase">The phase of the chirp in radians.</param>
/// <returns>The reference plus the chirp, in double.</returns>
let private plantChirp reference startFrequency endFrequency level phase =
    let amplitude = toneAmplitude level
    let count = float (Array.length reference)

    Array.init (Array.length reference) (fun index ->
        let n = float index
        let instantaneous = startFrequency * n + (endFrequency - startFrequency) * n * n / (2.0 * count)
        reference[index] + amplitude * Math.Sin(twoPi * instantaneous + phase))

/// <summary>
/// The upper bound on the error of a planted steady level against its stored floor.
/// </summary>
/// <param name="phi">The stored floor of the reference in decibels.</param>
/// <param name="level">The planted level in decibels.</param>
/// <returns>The upper bound on the error, in decibels, including the 1e-9 dB offset.</returns>
let private steadyUpperError phi level =
    10.0 * Math.Log10(1.0 + Math.Pow(10.0, (phi - level) / 10.0)) + 1e-9

/// <summary>
/// The violation of a planted steady level's section 8 bounds, or nothing when it lies within them.
/// </summary>
/// <param name="name">The figure's name for the report.</param>
/// <param name="computed">The measured level in decibels relative to the ideal fundamental.</param>
/// <param name="level">The planted level in decibels relative to the ideal fundamental.</param>
/// <param name="upper">The upper bound on the error, in decibels.</param>
/// <returns>The violation description, or an empty list when the error lies in the section 8 bounds.</returns>
let private plantedLevelViolation name computed level upper =
    let error = computed - level

    match error >= -1e-9 && error <= upper with
    | true -> []
    | false -> [ $"{name}: planted error {error} dB is outside [-1e-9, {upper}] dB" ]

/// <summary>
/// The error bound of a planted chirp in decibels for a span length.
/// </summary>
/// <param name="spanLength">The number of samples of the span: the reference length for the total, or the frame length for the largest.</param>
/// <param name="startFrequency">The chirp's start frequency in cycles per sample.</param>
/// <param name="endFrequency">The chirp's end frequency in cycles per sample.</param>
/// <returns>The absolute error bound in decibels.</returns>
let private chirpBound spanLength startFrequency endFrequency =
    let omegaMin = twoPi * min startFrequency endFrequency
    10.0 * Math.Log10(1.0 + 1.0 / (float spanLength * abs (Math.Sin omegaMin)))

/// <summary>
/// The violation of a planted chirp's section 8 error bound, or nothing when it lies within it.
/// </summary>
/// <param name="name">The figure's name for the report.</param>
/// <param name="computed">The measured level in decibels relative to the ideal fundamental.</param>
/// <param name="level">The planted level in decibels relative to the ideal fundamental.</param>
/// <param name="bound">The allowed absolute error in decibels.</param>
/// <returns>The violation description, or an empty list when the absolute error is within the bound.</returns>
let private chirpViolation name computed level bound =
    let error = computed - level

    match abs error <= bound with
    | true -> []
    | false -> [ $"{name}: planted error {error} dB exceeds {bound} dB" ]

/// <summary>
/// The rows of the planted-steady and planted-sweep checks that violate their stored figures or the section 8 bounds, for a given variant.
/// </summary>
/// <param name="variant">The variant of the bin measure under test.</param>
/// <returns>A description of each violating row, empty when every row passes.</returns>
let private plantedViolations variant =
    let steadyReference = loadVector "shapes/alias/signal-steady-reference"
    let steadyRows = rows 9 "shapes/alias/planted-steady"

    let steadyViolations =
        [ for index in 0 .. Array.length steadyRows - 1 do
              let row = Array.item index steadyRows
              let position = Array.item 0 row
              let level = Array.item 1 row
              let phase = Array.item 2 row
              let planted = plantSteady steadyReference position level phase
              let levels = binLevelsWith variant SawTone steadyIncrement planted
              yield! levelViolation $"planted-steady row {index} A_tot" levels.Total (Array.item 3 row)
              yield! levelViolation $"planted-steady row {index} A_max" levels.Largest (Array.item 4 row)
              let upper = steadyUpperError (Array.item 6 row) level
              yield! plantedLevelViolation $"planted-steady row {index} A_tot" levels.Total level upper
              yield! plantedLevelViolation $"planted-steady row {index} A_max" levels.Largest level upper ]

    let sweepReference = loadVector "shapes/alias/signal-sweep-reference"
    let sweepRows = rows 8 "shapes/alias/planted-sweep"

    let sweepViolations =
        [ for index in 0 .. Array.length sweepRows - 1 do
              let row = Array.item index sweepRows
              let startFrequency = Array.item 0 row
              let endFrequency = Array.item 1 row
              let level = Array.item 2 row
              let phase = Array.item 3 row
              let planted = plantChirp sweepReference startFrequency endFrequency level phase
              let levels = differenceLevels SawTone sweepReference planted
              yield! levelViolation $"planted-sweep row {index} D_tot" levels.Total (Array.item 4 row)
              yield! levelViolation $"planted-sweep row {index} D_max" levels.Largest (Array.item 5 row)
              let totalBound = chirpBound (Array.length sweepReference) startFrequency endFrequency
              let maxBound = chirpBound frameLength startFrequency endFrequency
              yield! chirpViolation $"planted-sweep row {index} D_tot" levels.Total level totalBound
              yield! chirpViolation $"planted-sweep row {index} D_max" levels.Largest level maxBound ]

    steadyViolations @ sweepViolations

/// <summary>
/// The distance in bins from a position to the nearest wanted harmonic of a saw at an increment.
/// </summary>
/// <param name="inc">The positive phase increment of the pitch.</param>
/// <param name="position">The position in bins.</param>
/// <returns>The smallest absolute distance in bins to any wanted harmonic position, DC included.</returns>
let private nearestWantedDistance inc position =
    let largest = int (2147483647UL / uint64 inc)

    [ 0 .. largest ]
    |> List.map (fun harmonic -> abs (position - float (uint64 harmonic * uint64 inc) / 262144.0))
    |> List.min

/// <summary>
/// The base results of the four stored signals against the stored figures, by the bin and difference measures.
/// </summary>
/// <remarks>
/// The tolerance between the F# and Python implementations of the same definition is the sum of their floors:
/// |computed - stored| &lt;= 10 log10 (1 + 2 * 10^((-160 - level) / 10)) + 1e-8 dB, where level is the stored
/// figure. The bound is about 1e-8 dB at -40 dB, 9e-4 dB at -120 dB, and a few dB only at the floor itself, near
/// -160 dB. The bound was fixed before the test was run. The reference rows' difference columns are the self
/// difference stored as -400, so only the naive rows are compared by the difference measure.
/// </remarks>
[<Fact>]
let ``the base results agree with the stored figures`` () =
    let steadyReference = loadVector "shapes/alias/signal-steady-reference"
    let steadyNaive = loadVector "shapes/alias/signal-steady-naive"
    let sweepReference = loadVector "shapes/alias/signal-sweep-reference"
    let sweepNaive = loadVector "shapes/alias/signal-sweep-naive"
    let baseRows = rows 9 "shapes/alias/results-base"
    let referenceRow = Array.item 0 baseRows
    let naiveRow = Array.item 1 baseRows
    let sweepNaiveRow = Array.item 3 baseRows
    same 89872191.0 (Array.item 6 referenceRow)
    let referenceLevels = binLevels SawTone steadyIncrement steadyReference
    let naiveLevels = binLevels SawTone steadyIncrement steadyNaive
    let steadyDifference = differenceLevels SawTone steadyReference steadyNaive
    let sweepDifference = differenceLevels SawTone sweepReference sweepNaive

    let violations =
        [ yield! levelViolation "base row 0 A_tot" referenceLevels.Total (Array.item 1 referenceRow)
          yield! levelViolation "base row 0 A_max" referenceLevels.Largest (Array.item 2 referenceRow)
          yield! levelViolation "base row 1 A_tot" naiveLevels.Total (Array.item 1 naiveRow)
          yield! levelViolation "base row 1 A_max" naiveLevels.Largest (Array.item 2 naiveRow)
          yield! levelViolation "base row 1 D_tot" steadyDifference.Total (Array.item 3 naiveRow)
          yield! levelViolation "base row 1 D_max" steadyDifference.Largest (Array.item 4 naiveRow)
          yield! levelViolation "base row 3 D_tot" sweepDifference.Total (Array.item 3 sweepNaiveRow)
          yield! levelViolation "base row 3 D_max" sweepDifference.Largest (Array.item 4 sweepNaiveRow) ]

    same [] violations

/// <summary>
/// The planted aliases on the stored signals are read at their planted level within the section 8 bounds and the stored figures.
/// </summary>
/// <remarks>
/// The stored comparisons use the same fixed tolerance as the base test: the sum of the two implementations' floors,
/// 10 log10 (1 + 2 * 10^((-160 - level) / 10)) + 1e-8 dB, fixed before the test was run.
/// </remarks>
[<Fact>]
let ``the planted aliases on the stored signals are read within the section 8 bounds`` () =
    same [] (plantedViolations standard)

/// <summary>
/// The planted aliases on a float32 saw rendering are read as the sum of the rendering's own alias power and the planted power within 0.01 dB.
/// </summary>
[<Fact>]
let ``the planted aliases on a float32 rendering are read as the power sum within 0.01 dB`` () =
    let rendered = fst (blockOf BandLimitedSaw ByLanes (heldSteps steadyIncrement) (Phase.ofSteps 0x12345679u) 0L windowLength)
    let renderedDouble = Array.map float rendered
    let baseLevels = binLevels SawTone steadyIncrement renderedDouble

    let violations =
        [ for position in float32Positions do
              for level in float32Levels do
                  let amplitude = toneAmplitude level

                  let planted =
                      Array.init windowLength (fun index ->
                          let angle = twoPi * (position * float index / float windowLength) + plantedPhase
                          float (float32 (renderedDouble[index] + amplitude * Math.Sin angle)))

                  let measured = binLevels SawTone steadyIncrement planted
                  let expected = 10.0 * Math.Log10(Math.Pow(10.0, baseLevels.Total / 10.0) + Math.Pow(10.0, level / 10.0))
                  if abs (measured.Total - expected) > 0.01 then
                      yield $"position {position} level {level}: computed {measured.Total} dB, expected {expected} dB" ]

    let farFromWanted =
        float32Positions |> List.forall (fun position -> nearestWantedDistance steadyIncrement position >= 15.0)

    same true farFromWanted
    same [] violations

/// <summary>
/// The planted-aliases check refuses each planted wrong answer: a wider half-width, twice the decibel factor, a rectangular window and every bin wanted.
/// </summary>
[<Fact>]
let ``the planted-aliases check refuses each planted wrong answer`` () =
    let mutants =
        [ "half-width 14", { standard with HalfWidth = 14 }
          "half-width 40", { standard with HalfWidth = 40 }
          "twice the decibel factor", { standard with DecibelFactor = 20.0 }
          "rectangular window", { standard with Window = Array.create windowLength 1.0 }
          "every bin wanted", { standard with HalfWidth = 9000 } ]

    for name, variant in mutants do
        same (name, false) (name, (plantedViolations variant).IsEmpty)

/// <summary>
/// The exact reference of the steady saw has a total below -150 dB, and a zero signal has no alias power.
/// </summary>
[<Fact>]
let ``the reference has a total below -150 dB and a zero signal has no alias power`` () =
    let reference = loadVector "shapes/alias/signal-steady-reference"
    let referenceLevels = binLevels SawTone steadyIncrement reference
    same true (referenceLevels.Total < -150.0)
    let silentLevels = binLevels SawTone steadyIncrement (Array.create windowLength 0.0)
    same Double.NegativeInfinity silentLevels.Total

let private band16 = { Rate = 48000; EdgeHertz = 16000 }

let private band20 = { Rate = 48000; EdgeHertz = 20000 }

let private bands = [ band16; band20 ]

let private windowCoefficientList =
    [ 0.27105140069342
      0.43329793923448
      0.21812299954311
      0.06592544638803
      0.01081174209837
      0.00077658482522
      0.00001388721735 ]

let private centreBinFraction =
    let first = List.head windowCoefficientList
    let rest = List.tail windowCoefficientList |> List.sumBy (fun value -> value * value)
    first * first / (first * first + rest / 2.0)

/// <summary>
/// The sum in decibels of several levels added as powers.
/// </summary>
/// <param name="levels">The levels in decibels.</param>
/// <returns>The level of the sum of their powers, in decibels.</returns>
let private powerSum levels =
    10.0 * Math.Log10(levels |> List.sumBy (fun level -> Math.Pow(10.0, level / 10.0)))

/// <summary>
/// The state of a planted tone against a band edge: its whole lobe inside, its whole lobe above, or astride.
/// </summary>
type private Lobe =
    | InsideBand
    | AboveBand
    | AstrideEdge

/// <summary>
/// Where a lobe of the given half-width margin lies against an edge bin.
/// </summary>
/// <param name="margin">The half-width of the lobe in bins, with any extra allowance for a moving tone.</param>
/// <param name="edge">The edge bin.</param>
/// <param name="low">The lowest position of the tone in bins.</param>
/// <param name="high">The highest position of the tone in bins.</param>
/// <returns>Whether the tone is inside the band, above it, or astride the edge.</returns>
let private lobeAgainst margin edge low high =
    match high + margin <= float edge, low - margin > float edge with
    | true, _ -> InsideBand
    | false, true -> AboveBand
    | false, false -> AstrideEdge

/// <summary>
/// The violation of an astride reading against its closed-form level, the floor adding in amplitude: the worst case whatever the phase of the cross term.
/// </summary>
/// <param name="name">The figure's name for the report.</param>
/// <param name="computed">The measured level in decibels.</param>
/// <param name="closed">The closed-form level of the counted part of the tone in decibels.</param>
/// <param name="floor">The stored band floor in decibels.</param>
/// <returns>The violation description, or an empty list when the reading lies within the amplitude-sum bounds.</returns>
let private astrideViolation name computed closed floor =
    let ratio = Math.Pow(10.0, (floor - closed) / 20.0)
    let lower = 20.0 * Math.Log10(1.0 - ratio) - 1e-9
    let upper = 20.0 * Math.Log10(1.0 + ratio) + 1e-9
    let error = computed - closed

    match error >= lower && error <= upper with
    | true -> []
    | false -> [ $"{name}: astride error {error} dB is outside [{lower}, {upper}] dB" ]

/// <summary>
/// The violations of one band's planted-tone figures against the specification's section 11.3 and the stored reading.
/// </summary>
/// <param name="name">The row's name for the report.</param>
/// <param name="band">The band.</param>
/// <param name="position">The planted position in bins.</param>
/// <param name="level">The planted level in decibels.</param>
/// <param name="floor">The stored band floor in decibels.</param>
/// <param name="stored">The stored total and largest.</param>
/// <param name="computed">The computed total and largest.</param>
/// <returns>The violations, empty when the reading agrees with the stored figures and lies within the stated statements.</returns>
let private plantedBandViolations name band position level floor stored computed =
    let edge = edgeBin windowLength band
    let upper = steadyUpperError floor level
    let storedTotal, storedLargest = stored

    let agreement =
        levelViolation $"{name} total" computed.Total storedTotal
        @ levelViolation $"{name} largest" computed.Largest storedLargest

    let statement =
        match lobeAgainst 7.0 edge position position with
        | InsideBand ->
            plantedLevelViolation $"{name} total" computed.Total level upper
            @ plantedLevelViolation $"{name} largest" computed.Largest level upper
        | AboveBand ->
            match computed.Total <= floor + 3.0 && computed.Largest <= floor + 3.0 with
            | true -> []
            | false -> [ $"{name}: a tone above the band reads {computed.Total} dB, above the floor {floor} dB plus 3" ]
        | AstrideEdge ->
            match position - float edge with
            | 0.5 ->
                astrideViolation $"{name} total" computed.Total (level - 10.0 * Math.Log10 2.0) floor
                @ astrideViolation $"{name} largest" computed.Largest (level - 10.0 * Math.Log10 2.0) floor
            | 0.0 ->
                let expected = level + 10.0 * Math.Log10((1.0 + centreBinFraction) / 2.0)

                astrideViolation $"{name} total" computed.Total expected floor
                @ astrideViolation $"{name} largest" computed.Largest expected floor
            | _ ->
                match computed.Total >= floor - 3.0 && computed.Total <= level + upper with
                | true -> []
                | false -> [ $"{name}: an astride tone reads {computed.Total} dB, outside [{floor - 3.0}, {level + upper}]" ]

    agreement @ statement

/// <summary>
/// The violations of the band figures of every planted steady tone, of the four stored base signals and of the high saw, for a variant.
/// </summary>
/// <param name="variant">The variant of the bin measure under test.</param>
/// <returns>A description of each violation, empty when everything agrees.</returns>
let private bandViolations variant =
    let steadyReference = loadVector "shapes/alias/signal-steady-reference"
    let steadyNaive = loadVector "shapes/alias/signal-steady-naive"
    let highNaive = loadVector "shapes/alias/signal-high-naive"
    let baseRows = rows 15 "shapes/alias/band-base"

    let baseCase name tone inc signal row =
        let levels = binBandLevelsWith variant bands tone inc signal

        levelViolation $"{name} A_tot 16k" (List.item 0 levels).Total (Array.item 2 row)
        @ levelViolation $"{name} A_max 16k" (List.item 0 levels).Largest (Array.item 3 row)
        @ levelViolation $"{name} A_tot 20k" (List.item 1 levels).Total (Array.item 4 row)
        @ levelViolation $"{name} A_max 20k" (List.item 1 levels).Largest (Array.item 5 row)

    let baseViolations =
        baseCase "band-base row 0" SawTone steadyIncrement steadyReference (Array.item 0 baseRows)
        @ baseCase "band-base row 1" SawTone steadyIncrement steadyNaive (Array.item 1 baseRows)
        @ baseCase "band-base row 4" SawTone (uint32 (Array.item 14 (Array.item 4 baseRows))) highNaive (Array.item 4 baseRows)

    let plantedRows = rows 11 "shapes/alias/band-planted"

    let plantedViolations =
        [ for index in 0 .. Array.length plantedRows - 1 do
              let row = Array.item index plantedRows
              let position = Array.item 0 row
              let level = Array.item 1 row
              let planted = plantSteady steadyReference position level (Array.item 2 row)
              let levels = binBandLevelsWith variant bands SawTone steadyIncrement planted

              yield!
                  plantedBandViolations
                      $"band-planted row {index} 16k"
                      band16
                      position
                      level
                      (Array.item 7 row)
                      (Array.item 3 row, Array.item 4 row)
                      (List.item 0 levels)

              yield!
                  plantedBandViolations
                      $"band-planted row {index} 20k"
                      band20
                      position
                      level
                      (Array.item 8 row)
                      (Array.item 5 row, Array.item 6 row)
                      (List.item 1 levels) ]

    baseViolations @ plantedViolations

/// <summary>
/// The edge bins of the bands follow from the integer arithmetic for the rates and edges of the specification.
/// </summary>
[<Fact>]
let ``the edge bins follow the integer arithmetic of section 11.1`` () =
    let edgeAt length rate edge = edgeBin length { Rate = rate; EdgeHertz = edge }

    same
        [ 5461; 6826; 5944; 7430; 2730; 3413; 8192; 8192; 170; 213; 256 ]
        [ edgeAt windowLength 48000 16000
          edgeAt windowLength 48000 20000
          edgeAt windowLength 44100 16000
          edgeAt windowLength 44100 20000
          edgeAt windowLength 96000 16000
          edgeAt windowLength 96000 20000
          edgeAt windowLength 32000 20000
          edgeAt windowLength 32000 16000
          edgeAt frameLength 48000 16000
          edgeAt frameLength 48000 20000
          edgeAt frameLength 32000 20000 ]

/// <summary>
/// The band figures with an edge at or above half the rate equal the full-band figures exactly.
/// </summary>
[<Fact>]
let ``a band edge at or above half the rate gives the full-band figures exactly`` () =
    let naive = loadVector "shapes/alias/signal-steady-naive"
    let reference = loadVector "shapes/alias/signal-steady-reference"

    for signal in [ naive; reference ] do
        let full = binLevels SawTone steadyIncrement signal

        let whole =
            binBandLevels
                [ { Rate = 32000; EdgeHertz = 20000 }; { Rate = 48000; EdgeHertz = 24000 }; { Rate = 48000; EdgeHertz = 30000 } ]
                SawTone
                steadyIncrement
                signal

        for levels in whole do
            same (full.Total, full.Largest) (levels.Total, levels.Largest)

/// <summary>
/// The band figures of the base signals, the high saw and every planted tone agree with the stored figures and the section 11.3 statements.
/// </summary>
[<Fact>]
let ``the band figures of the stored signals and planted tones are read within the stated statements`` () =
    same [] (bandViolations standard)

/// <summary>
/// The band figures are the band's share of the full-band figures: never larger, and the 16 kHz figure never above the 20 kHz one.
/// </summary>
[<Fact>]
let ``the band figures never exceed the next wider band or the full band`` () =
    let steadyNaive = loadVector "shapes/alias/signal-steady-naive"
    let highNaive = loadVector "shapes/alias/signal-high-naive"
    let highIncrement = uint32 (Array.item 14 (Array.item 4 (rows 15 "shapes/alias/band-base")))

    let violations =
        [ for name, inc, signal in [ "steady", steadyIncrement, steadyNaive; "high", highIncrement, highNaive ] do
              let full = binLevels SawTone inc signal

              match binBandLevels bands SawTone inc signal with
              | [ narrow; wide ] ->
                  if not (narrow.Total <= wide.Total && wide.Total <= full.Total) then
                      yield $"{name}: totals {narrow.Total}, {wide.Total}, {full.Total} are not in order"

                  if not (narrow.Largest <= wide.Largest && wide.Largest <= full.Largest) then
                      yield $"{name}: largest {narrow.Largest}, {wide.Largest}, {full.Largest} are not in order"
              | other -> yield $"{name}: {List.length other} band figures instead of two" ]

    same [] violations

/// <summary>
/// The high saw has its fundamental above 16 kHz and below 20 kHz, so that the reference power not being restricted to the band is visible.
/// </summary>
[<Fact>]
let ``the high saw has its fundamental above the narrow band and inside the wide one`` () =
    let increment = Array.item 14 (Array.item 4 (rows 15 "shapes/alias/band-base"))
    let hertz = increment * 48000.0 / 4294967296.0
    same (true, true) (hertz > 16000.0, hertz < 20000.0)

/// <summary>
/// The band measure refuses each planted wrong answer: the edge one bin above or below, the band taken from the wrong end, a wanted lobe counted in the band, and the reference power restricted to the band.
/// </summary>
[<Fact>]
let ``the band checks refuse each planted wrong answer`` () =
    let mutants =
        [ "the edge one bin above", { standard with Fault = EdgeOneBinAbove }
          "the edge one bin below", { standard with Fault = EdgeOneBinBelow }
          "the band taken from the wrong end", { standard with Fault = FromTheTop }
          "a wanted lobe counted in the band", { standard with Fault = WantedCounted }
          "the reference power restricted to the band", { standard with Fault = ReferenceInBand }
          "half-width 14", { standard with HalfWidth = 14 }
          "twice the decibel factor", { standard with DecibelFactor = 20.0 } ]

    for name, variant in mutants do
        same (name, false) (name, (bandViolations variant).IsEmpty)

/// <summary>
/// The planted aliases on a float32 saw rendering are read in each band as the sum of the rendering's own band power and the planted power when the tone is inside it.
/// </summary>
[<Fact>]
let ``a float32 rendering reads in each band as the power sum within 0.01 dB`` () =
    let rendered = fst (blockOf BandLimitedSaw ByLanes (heldSteps steadyIncrement) (Phase.ofSteps 0x12345679u) 0L windowLength)
    let renderedDouble = Array.map float rendered
    let baseLevels = binBandLevels bands SawTone steadyIncrement renderedDouble

    let violations =
        [ for position in float32Positions do
              for level in float32Levels do
                  let amplitude = toneAmplitude level

                  let planted =
                      Array.init windowLength (fun index ->
                          let angle = twoPi * (position * float index / float windowLength) + plantedPhase
                          float (float32 (renderedDouble[index] + amplitude * Math.Sin angle)))

                  let measured = binBandLevels bands SawTone steadyIncrement planted

                  for band, before, after in List.zip3 bands baseLevels measured do
                      let edge = edgeBin windowLength band

                      let expected =
                          match lobeAgainst 7.0 edge position position with
                          | InsideBand -> powerSum [ before.Total; level ]
                          | AboveBand -> before.Total
                          | AstrideEdge -> nan

                      if abs (after.Total - expected) > 0.01 then
                          yield $"position {position} level {level} edge {band.EdgeHertz}: computed {after.Total} dB, expected {expected} dB" ]

    same [] violations

let private periodicLines =
    [ 20, -58.0, 0.9
      50, -50.0, 0.3
      120, -60.0, 1.1
      341, -70.0, 0.7
      342, -45.0, 2.0
      426, -55.0, 0.2
      427, -48.0, 1.3
      500, -52.0, 2.5 ]

let private periodicDivisor = 1023

let private periodicLength = 2 * periodicDivisor

let private periodicSignal =
    Array.init periodicLength (fun index ->
        periodicLines
        |> List.fold
            (fun sum (line, level, phase) ->
                let angle = twoPi * float ((line * index) % periodicDivisor) / float periodicDivisor + phase
                sum + toneAmplitude level * Math.Sin angle)
            0.0)

/// <summary>
/// The levels of the planted lines that lie at or below a line number.
/// </summary>
/// <param name="lastLine">The highest line number counted.</param>
/// <returns>The levels in decibels of the lines up to it.</returns>
let private levelsUpTo lastLine =
    periodicLines |> List.filter (fun (line, _, _) -> line <= lastLine) |> List.map (fun (_, level, _) -> level)

/// <summary>
/// The exact-divisor band figures equal the closed forms of the planted lines, a line exactly at the edge belongs to the band, and a whole-rate band equals the time-domain total.
/// </summary>
[<Fact>]
let ``the lines of a hand-built periodic difference are read in each band by the closed form`` () =
    let silence = Array.create periodicLength 0.0
    let measure band = periodicBandLevels SawTone band periodicDivisor silence periodicSignal
    let narrow = measure band16
    let wide = measure band20
    let whole = measure { Rate = 48000; EdgeHertz = 24000 }
    let timeDomain = differenceLevels SawTone silence periodicSignal
    let within expected computed = abs (computed - expected) <= 1e-9

    let results = rows 8 "shapes/alias/band-periodic-results"
    let stored = Array.item 0 results

    same
        [ true; true; true; true; true; true; true ]
        [ within (powerSum (levelsUpTo 341)) narrow.Total
          within (List.max (levelsUpTo 341)) narrow.Largest
          within (powerSum (levelsUpTo 426)) wide.Total
          within (List.max (levelsUpTo 426)) wide.Largest
          within (powerSum (levelsUpTo 511)) whole.Total
          within timeDomain.Total whole.Total
          within (List.max (levelsUpTo 511)) whole.Largest ]

    same [] (levelViolation "stored D_tot 16k" narrow.Total (Array.item 2 stored))
    same [] (levelViolation "stored D_max 16k" narrow.Largest (Array.item 3 stored))
    same [] (levelViolation "stored D_tot 20k" wide.Total (Array.item 4 stored))
    same [] (levelViolation "stored D_max 20k" wide.Largest (Array.item 5 stored))
    same [] (levelViolation "stored full total" whole.Total (Array.item 6 stored))
    same (341.0, 426.0) (Array.item 0 stored, Array.item 1 stored)

/// <summary>
/// The band over the lines excludes the line just above the edge: moving the edge below line 341 drops that line exactly.
/// </summary>
[<Fact>]
let ``a line exactly at the edge belongs to the band and the next line does not`` () =
    let silence = Array.create periodicLength 0.0
    let below = periodicBandLevels SawTone { Rate = 48000; EdgeHertz = 15999 } periodicDivisor silence periodicSignal
    let at = periodicBandLevels SawTone { Rate = 48000; EdgeHertz = 16000 } periodicDivisor silence periodicSignal
    let after = periodicBandLevels SawTone { Rate = 48000; EdgeHertz = 16046 } periodicDivisor silence periodicSignal
    let afterNext = periodicBandLevels SawTone { Rate = 48000; EdgeHertz = 16047 } periodicDivisor silence periodicSignal
    let within expected computed = abs (computed - expected) <= 1e-9

    same
        [ true; true; true; true ]
        [ within (powerSum (levelsUpTo 340)) below.Total
          within (powerSum (levelsUpTo 341)) at.Total
          within (powerSum (levelsUpTo 341)) after.Total
          within (powerSum (levelsUpTo 342)) afterNext.Total ]

/// <summary>
/// The band's frames' power over a whole-rate band equals the windowed mean square of the frame, computed by hand.
/// </summary>
[<Fact>]
let ``the frame band power over the whole rate equals the windowed mean square`` () =
    let reference = loadVector "shapes/alias/signal-sweep-reference"
    let planted = plantChirp reference 0.06 0.2 -60.0 plantedPhase
    let whole = frameBandLevels SawTone { Rate = 48000; EdgeHertz = 24000 } reference planted
    let window = sevenTermWindow frameLength
    let windowEnergy = window |> Array.sumBy (fun value -> value * value)
    let frames = Array.length reference / frameLength

    let framePower frame =
        let weighted =
            Array.init frameLength (fun index ->
                let position = frame * frameLength + index
                let difference = planted[position] - reference[position]
                window[index] * window[index] * difference * difference)

        Array.sum weighted / windowEnergy

    let powers = Array.init frames framePower
    let expectedTotal = 10.0 * Math.Log10(Array.average powers / idealFundamental)
    let expectedLargest = 10.0 * Math.Log10(Array.max powers / idealFundamental)
    same (true, true) (abs (whole.Total - expectedTotal) <= 1e-9, abs (whole.Largest - expectedLargest) <= 1e-9)

/// <summary>
/// The violations of the band figures of the planted chirps against the stored readings and the statements of section 11.5.
/// </summary>
/// <returns>A description of each violation, empty when every planted chirp is read within them.</returns>
let private chirpBandViolations () =
    let reference = loadVector "shapes/alias/signal-sweep-reference"
    let chirpRows = rows 8 "shapes/alias/band-planted-sweep"

    [ for index in 0 .. Array.length chirpRows - 1 do
          let row = Array.item index chirpRows
          let startFrequency = Array.item 0 row
          let endFrequency = Array.item 1 row
          let level = Array.item 2 row
          let planted = plantChirp reference startFrequency endFrequency level (Array.item 3 row)
          let low = 512.0 * min startFrequency endFrequency
          let high = 512.0 * max startFrequency endFrequency
          let bound = chirpBound frameLength startFrequency endFrequency

          for band, totalColumn in [ band16, 4; band20, 6 ] do
              let name = $"band-planted-sweep row {index} {band.EdgeHertz}"
              let levels = frameBandLevels SawTone band reference planted
              yield! levelViolation $"{name} D_tot" levels.Total (Array.item totalColumn row)
              yield! levelViolation $"{name} D_max" levels.Largest (Array.item (totalColumn + 1) row)
              let edge = edgeBin frameLength band

              match lobeAgainst 9.0 edge low high with
              | InsideBand ->
                  yield! chirpViolation $"{name} D_tot" levels.Total level bound
                  yield! chirpViolation $"{name} D_max" levels.Largest level bound
              | AboveBand ->
                  if levels.Total > level - 150.0 || levels.Largest > level - 150.0 then
                      yield $"{name}: a chirp above the band reads {levels.Total} and {levels.Largest} dB, above {level - 150.0}"
              | AstrideEdge ->
                  let centre frame = startFrequency + (endFrequency - startFrequency) * float (frame * frameLength + frameLength / 2) / float (Array.length reference)
                  let inside limit = [ 0 .. Array.length reference / frameLength - 1 ] |> List.filter (fun frame -> centre frame <= limit / 512.0) |> List.length
                  let frames = float (Array.length reference / frameLength)
                  let lower = float (inside (float edge - 9.0)) / frames
                  let upper = float (inside (float edge + 9.0)) / frames

                  if levels.Largest < levels.Total || levels.Largest > level + bound then
                      yield $"{name} D_max: {levels.Largest} dB is outside [{levels.Total}, {level + bound}]"

                  if lower > 0.0 && levels.Total < level + 10.0 * Math.Log10 lower - 0.03 then
                      yield $"{name} D_tot: {levels.Total} dB is below the bracket from fraction {lower}"

                  if levels.Total > level + 10.0 * Math.Log10 upper + 0.03 then
                      yield $"{name} D_tot: {levels.Total} dB is above the bracket to fraction {upper}" ]

/// <summary>
/// The planted chirps of the sweep are read in each band as stored, wholly inside within the chirp bound, wholly above 150 dB below the level, and across the edge within the bracket of their time in band.
/// </summary>
[<Fact>]
let ``the planted chirps are read in each band within the statements of section 11.5`` () = same [] (chirpBandViolations ())

/// <summary>
/// The base signals' frame figures in each band agree with the stored figures, and a reference against itself has no difference in any band.
/// </summary>
[<Fact>]
let ``the frame band figures of the base signals agree with the stored figures`` () =
    let baseRows = rows 15 "shapes/alias/band-base"
    let steadyReference = loadVector "shapes/alias/signal-steady-reference"
    let steadyNaive = loadVector "shapes/alias/signal-steady-naive"
    let sweepReference = loadVector "shapes/alias/signal-sweep-reference"
    let sweepNaive = loadVector "shapes/alias/signal-sweep-naive"
    let highReference = loadVector "shapes/alias/signal-high-reference"
    let highNaive = loadVector "shapes/alias/signal-high-naive"

    let case name reference signal row =
        let narrow = frameBandLevels SawTone band16 reference signal
        let wide = frameBandLevels SawTone band20 reference signal

        levelViolation $"{name} D_tot 16k" narrow.Total (Array.item 10 row)
        @ levelViolation $"{name} D_max 16k" narrow.Largest (Array.item 11 row)
        @ levelViolation $"{name} D_tot 20k" wide.Total (Array.item 12 row)
        @ levelViolation $"{name} D_max 20k" wide.Largest (Array.item 13 row)

    let selfDifference = frameBandLevels SawTone band16 steadyReference steadyReference

    same
        []
        (case "row 1" steadyReference steadyNaive (Array.item 1 baseRows)
         @ case "row 3" sweepReference sweepNaive (Array.item 3 baseRows)
         @ case "row 4" highReference highNaive (Array.item 4 baseRows))

    same (Double.NegativeInfinity, Double.NegativeInfinity) (selfDifference.Total, selfDifference.Largest)

let private oddHarmonicAmplitudes = [ 1 .. 2 .. 23 ]

let private oddSignal =
    Array.init windowLength (fun index ->
        oddHarmonicAmplitudes
        |> List.sumBy (fun harmonic ->
            let step = twoPi * float harmonic * float steadyIncrement / 4294967296.0
            Math.Cos(step * float index) / float (harmonic * harmonic)))

/// <summary>
/// The amplitude of a planted tone at a level in decibels relative to a reference power, a = sqrt(2 P 10^(level / 10)).
/// </summary>
/// <param name="power">The reference power.</param>
/// <param name="level">The planted level in decibels relative to the reference power.</param>
/// <returns>The peak amplitude of the tone.</returns>
let private amplitudeAt power level =
    Math.Sqrt(2.0 * power * Math.Pow(10.0, level / 10.0))

/// <summary>
/// A signal of odd harmonics only has total and largest alias levels below -150 dB with OddHarmonicTone.
/// </summary>
[<Fact>]
let ``a signal of odd harmonics only has total and largest alias levels below -150 dB with OddHarmonicTone`` () =
    let levels = binLevels (OddHarmonicTone 0.5) steadyIncrement oddSignal
    same true (levels.Total < -150.0)
    same true (levels.Largest < -150.0)

/// <summary>
/// A planted alias cosine on the odd-harmonic signal is read at its level within the section 8 bounds for two levels.
/// </summary>
[<Fact>]
let ``a planted alias cosine on the odd-harmonic signal is read at its level within the section 8 bounds`` () =
    let baseLevels = binLevels (OddHarmonicTone 0.5) steadyIncrement oddSignal

    let violations =
        [ for level in [ -60.0; -100.0 ] do
              let amplitude = amplitudeAt 0.5 level

              let planted =
                  Array.init windowLength (fun index ->
                      let angle = twoPi * (2500.5 * float index / float windowLength) + plantedPhase
                      oddSignal[index] + amplitude * Math.Cos angle)

              let measured = binLevels (OddHarmonicTone 0.5) steadyIncrement planted
              let upper = steadyUpperError baseLevels.Total level
              yield! plantedLevelViolation $"planted odd-harmonic tone at level {level} total" measured.Total level upper
              yield! plantedLevelViolation $"planted odd-harmonic tone at level {level} largest" measured.Largest level upper ]

    same [] violations

/// <summary>
/// An even harmonic is counted as an alias by OddHarmonicTone at the level its power gives and as wanted by SawTone.
/// </summary>
[<Fact>]
let ``an even harmonic is counted as an alias by OddHarmonicTone and as wanted by SawTone`` () =
    let amplitude = 0.001
    let power = amplitude * amplitude / 2.0
    let level = 10.0 * Math.Log10(power / 0.5)

    let violations =
        [ for harmonic in [ 2; 4 ] do
              let signal =
                  Array.init windowLength (fun index ->
                      let step = twoPi * float harmonic * float steadyIncrement / 4294967296.0
                      amplitude * Math.Cos(step * float index))

              let odd = binLevels (OddHarmonicTone 0.5) steadyIncrement signal
              let saw = binLevels SawTone steadyIncrement signal
              let oddTotalError = odd.Total - level
              let oddLargestError = odd.Largest - level

              if oddTotalError < -1e-9 || oddTotalError > 1e-9 then
                  yield $"harmonic {harmonic}: OddHarmonicTone total {odd.Total} dB differs from {level} dB"

              if oddLargestError < -1e-9 || oddLargestError > 1e-9 then
                  yield $"harmonic {harmonic}: OddHarmonicTone largest {odd.Largest} dB differs from {level} dB"

              if saw.Total >= -150.0 || saw.Largest >= -150.0 then
                  yield $"harmonic {harmonic}: SawTone reads {saw.Total} and {saw.Largest} dB" ]

    same [] violations

/// <summary>
/// fundamentalPower of OddHarmonicTone returns the power given to it.
/// </summary>
[<Fact>]
let ``fundamentalPower of OddHarmonicTone returns the power given to it`` () =
    for power in [ 0.125; 0.5; 2.0 ] do
        same power (fundamentalPower (OddHarmonicTone power))
