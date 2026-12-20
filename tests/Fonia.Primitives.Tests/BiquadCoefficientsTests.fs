module Fonia.Primitives.Tests.BiquadCoefficientsTests

open System
open System.IO
open System.Numerics
open System.Security.Cryptography
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by the check or by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private kinds =
    [ (fun cutOff quality _ -> Lowpass(cutOff, quality))
      (fun cutOff quality _ -> Highpass(cutOff, quality))
      (fun cutOff quality _ -> BandpassSkirt(cutOff, quality))
      (fun cutOff quality _ -> BandpassPeak(cutOff, quality))
      (fun cutOff quality _ -> Notch(cutOff, quality))
      (fun cutOff quality _ -> Allpass(cutOff, quality))
      (fun cutOff quality gainDb -> Peaking(cutOff, quality, gainDb))
      (fun cutOff _ gainDb -> Lowshelf(cutOff, gainDb))
      (fun cutOff _ gainDb -> Highshelf(cutOff, gainDb)) ]

/// <summary>
/// A sample rate that must be accepted.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error fault -> failwith $"the rate {hertz} was refused: %A{fault}"

let private fortyEight = rateOf 48000

/// <summary>
/// The coefficients of a request that must be accepted.
/// </summary>
/// <param name="rate">The sample rate.</param>
/// <param name="kind">The maker of the response from a cut-off, a quality and a gain; a kind takes what it carries.</param>
/// <param name="cutOff">The cut-off in hertz.</param>
/// <param name="quality">The quality.</param>
/// <param name="gainDb">The gain in decibels.</param>
/// <returns>The coefficients.</returns>
let private accepted rate kind cutOff quality gainDb =
    match BiquadCoefficients.make rate (kind cutOff quality gainDb) with
    | Ok coefficients -> coefficients
    | Error faults -> failwith $"%A{kind cutOff quality gainDb} was refused: %A{faults}"

/// <summary>
/// The five coefficients as an array, in the order b0, b1, b2, a1, a2.
/// </summary>
/// <param name="coefficients">The coefficients.</param>
/// <returns>The five numbers.</returns>
let private fiveOf coefficients =
    [| coefficients.B0; coefficients.B1; coefficients.B2; coefficients.A1; coefficients.A2 |]

/// <summary>
/// The bit patterns of numbers, so that a comparison is bit for bit.
/// </summary>
/// <param name="numbers">The numbers.</param>
/// <returns>Their patterns.</returns>
let private patternsOf numbers = Array.map BitConverter.DoubleToInt64Bits numbers

/// <summary>
/// The SHA-256 of numbers as little-endian binary64 patterns, in lower-case hexadecimal.
/// </summary>
/// <param name="numbers">The numbers.</param>
/// <returns>The hash.</returns>
let private hashOfDoubles numbers =
    let bytes = Array.zeroCreate (8 * Array.length numbers)

    numbers
    |> Array.iteri (fun index value -> BitConverter.TryWriteBytes(Span<byte>(bytes, 8 * index, 8), BitConverter.DoubleToInt64Bits value) |> ignore)

    Convert.ToHexStringLower(SHA256.HashData bytes)

let private coefficientBounds =
    [|
          [| 3.867e-09; 7.734e-09; 3.867e-09; 9.485e-08; 7.939e-08 |]
          [| 1.901e-07; 3.802e-07; 1.901e-07; 8.077e-07; 4.724e-08 |]
          [| 4.356e-08; 8.712e-08; 4.356e-08; 9.485e-08; 7.939e-08 |]
          [| 2.137e-07; 4.275e-07; 2.137e-07; 8.077e-07; 4.724e-08 |]
          [| 2.807e-08; 1.000e-12; 2.807e-08; 9.485e-08; 7.939e-08 |]
          [| 7.086e-08; 1.000e-12; 7.086e-08; 8.077e-07; 4.724e-08 |]
          [| 3.969e-08; 1.000e-12; 3.969e-08; 9.485e-08; 7.939e-08 |]
          [| 2.362e-08; 1.000e-12; 2.362e-08; 8.077e-07; 4.724e-08 |]
          [| 3.969e-08; 9.485e-08; 3.969e-08; 9.485e-08; 7.939e-08 |]
          [| 2.362e-08; 8.077e-07; 2.362e-08; 8.077e-07; 4.724e-08 |]
          [| 7.939e-08; 9.485e-08; 1.000e-12; 9.485e-08; 7.939e-08 |]
          [| 4.724e-08; 8.077e-07; 1.000e-12; 8.077e-07; 4.724e-08 |]
          [| 5.806e-08; 9.259e-08; 9.954e-08; 9.259e-08; 7.669e-08 |]
          [| 6.248e-08; 7.699e-07; 5.747e-08; 7.699e-07; 1.200e-07 |]
          [| 3.178e-08; 9.485e-08; 8.229e-08; 9.189e-08; 7.904e-08 |]
          [| 1.863e-07; 4.399e-07; 1.317e-07; 7.153e-07; 4.268e-08 |]
          [| 5.951e-07; 1.275e-06; 6.619e-07; 1.288e-07; 1.044e-07 |]
          [| 1.859e-07; 3.826e-07; 2.712e-08; 6.143e-07; 1.655e-07 |]
    |]

/// <summary>
/// Where a stated gain is read.
/// </summary>
type private Point =
    | AtZero
    | AtCentre
    | AtHalfRate

/// <summary>
/// The gains the cookbook states for a kind, worked out by hand, in the order the analysis lists them.
/// </summary>
/// <param name="kind">The response with its parameters.</param>
/// <returns>The points and the stated response there: a complex number, or for the midpoint of a shelf a magnitude.</returns>
/// <remarks>
/// Low-pass one at zero, nothing at half the rate; high-pass the reverse; band-pass with skirt gain Q at the centre and
/// nothing at either end; band-pass of peak 1 at the centre; the notch one at both ends and nothing at the centre; the
/// all-pass one at both ends and minus one at the centre (a phase of pi); the peaking filter 10^(dB/20) at the centre and one
/// at both ends; the low shelf 10^(dB/20) at zero, one at half the rate; the high shelf the reverse; both shelves 10^(dB/40)
/// at the centre, half the decibels (the shelf at its midpoint). The gains at 0 and pi hold for the cookbook's formulas
/// whatever g is, which is why the nominal centre is used for the point and the corners of (g, A) move the filter instead.
/// </remarks>
let private statedGains kind =
    let gainDb =
        match kind with
        | Peaking(_, _, gain)
        | Lowshelf(_, gain)
        | Highshelf(_, gain) -> gain
        | Lowpass _
        | Highpass _
        | BandpassSkirt _
        | BandpassPeak _
        | Notch _
        | Allpass _ -> 0.0

    let quality =
        match kind with
        | BandpassSkirt(_, q) -> q
        | Lowpass _
        | Highpass _
        | BandpassPeak _
        | Notch _
        | Allpass _
        | Peaking _
        | Lowshelf _
        | Highshelf _ -> 0.0

    let full = Math.Pow(10.0, gainDb / 20.0)
    let half = Math.Pow(10.0, gainDb / 40.0)

    match kind with
    | Lowpass _ -> [ AtZero, 1.0; AtHalfRate, 0.0 ]
    | Highpass _ -> [ AtZero, 0.0; AtHalfRate, 1.0 ]
    | BandpassSkirt _ -> [ AtZero, 0.0; AtCentre, quality; AtHalfRate, 0.0 ]
    | BandpassPeak _ -> [ AtZero, 0.0; AtCentre, 1.0; AtHalfRate, 0.0 ]
    | Notch _ -> [ AtZero, 1.0; AtCentre, 0.0; AtHalfRate, 1.0 ]
    | Allpass _ -> [ AtZero, 1.0; AtCentre, -1.0; AtHalfRate, 1.0 ]
    | Peaking _ -> [ AtZero, 1.0; AtCentre, full; AtHalfRate, 1.0 ]
    | Lowshelf _ -> [ AtZero, full; AtHalfRate, 1.0; AtCentre, half ]
    | Highshelf _ -> [ AtZero, 1.0; AtHalfRate, full; AtCentre, half ]

let private gainBounds =
    [|
          [| 3.192e-10; 8.227e-13 |]
          [| 4.673e-12; 1.252e-12 |]
          [| 1.915e-10; 1.371e-12 |]
          [| 2.804e-12; 2.086e-12 |]
          [| 1.915e-10; 5.177e-07; 8.227e-13 |]
          [| 2.804e-12; 9.608e-06; 1.252e-12 |]
          [| 1.915e-10; 7.321e-07; 8.227e-13 |]
          [| 2.804e-12; 3.203e-06; 1.252e-12 |]
          [| 3.192e-10; 7.320e-07; 1.371e-12 |]
          [| 4.673e-12; 3.203e-06; 2.086e-12 |]
          [| 3.192e-10; 1.464e-06; 1.371e-12 |]
          [| 4.673e-12; 6.405e-06; 2.086e-12 |]
          [| 3.113e-10; 1.197e-06; 1.337e-12 |]
          [| 5.097e-12; 1.236e-06; 2.275e-12 |]
          [| 6.108e-07; 1.351e-12; 7.021e-07 |]
          [| 1.158e-07; 3.717e-12; 4.000e-07 |]
          [| 2.299e-10; 6.102e-07; 7.020e-07 |]
          [| 9.378e-12; 1.158e-07; 4.000e-07 |]
    |]

/// <summary>
/// The response of a biquad at an angular frequency, z = exp(-j omega), in double complex numbers.
/// </summary>
/// <param name="coefficients">The coefficients.</param>
/// <param name="omega">The angular frequency in radians per sample.</param>
/// <returns>The response.</returns>
let private responseAt coefficients omega =
    let z = Complex.FromPolarCoordinates(1.0, -omega)
    (Complex(coefficients.B0, 0.0) + coefficients.B1 * z + coefficients.B2 * z * z) / (Complex.One + coefficients.A1 * z + coefficients.A2 * z * z)

/// <summary>
/// Every coefficient of the eighteen stored rows is within its analysed bound of the engine's.
/// </summary>
/// <remarks>
/// The bounds are the table `coefficientBounds`, rows as the stored vector and columns b0, b1, b2, a1, a2.
/// Written before the first run, by `python tools/hashes/filter_hashes.py bounds-coefficients`, which uses only the
/// reference's formulas (50 digits) and the inputs' error bounds below. The engine forms q = fl32(f0 / fs), g = the tangent
/// kernel at q widened, A = the power kernel at fl32((dB / 40) log2 10) widened, then sin w0 = 2g / (1 + g^2), cos w0 =
/// (1 - g^2) / (1 + g^2) and the cookbook's formulas in float64. Its distance from the stored double (the correctly rounded
/// cookbook value) has two sources. (1) The relative error of g: the narrowing of q (2^-24 of q, carried to g by d ln tan(pi
/// q) / d ln q = 2 pi q / sin(2 pi q), 1.003 for set a and 1.275 for set b) and the tangent kernel's analysed 3.84 units in
/// the last place (CONTRACTS, P1.S11), a unit being at most 2^-23 of the value: 5.18e-7 for set a, 5.34e-7 for set b. (2)
/// The relative error of A: the narrowing of the exponent (2^-24 of x, carried by ln 2 times |x|) and the power kernel's 1.11
/// units (its test's pin): 1.53e-7 for set a (6 dB), 1.63e-7 for set b (-9 dB). Every coefficient is a smooth function of
/// (g, A); the bound is the largest distance from the nominal value over the nine points (g (1 + e1), A (1 + e2)) with e1 in
/// {-eg, 0, eg} and e2 in {-ea, 0, ea}, in 50 digits, plus 1e-12 for the float64 arithmetic of both sides (about 25
/// operations of at most 2^-53 on intermediates of at most 25, and the reference's own rounding). The second-order term
/// (about 100 times the square of 5e-7) is below that 1e-12. The sin w0 and cos w0 identities are algebraic: the unit circle
/// is kept whatever g is, so the error is a shift of the cut-off, not a change of the shape. A coefficient that is exactly zero
/// in the cookbook (b1 of a band-pass) is exactly zero in the engine and is held to the 1e-12 alone. A planted fault that
/// each row names is in the exam sheet.
/// </remarks>
[<Fact>]
let ``the cookbook coefficients are within their analysed bounds of the eighteen stored rows`` () =
    let stored = rows 8 "filters/biquad-coefficients"
    same 18 stored.Length

    stored
    |> Array.iteri (fun index row ->
        let kind = kinds[index / 2]
        let coefficients = accepted fortyEight kind row[0] row[1] row[2] |> fiveOf

        for position in 0..4 do
            let distance = abs (coefficients[position] - row[3 + position])

            if not (distance <= coefficientBounds[index][position]) then
                Assert.Fail $"%A{kind row[0] row[1] row[2]} row {index} coefficient {position}: the engine gives {coefficients[position]}, the store {row[3 + position]}, the distance {distance} is above {coefficientBounds[index][position]}")

/// <summary>
/// The stated gains at zero, at the centre and at half the rate are those of the cookbook within their analysed bounds.
/// </summary>
/// <remarks>
/// The bounds are the table `gainBounds`, in the order of statedGains.
/// Written before the first run, by `python tools/hashes/filter_hashes.py bounds-gains`. For each point the bound is the
/// largest distance, over the nine (g, A) corners of the coefficient bounds, of the response at the nominal frequency from the
/// stated value (the magnitude for a shelf's midpoint), plus the effect of 1e-12 on each coefficient, (3e-12 + |H| 2e-12) /
/// |denominator|, which is the part that dominates at zero and half the rate: the gain there is exact for any g, and the
/// float64 formation and evaluation alone remain, amplified by a denominator as small as 1.7e-3 (the low-pass of set a at
/// zero). At the centre the corners shift the cut-off by up to 5.3e-7 and the resonance of a quality of 3 reads it as a gain.
/// </remarks>
[<Fact>]
let ``the stated gains at zero, at the centre and at half the rate are reproduced within their analysed bounds`` () =
    let stored = rows 8 "filters/biquad-coefficients"

    stored
    |> Array.iteri (fun index row ->
        let kind = kinds[index / 2] row[0] row[1] row[2]
        let coefficients = accepted fortyEight kinds[index / 2] row[0] row[1] row[2]
        let centre = 2.0 * Math.PI * row[0] / 48000.0
        let stated = statedGains kind
        same gainBounds[index].Length stated.Length

        stated
        |> List.iteri (fun position (point, expected) ->
            let omega =
                match point with
                | AtZero -> 0.0
                | AtCentre -> centre
                | AtHalfRate -> Math.PI

            let response = responseAt coefficients omega
            let isMidpoint =
                match kind with
                | Lowshelf _
                | Highshelf _ -> point = AtCentre
                | Lowpass _
                | Highpass _
                | BandpassSkirt _
                | BandpassPeak _
                | Notch _
                | Allpass _
                | Peaking _ -> false

            let distance =
                match isMidpoint with
                | true -> abs (response.Magnitude - expected)
                | false -> (response - Complex(expected, 0.0)).Magnitude

            if not (distance <= gainBounds[index][position]) then
                Assert.Fail $"%A{kind} row {index} at {point}: the response is {response}, stated {expected}, the distance {distance} is above {gainBounds[index][position]}"))

/// <summary>
/// The stored hash of the coefficients is given bit for bit for both parameter sets and for the edges of every range.
/// </summary>
/// <remarks>
/// The hash is of the request file `biquad-coefficients.input` (binary64: the rate, then kind, cut-off, quality and gain of
/// each request) and was made by `tools/hashes/filter_hashes.py`, an evaluation in explicit float32 and float64 that shares
/// no code with the engine. Its first eighteen requests are the stored rows' parameters; the others are a cut-off of zero
/// and of 0.45 of the rate for every kind, the least and greatest quality for the seven kinds that read it, and the two
/// limits of the gain for the three that read it.
/// </remarks>
[<Fact>]
let ``the coefficients of the stored requests give their stored hash bit for bit`` () =
    let directory = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")
    let bytes = File.ReadAllBytes(Path.Combine(directory, "biquad-coefficients.input"))
    let values = Array.init (bytes.Length / 8) (fun index -> BitConverter.ToDouble(bytes, 8 * index))
    let rate = rateOf (int values[0])
    let requests = values |> Array.skip 1 |> Array.chunkBySize 4
    same 56 requests.Length
    let stored = rows 8 "filters/biquad-coefficients"

    stored
    |> Array.iteri (fun index row -> same [| float index / 2.0 |> floor; row[0]; row[1]; row[2] |] requests[index])

    let produced =
        requests
        |> Array.collect (fun request -> accepted rate kinds[int request[0]] request[1] request[2] request[3] |> fiveOf)

    let expected = (File.ReadAllText(Path.Combine(directory, "biquad-coefficients.sha256"))).Trim()
    same expected (hashOfDoubles produced)

/// <summary>
/// At a cut-off of zero the low-pass is two integrators and every coefficient is the exact value the cookbook gives.
/// </summary>
[<Fact>]
let ``at a cut-off of zero the low-pass has the coefficients of two integrators exactly`` () =
    let coefficients = accepted fortyEight kinds[0] 0.0 0.7071067811865476 0.0
    same [| 0.0; 0.0; 0.0; -2.0; 1.0 |] (fiveOf coefficients)

/// <summary>
/// The low shelf of set b is the slope form at S = 1 and not the quality form of the cookbook (PITFALLS T-001): it is far
/// from the form with alpha = sin(w0) / (2 Q) at Q = 3 that the reference's other kinds use.
/// </summary>
/// <remarks>
/// The quality form's a2 is worked out by hand here from the cookbook in double with the platform's sine, A = 10^(-9/40)
/// and alpha = sin(w0) / 6; the engine's a2 is the slope form's. The test requires them to differ by more than 1e-3, four orders of
/// magnitude above the analysed bound of the coefficient (1e-7).
/// </remarks>
[<Fact>]
let ``the low shelf of set b is not the quality form`` () =
    let w0 = 2.0 * Math.PI * 9000.0 / 48000.0
    let a = Math.Pow(10.0, -9.0 / 40.0)
    let alpha = sin w0 / 6.0
    let root = 2.0 * sqrt a * alpha
    let plus, minus = a + 1.0, a - 1.0
    let qualityForm = (plus + minus * cos w0 - root) / (plus + minus * cos w0 + root)
    let engine = (accepted fortyEight kinds[7] 9000.0 3.0 -9.0).A2

    if not (abs (engine - qualityForm) > 1.0e-3) then
        Assert.Fail $"the engine's a2 {engine} is within 1e-3 of the quality form {qualityForm}"

/// <summary>
/// At a gain of zero decibels the amplitude is exactly one and the peaking filter and both shelves have numerator equal to
/// denominator: b0 is one and b1, b2 are a1, a2, bit for bit, worked out by hand from the cookbook.
/// </summary>
[<Fact>]
let ``at a gain of zero decibels the three kinds with a gain are the identity exactly`` () =
    for kind in List.skip 6 kinds do
        for cutOff in [ 0.0; 100.0; 1000.0; 9000.0; 21600.0 ] do
            let c = accepted fortyEight kind cutOff 1.5 0.0
            same (patternsOf [| 1.0; c.A1; c.A2 |]) (patternsOf [| c.B0; c.B1; c.B2 |])

/// <summary>
/// The seven kinds that carry a quality read it: a new quality changes the second denominator coefficient.
/// </summary>
[<Fact>]
let ``the seven kinds that read the quality change with it`` () =
    for kind in List.take 7 kinds do
        let first = accepted fortyEight kind 1000.0 1.0 6.0
        let second = accepted fortyEight kind 1000.0 2.0 6.0

        if first.A2 = second.A2 then
            Assert.Fail $"%A{kind 1000.0 1.0 6.0} gives the same a2 at a quality of 1 and of 2"

/// <summary>
/// The place of a kind in the stored order, by a match that names every case so that a tenth case breaks the build.
/// </summary>
/// <param name="kind">The response.</param>
/// <returns>The place from zero.</returns>
let private placeOf kind =
    match kind with
    | Lowpass _ -> 0
    | Highpass _ -> 1
    | BandpassSkirt _ -> 2
    | BandpassPeak _ -> 3
    | Notch _ -> 4
    | Allpass _ -> 5
    | Peaking _ -> 6
    | Lowshelf _ -> 7
    | Highshelf _ -> 8

/// <summary>
/// The nine kinds are the nine cases of the union, in the order of the stored rows.
/// </summary>
[<Fact>]
let ``the nine kinds are the nine cases of the union in the order of the stored rows`` () =
    same [ 0; 1; 2; 3; 4; 5; 6; 7; 8 ] (kinds |> List.map (fun kind -> placeOf (kind 1000.0 1.0 1.0)))

/// <summary>
/// The cut-off's range is closed at zero and at 0.45 of the rate, at the rates of the stored sets and at another.
/// </summary>
[<Fact>]
let ``a cut-off from zero to 0.45 of the rate is accepted at any rate`` () =
    for hertz in [ 8000; 44100; 48000; 96000; 192000 ] do
        let rate = rateOf hertz
        let highest = 0.45 * float hertz

        for kind in kinds do
            accepted rate kind 0.0 1.0 1.0 |> ignore
            accepted rate kind highest 1.0 1.0 |> ignore
            accepted rate kind (highest / 2.0) 1.0 1.0 |> ignore

/// <summary>
/// A cut-off outside the range, and the numbers that are not one, give a typed error that carries the highest cut-off.
/// </summary>
[<Fact>]
let ``a cut-off above the range, below zero or not a number is refused with the highest cut-off`` () =
    let highest = 0.45 * 48000.0

    let beyond =
        [ Math.BitIncrement highest
          highest + 1.0
          24000.0
          1.0e300
          -1.0
          -1.0e-300
          Double.NaN
          Double.PositiveInfinity
          Double.NegativeInfinity ]

    for kind in kinds do
        for cutOff in beyond do
            match BiquadCoefficients.make fortyEight (kind cutOff 1.0 1.0) with
            | Error [ CutOffOutsideRange(given, limit) ] ->
                same (BitConverter.DoubleToInt64Bits cutOff) (BitConverter.DoubleToInt64Bits given)
                same highest limit
            | other -> Assert.Fail $"%A{kind cutOff 1.0 1.0} gave %A{other}"

/// <summary>
/// A quality outside its range or not a number is refused with the range by the seven kinds that carry one.
/// </summary>
[<Fact>]
let ``a quality outside its range is refused with the range by the kinds that read it`` () =
    let least, greatest = BiquadCoefficients.leastQuality, BiquadCoefficients.greatestQuality
    same 0.001 least
    same 1000.0 greatest
    let beyond = [ Math.BitDecrement least; 0.0; -1.0; Math.BitIncrement greatest; 1.0e300; Double.NaN; Double.PositiveInfinity; Double.NegativeInfinity ]

    for kind in List.take 7 kinds do
        accepted fortyEight kind 1000.0 least 1.0 |> ignore
        accepted fortyEight kind 1000.0 greatest 1.0 |> ignore

        for quality in beyond do
            match BiquadCoefficients.make fortyEight (kind 1000.0 quality 1.0) with
            | Error [ QualityOutsideRange(given, low, high) ] ->
                same (BitConverter.DoubleToInt64Bits quality) (BitConverter.DoubleToInt64Bits given)
                same (least, greatest) (low, high)
            | other -> Assert.Fail $"%A{kind 1000.0 quality 1.0} gave %A{other}"

/// <summary>
/// A gain beyond the limit or not a number is refused with the limit by the three kinds that carry one.
/// </summary>
[<Fact>]
let ``a gain beyond the limit is refused with the limit by the kinds that read it`` () =
    let limit = BiquadCoefficients.gainLimit
    same 120.0 limit
    let beyond = [ Math.BitIncrement limit; -(Math.BitIncrement limit); 1000.0; 1.0e300; Double.NaN; Double.PositiveInfinity; Double.NegativeInfinity ]

    for kind in List.skip 6 kinds do
        accepted fortyEight kind 1000.0 1.0 limit |> ignore
        accepted fortyEight kind 1000.0 1.0 -limit |> ignore

        for gain in beyond do
            match BiquadCoefficients.make fortyEight (kind 1000.0 1.0 gain) with
            | Error [ GainOutsideRange(given, bound) ] ->
                same (BitConverter.DoubleToInt64Bits gain) (BitConverter.DoubleToInt64Bits given)
                same limit bound
            | other -> Assert.Fail $"%A{kind 1000.0 1.0 gain} gave %A{other}"

/// <summary>
/// Every refusal is reported, in the order cut-off, quality, gain, and only for what the kind reads.
/// </summary>
[<Fact>]
let ``every refusal is reported in the order cut-off, quality, gain and only for what the kind reads`` () =
    let faultsOf kind =
        match BiquadCoefficients.make fortyEight (kind -5.0 0.0 500.0) with
        | Ok _ -> failwith $"%A{kind -5.0 0.0 500.0} accepted three faults"
        | Error faults -> faults

    let names =
        faultsOf kinds[6]
        |> List.map (function
            | CutOffOutsideRange _ -> "cut-off"
            | QualityOutsideRange _ -> "quality"
            | GainOutsideRange _ -> "gain")

    same [ "cut-off"; "quality"; "gain" ] names
    same 2 (List.length (faultsOf kinds[0]))
    same 2 (List.length (faultsOf kinds[7]))

    match faultsOf kinds[0] with
    | [ CutOffOutsideRange _; QualityOutsideRange _ ] -> ()
    | other -> Assert.Fail $"a low-pass gave %A{other}"

    match faultsOf kinds[8] with
    | [ CutOffOutsideRange _; GainOutsideRange _ ] -> ()
    | other -> Assert.Fail $"a high shelf gave %A{other}"

let private anyRequest =
    let kind = Gen.elements kinds
    let cutOff = Gen.choose (1000, 21600000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)
    let quality = Gen.choose (1, 1000000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)
    let gain = Gen.choose (-120000, 120000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)
    Gen.zip (Gen.zip kind cutOff) (Gen.zip quality gain)

/// <summary>
/// Any request inside the ranges gives finite coefficients whose two poles are inside the unit circle (the Jury conditions).
/// </summary>
[<Property(MaxTest = 1000)>]
let ``any request in the ranges gives finite coefficients with both poles inside the unit circle`` () =
    Prop.forAll (Arb.fromGen anyRequest) (fun ((kind, cutOff), (quality, gain)) ->
        let coefficients = accepted fortyEight kind cutOff quality gain

        let finite = fiveOf coefficients |> Array.forall Double.IsFinite
        finite && abs coefficients.A2 < 1.0 && abs coefficients.A1 < 1.0 + coefficients.A2)

/// <summary>
/// The structure the cookbook's formulas give holds bit for bit: the low-pass has b1 twice b0 and the high-pass minus twice b0, both b2 equal to
/// b0; the band-passes have no b1 and b2 minus b0; the notch has b0 equal to b2 and b1 equal to a1; the all-pass has b0 equal
/// to a2, b1 equal to a1 and b2 exactly one; the peaking filter has b1 equal to a1.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the structure of each kind holds bit for bit`` () =
    let holds kind c =
        match kind with
        | Lowpass _ -> c.B1 = 2.0 * c.B0 && c.B2 = c.B0
        | Highpass _ -> c.B1 = -2.0 * c.B0 && c.B2 = c.B0
        | BandpassSkirt _
        | BandpassPeak _ -> c.B1 = 0.0 && c.B2 = -c.B0
        | Notch _ -> c.B0 = c.B2 && c.B1 = c.A1
        | Allpass _ -> c.B0 = c.A2 && c.B1 = c.A1 && c.B2 = 1.0
        | Peaking _ -> c.B1 = c.A1
        | Lowshelf _
        | Highshelf _ -> true

    Prop.forAll (Arb.fromGen anyRequest) (fun ((kind, cutOff), (quality, gain)) -> holds (kind cutOff quality gain) (accepted fortyEight kind cutOff quality gain))

/// <summary>
/// The same request gives the same bits on every call, and the cut-off of a rate is the same ratio at any rate.
/// </summary>
[<Property(MaxTest = 300)>]
let ``the coefficients depend on the ratio of cut-off to rate alone and are the same on every call`` () =
    Prop.forAll (Arb.fromGen anyRequest) (fun ((kind, cutOff), (quality, gain)) ->
        let again = patternsOf (fiveOf (accepted fortyEight kind cutOff quality gain)) = patternsOf (fiveOf (accepted fortyEight kind cutOff quality gain))
        let doubled = patternsOf (fiveOf (accepted (rateOf 96000) kind (cutOff * 2.0) quality gain)) = patternsOf (fiveOf (accepted fortyEight kind cutOff quality gain))
        again && doubled)
