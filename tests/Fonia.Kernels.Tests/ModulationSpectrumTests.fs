module Fonia.Kernels.Tests.ModulationSpectrumTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Kernels.Tests.TableSupport

let private highest = 400

let private besselRows = rowsOf "numerics/bessel-j" 52

let private spectrumBound = 1024.0 * roundoff

/// <summary>
/// The ratio of two parts that must be accepted, or a failed test.
/// </summary>
/// <param name="carrier">The carrier's part.</param>
/// <param name="modulator">The modulator's part.</param>
/// <returns>The ratio.</returns>
let private ratioOf carrier modulator =
    match FrequencyRatio.create carrier modulator with
    | Ok ratio -> ratio
    | Error error -> failwithf "the ratio %d:%d was refused with %A" carrier modulator error

/// <summary>
/// The coefficients of the harmonics 1 to a highest harmonic, or a failed test.
/// </summary>
/// <param name="carrier">The carrier's part.</param>
/// <param name="modulator">The modulator's part.</param>
/// <param name="index">The modulation index.</param>
/// <param name="harmonics">The highest harmonic.</param>
/// <returns>The coefficients.</returns>
let private coefficientsOf carrier modulator index harmonics =
    match ModulationSpectrum.create (ratioOf carrier modulator) index harmonics with
    | Ok(ModulationSpectrum.Coefficients coefficients) -> coefficients
    | Error error -> failwithf "the spectrum %d:%d at %g was refused with %A" carrier modulator index error

/// <summary>
/// The stored value of J(n)(x) for an order from 0 to 50 at a stored argument.
/// </summary>
/// <param name="argument">The argument, one of the stored ones.</param>
/// <param name="order">The order, from 0 to 50.</param>
/// <returns>The value.</returns>
let private storedJ argument order =
    let row = besselRows |> Array.find (fun candidate -> candidate[0] = argument)
    row[1 + order]

/// <summary>
/// The two sidebands that reach a harmonic, as orders: the one at the harmonic and the one whose negative frequency
/// reflects onto it, when the frequency of either is a whole number of modulator steps from the carrier.
/// </summary>
/// <param name="carrier">The carrier's part.</param>
/// <param name="modulator">The modulator's part.</param>
/// <param name="harmonic">The harmonic.</param>
/// <returns>The orders, nought, one or two of them.</returns>
let private ordersReaching carrier modulator harmonic =
    [ harmonic - carrier; -harmonic - carrier ] |> List.filter (fun steps -> steps % modulator = 0) |> List.map (fun steps -> steps / modulator)

/// <summary>
/// Every stored coefficient of the tone at a ratio, for every stored index and every harmonic to 400, is within the
/// bound of the Bessel values it is made of.
/// </summary>
/// <param name="carrier">The carrier's part.</param>
/// <param name="modulator">The modulator's part.</param>
/// <remarks>
/// A coefficient is the sum of one to three signed values J(n)(I), each of relative error up to 128 u (S12's random-walk
/// bound) and, where the order is below the index and the function oscillates, an absolute error of up to 128 u, since
/// near a zero the error follows the operands. So the tolerance is 128 u of the coefficient and of the sum of the
/// magnitudes of the values that make it, and 128 u absolute where any of them is below the index. The magnitudes are
/// the stored Bessel values where the order is within 50 and the coefficient's own size beyond (a value of order above
/// 50 is below 1e-4 at index 30 and has no zero), and, where a value is subnormal, up to 256 spacings of 2 to the power
/// -1074 for each of at most two values.
/// </remarks>
let private matchesTable carrier modulator =
    let rows = rowsOf $"numerics/fm-partials-{carrier}-{modulator}" 401

    for row in rows do
        let index = row[0]
        let computed = coefficientsOf carrier modulator index highest

        for harmonic in 1..highest do
            let expected = row[harmonic]
            let orders = ordersReaching carrier modulator harmonic

            let scale =
                orders
                |> List.sumBy (fun order ->
                    match abs order <= 50 with
                    | true -> abs (storedJ index (abs order))
                    | false -> abs expected)

            let oscillating =
                match orders |> List.exists (fun order -> float (abs order) < index) with
                | true -> sweepBound
                | false -> 0.0

            near
                $"b({harmonic}) of {carrier}:{modulator} at index {index}"
                (sweepBound * (abs expected + scale) + oscillating + 2.0 * subnormalSlack)
                expected
                computed[harmonic - 1]

/// <summary>
/// The coefficients of 1:1 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 1 to 1 match the stored table`` () = matchesTable 1 1

/// <summary>
/// The coefficients of 1:2 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 1 to 2 match the stored table`` () = matchesTable 1 2

/// <summary>
/// The coefficients of 1:3 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 1 to 3 match the stored table`` () = matchesTable 1 3

/// <summary>
/// The coefficients of 2:1 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 2 to 1 match the stored table`` () = matchesTable 2 1

/// <summary>
/// The coefficients of 2:3 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 2 to 3 match the stored table`` () = matchesTable 2 3

/// <summary>
/// The coefficients of 3:2 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 3 to 2 match the stored table`` () = matchesTable 3 2

/// <summary>
/// The coefficients of 5:4 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 5 to 4 match the stored table`` () = matchesTable 5 4

/// <summary>
/// The coefficients of 7:5 match the stored table.
/// </summary>
[<Fact>]
let ``the coefficients of the ratio 7 to 5 match the stored table`` () = matchesTable 7 5

/// <summary>
/// At index 1 the ratio 1:1 has its carrier and its second lower sideband on the same harmonic, and the stored
/// Bessel values written out by hand give every coefficient of the first four harmonics.
/// </summary>
/// <remarks>
/// With C = M = 1 the sideband n is at the harmonic 1 + n. Harmonic 1: n = 0, and n = -2 (harmonic -1, reflected, so
/// subtracted): J0 - J(-2) = J0 - J2. Harmonic 2: n = 1 and n = -3 (harmonic -2): J1 - J(-3) = J1 + J3. Harmonic 3:
/// n = 2 and n = -4: J2 - J4. Harmonic 4: n = 3 and n = -5: J3 + J5. The sideband n = -1 is at frequency zero and
/// vanishes.
/// </remarks>
[<Fact>]
let ``reflected, coincident and zero-frequency sidebands combine as written by hand at ratio 1 to 1`` () =
    let j = storedJ 1.0
    let computed = coefficientsOf 1 1 1.0 4
    let expected = [ j 0 - j 2; j 1 + j 3; j 2 - j 4; j 3 + j 5 ]

    List.zip expected computed
    |> List.iteri (fun position (wanted, actual) -> near $"harmonic {position + 1}" (8.0 * sweepBound) wanted actual)

/// <summary>
/// At index 2 the ratio 2:1 has a sideband at frequency minus one, which reflects onto the first harmonic and
/// subtracts from the sideband that is already there.
/// </summary>
/// <remarks>
/// With C = 2, M = 1 the sideband n is at the harmonic 2 + n. Harmonic 1: n = -1 gives -J1, and n = -3 (harmonic -1,
/// reflected, subtracted) gives -J(-3) = +J3: so -J1 + J3. Harmonic 2: n = 0, and n = -4: J0 - J(-4) = J0 - J4. The
/// sideband n = -2 is at frequency zero.
/// </remarks>
[<Fact>]
let ``a negative frequency is reflected and subtracted at ratio 2 to 1`` () =
    let j = storedJ 2.0
    let computed = coefficientsOf 2 1 2.0 2
    near "harmonic 1" (8.0 * sweepBound) (-(j 1) + j 3) computed[0]
    near "harmonic 2" (8.0 * sweepBound) (j 0 - j 4) computed[1]

/// <summary>
/// The index zero gives the unmodulated carrier: one at the carrier's harmonic and nothing else.
/// </summary>
[<Fact>]
let ``the index zero gives the carrier alone`` () =
    for carrier, modulator in [ 1, 1; 1, 2; 3, 2; 7, 5 ] do
        let computed = coefficientsOf carrier modulator 0.0 20

        computed
        |> List.iteri (fun position value ->
            match position + 1 = carrier with
            | true -> same 1.0 value
            | false -> same 0.0 value)

/// <summary>
/// A ratio is reduced to lowest terms, and a part that is not positive or is beyond the limit is refused.
/// </summary>
[<Fact>]
let ``a ratio is reduced to lowest terms and refused when a part is not usable`` () =
    let partsOf ratio =
        let (FrequencyRatio.Ratio(carrier, modulator)) = ratio
        carrier, modulator

    same (Ok(1, 2)) (FrequencyRatio.create 2 4 |> Result.map partsOf)
    same (Ok(3, 2)) (FrequencyRatio.create 3 2 |> Result.map partsOf)
    same (Ok(7, 5)) (FrequencyRatio.create 14 10 |> Result.map partsOf)
    same (Ok(1, 1)) (FrequencyRatio.create 1000 1000 |> Result.map partsOf)
    same (Ok(1, 1000)) (FrequencyRatio.create 1 1000 |> Result.map partsOf)
    same (Error(RatioNotPositive(0, 1))) (FrequencyRatio.create 0 1 |> Result.map partsOf)
    same (Error(RatioNotPositive(1, 0))) (FrequencyRatio.create 1 0 |> Result.map partsOf)
    same (Error(RatioNotPositive(-3, 2))) (FrequencyRatio.create -3 2 |> Result.map partsOf)
    same (Error(RatioPartBeyondLimit(1001, 1))) (FrequencyRatio.create 1001 1 |> Result.map partsOf)
    same (Error(RatioPartBeyondLimit(1, 1001))) (FrequencyRatio.create 1 1001 |> Result.map partsOf)

/// <summary>
/// An index outside the Bessel domain and a harmonic count outside 1 to 16384 are typed errors, and the edges are
/// accepted.
/// </summary>
[<Fact>]
let ``an index or a harmonic count outside the domain is a typed error and the edges are accepted`` () =
    let ratio = ratioOf 1 1
    let outcome index harmonics = ModulationSpectrum.create ratio index harmonics |> Result.map ignore
    same (Ok()) (outcome 30.0 1)
    same (Ok()) (outcome -30.0 16384)
    same (Error(IndexRefused(ArgumentBeyondDomain 31.0))) (outcome 31.0 4)
    same (Error(IndexRefused ArgumentNotFinite)) (outcome nan 4)
    same (Error(HarmonicCountNotPositive 0)) (outcome 1.0 0)
    same (Error(HarmonicCountNotPositive -1)) (outcome 1.0 -1)
    same (Error(HarmonicCountBeyondLimit 16385)) (outcome 1.0 16385)

/// <summary>
/// The spectrum holds its index and its highest harmonic and gives one coefficient or nothing.
/// </summary>
[<Fact>]
let ``the spectrum gives back its index, its highest harmonic and one coefficient or nothing`` () =
    match ModulationSpectrum.create (ratioOf 3 2) 1.5 6 with
    | Error error -> failwithf "refused with %A" error
    | Ok spectrum ->
        same 1.5 (ModulationSpectrum.index spectrum)
        same 6 (ModulationSpectrum.highestHarmonic spectrum)
        same (ValueSome(List.item 2 (coefficientsOf 3 2 1.5 6))) (ModulationSpectrum.coefficient 3 spectrum)
        same ValueNone (ModulationSpectrum.coefficient 0 spectrum)
        same ValueNone (ModulationSpectrum.coefficient 7 spectrum)

/// <summary>
/// Where no sidebands coincide (5:3) the power of the spectrum is the same at an index and at its negative.
/// </summary>
/// <remarks>
/// J(n)(-I) = (-1)^n J(n)(I), so each sideband's coefficient changes at most in sign and no two share a harmonic: the
/// squares are unchanged, which this test checks to the spectrum bound (1024 u). Where sidebands coincide the signs
/// change the cross terms and the power differs.
/// </remarks>
[<Property>]
let ``the power of a spectrum does not change with the sign of the index`` () =
    let indices = Arb.fromGen (Gen.map (fun steps -> float steps / 1.0e5) (Gen.choose (0, 3000000)))

    Prop.forAll indices (fun index ->
        let power values = values |> List.sumBy (fun value -> value * value)
        let above = coefficientsOf 5 3 index highest
        let below = coefficientsOf 5 3 -index highest
        abs (power above - power below) <= spectrumBound)

/// <summary>
/// Where no sidebands coincide (5:3) each coefficient at the index minus I is that at I times (-1) to the power of the
/// order of the sideband that makes it, exactly.
/// </summary>
/// <remarks>
/// J(n)(-I) = (-1)^n J(n)(I) is exact in the Bessel functions, and a harmonic reached by one sideband is that
/// sideband's value added to zero, so no rounding enters. At most one sideband reaches a harmonic where the modulator
/// does not divide twice the carrier: two would give C + nM = h and C + n'M = -h, so M would divide 2C.
/// </remarks>
[<Fact>]
let ``a negative index flips the sign of the coefficients of odd sidebands and no other`` () =
    for index in [ 0.5; 2.5; 7.25; 30.0 ] do
        let above = coefficientsOf 5 3 index highest
        let below = coefficientsOf 5 3 -index highest

        for harmonic in 1..highest do
            match ordersReaching 5 3 harmonic with
            | [ order ] ->
                let sign =
                    match abs order % 2 with
                    | 1 -> -1.0
                    | _ -> 1.0

                same (sign * above[harmonic - 1]) below[harmonic - 1]
            | [] -> same 0.0 below[harmonic - 1]
            | several -> Assert.Fail $"harmonic {harmonic} is reached by the orders {several}"

let private separatedRatios =
    [ for carrier in 1..9 do
          for modulator in 1..9 do
              if
                  FrequencyRatio.create carrier modulator
                  |> Result.map (fun (FrequencyRatio.Ratio(c, m)) -> c = carrier && m = modulator && (2 * c) % m <> 0)
                  |> Result.defaultValue false
              then
                  yield carrier, modulator ]

/// <summary>
/// Whether the squares of the coefficients sum to 1 for a ratio and an index.
/// </summary>
/// <param name="carrier">The carrier's part of a separated ratio (coprime, the modulator not dividing twice the carrier).</param>
/// <param name="modulator">The modulator's part.</param>
/// <param name="index">The modulation index.</param>
/// <returns>True when the sum is within the bound of 1.</returns>
/// <remarks>
/// Where no sidebands coincide the coefficients are the J(n)(I), and the squares of J(n)(I) over all integers n sum to 1
/// (Parseval for the expansion; the sideband powers add to the power of a unit sinusoid). Each value has relative error
/// up to 128 u, so its square up to 256 u of itself, 256 u in all, and 301 positive additions up to 301 u: 557 u, taken
/// as 1024 u. Harmonics are taken to 2000, so that with a modulator part up to 9 every sideband of order up to 150 is
/// kept (at 400 the sidebands above order 43 would be cut off at the largest parts); the orders beyond 150 are left
/// out, below 1e-80 in amplitude.
/// </remarks>
let private powerIsOne carrier modulator index =
    let coefficients = coefficientsOf carrier modulator index 2000
    abs (coefficients |> List.sumBy (fun value -> value * value) |> fun power -> power - 1.0) <= spectrumBound

/// <summary>
/// Where no sidebands coincide the squares of the coefficients sum to one, at every index.
/// </summary>
[<Property>]
let ``the squares of the coefficients sum to one where no sidebands coincide`` () =
    let cases =
        Gen.zip (Gen.elements separatedRatios) (Gen.map (fun steps -> float steps / 1.0e5) (Gen.choose (-3000000, 3000000)))
        |> Arb.fromGen

    Prop.forAll cases (fun ((carrier, modulator), index) -> powerIsOne carrier modulator index)

/// <summary>
/// The same identity at every separated ratio and the pinned indices: zero, the first zero of the order 0, one, and the
/// highest index.
/// </summary>
[<Fact>]
let ``the squares of the coefficients sum to one at every separated ratio and pinned index`` () =
    for carrier, modulator in separatedRatios do
        for index in [ 0.0; 0.001; 1.0; 2.404825557695773; 10.0; 29.999999999999996; 30.0 ] do
            same true (powerIsOne carrier modulator index)

/// <summary>
/// Where sidebands coincide (the modulator divides twice the carrier) the sum of squares is not one, which the
/// identity test excludes: 1:1 at the index 1 has a power that differs from one.
/// </summary>
[<Fact>]
let ``the squares of the coefficients do not sum to one where sidebands coincide`` () =
    let power = coefficientsOf 1 1 1.0 highest |> List.sumBy (fun value -> value * value)
    same true (abs (power - 1.0) > 0.01)
