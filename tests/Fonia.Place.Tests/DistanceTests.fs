module Fonia.Place.Tests.DistanceTests

open System
open System.Security.Cryptography
open Xunit
open Fonia.Primitives
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// A number of metres, as a float32 with its unit.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The number in metres.</returns>
let private metresOf value = LanguagePrimitives.Float32WithMeasure<metre> value

/// <summary>
/// The distance of a number of metres, which the test knows is a distance.
/// </summary>
/// <param name="metres">The number.</param>
/// <returns>The distance.</returns>
let private separationOf metres =
    match Separation.create ((metresOf metres)) with
    | Ok separation -> separation
    | Error fault -> failwith $"{metres} was refused: %A{fault}"

/// <summary>
/// The linear model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="greatest">The greatest distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private linearOf reference greatest rolloff =
    match LinearAttenuation.create ((metresOf reference)) ((metresOf greatest)) rolloff with
    | Ok model -> LinearModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The inverse model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private inverseOf reference rolloff =
    match InverseAttenuation.create ((metresOf reference)) rolloff with
    | Ok model -> InverseModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The exponential model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private exponentialOf reference rolloff =
    match ExponentialAttenuation.create ((metresOf reference)) rolloff with
    | Ok model -> ExponentialModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The gain of a model at a number of metres.
/// </summary>
/// <param name="model">The model.</param>
/// <param name="metres">The distance, known to be accepted.</param>
/// <returns>The gain.</returns>
let private gainAt model metres = Distance.gain model (separationOf metres)

/// <summary>
/// The absolute bound of the linear model, written before any run. Each of the five float32 operations of
/// f * (c - lo) / (hi - lo) rounds by at most 2^-24 of its result (the clamp is exact), so the quotient q, at most 1
/// (the rolloff is at most one), has a relative error of at most 4 * 2^-24 and an absolute one of at most 4 * 2^-24 * q;
/// the final 1 - q rounds by at most 2^-24 of its result, at most 2^-24 * (1 - q); together at most 4 * 2^-24 = 2^-22.
/// </summary>
let private linearBound () = 4.0 * Math.Pow(2.0, -24.0)

/// <summary>
/// The relative bound of the inverse model, written before any run: max(d, ref) - ref, the product with f, the sum
/// with ref and the quotient each round by at most 2^-24 of their result; the difference, the product and the sum
/// carry 3 * 2^-24 into the denominator (the reference carries none), the quotient adds one: 4 * 2^-24 of the gain.
/// </summary>
let private inverseRelative () = 4.0 * Math.Pow(2.0, -24.0)

/// <summary>
/// The relative bound of the exponential model at one row, written before any run. With x = max(d, ref) / ref, the
/// quotient rounds by at most 2^-24, which moves log2 x by at most 1.4427 * 2^-24; BinaryLogarithm adds at most 2.2
/// units in the last place, at most 2.2 * 2^-23 of log2 x; the product y = -f * log2 x rounds by 2^-24 of y; so
/// the error of y is at most f * 1.4427 * 2^-24 + |y| * 4.5 * 2^-24 (first order). PowerOfTwo turns an error of y into a
/// relative error of at most ln 2 * that (second order below 1e-9 here) and adds 1.1 * 2^-23 of its own. Below
/// y = -126 the kernel gives zero, where the true value is at most 2^-126.
/// </summary>
/// <param name="rolloff">The rolloff factor f.</param>
/// <param name="power">The true exponent y = -f * log2 x.</param>
/// <returns>The relative bound and the absolute allowance for the flush to zero.</returns>
let private exponentialBound rolloff power =
    let error = rolloff * 1.4427 * Math.Pow(2.0, -24.0) + abs power * 4.5 * Math.Pow(2.0, -24.0)
    Math.Log 2.0 * error * (1.0 + error) + 1.1 * roundoff, Math.Pow(2.0, -126.0)

/// <summary>
/// The distances of a stored table whose gain is one, a half and so on; each row has d, d_ref, d_max, f and the gain.
/// </summary>
/// <param name="name">The stored table.</param>
/// <returns>The rows.</returns>
let private rowsOf name = table name 5

/// <summary>
/// Every row of the stored linear table, six parameter sets (reference above the greatest, equal to it, rolloff zero
/// and a greatest distance of ten thousand among them), within the analysed absolute bound plus the slope times the
/// rounding of the distance to float32 (only the doubles beside a reference or a greatest distance are rounded).
/// </summary>
[<Fact>]
let ``the linear model is within its analysed bound of the stored table`` () =
    let rows = rowsOf "panning/distance-linear"
    same true (rows.Length > 400)

    for row in rows do
        let reference, greatest, rolloff = row[1], row[2], row[3]
        let model = linearOf (float32 reference) (float32 greatest) (float32 rolloff)
        let slope = if reference = greatest then 0.0 else rolloff / abs (greatest - reference)
        let rounding = slope * abs (float (float32 row[0]) - row[0])
        within $"d={row[0]} ref={reference} max={greatest} f={rolloff}" ((linearBound ()) + rounding) (row[4]) (gainAt model (float32 row[0]))

/// <summary>
/// Every row of the stored inverse table within the analysed relative bound; where d is at or below the reference the
/// gain is exactly one, and where the reference is zero exactly zero.
/// </summary>
[<Fact>]
let ``the inverse model is within its analysed bound of the stored table`` () =
    let rows = rowsOf "panning/distance-inverse"
    same true (rows.Length > 400)

    for row in rows do
        let reference, rolloff = row[1], row[3]
        let model = inverseOf (float32 reference) (float32 rolloff)
        let gain = gainAt model (float32 row[0])

        if reference = 0.0 then
            same 0u (patternOf gain)
        elif float32 row[0] <= float32 reference then
            same 1.0f gain
        else
            let slope = rolloff / reference
            let rounding = slope * abs (float (float32 row[0]) - row[0])
            within $"d={row[0]} ref={reference} f={rolloff}" ((inverseRelative ()) * row[4] + rounding) (row[4]) gain

/// <summary>
/// Every row of the stored exponential table within the analysed bound of its own row; where d is at or below the
/// reference the gain is exactly one, and where the reference is zero exactly zero.
/// </summary>
[<Fact>]
let ``the exponential model is within its analysed bound of the stored table`` () =
    let rows = rowsOf "panning/distance-exponential"
    same true (rows.Length > 400)

    for row in rows do
        let reference, rolloff = row[1], row[3]
        let model = exponentialOf (float32 reference) (float32 rolloff)
        let gain = gainAt model (float32 row[0])

        if reference = 0.0 then
            same 0u (patternOf gain)
        elif float32 row[0] <= float32 reference then
            same 1.0f gain
        else
            let power = -rolloff * Math.Log2(row[0] / reference)
            let relative, flush = exponentialBound rolloff power
            let rounding = rolloff / reference * abs (float (float32 row[0]) - row[0])
            within $"d={row[0]} ref={reference} f={rolloff}" (relative * row[4] + flush + rounding) (row[4]) gain

/// <summary>
/// The degenerate cases by hand. Linear with the reference equal to the greatest distance: the gain is one minus the
/// rolloff at every distance (the specification's special case); with the reference above the greatest the two swap.
/// Inverse and exponential with a reference of zero: zero at every distance. A rolloff of zero: one at every distance.
/// </summary>
[<Fact>]
let ``the degenerate cases are as the specification states`` () =
    for metres in [ 0.0f; 1.0f; 3.0f; 7.5f; 100.0f ] do
        same 0.75f (gainAt (linearOf 3.0f 3.0f 0.25f) metres)
        same 0.0f (gainAt (inverseOf 0.0f 1.0f) metres)
        same 0.0f (gainAt (exponentialOf 0.0f 2.0f) metres)
        same 1.0f (gainAt (linearOf 2.0f 9.0f 0.0f) metres)
        same 1.0f (gainAt (inverseOf 2.0f 0.0f) metres)
        same 1.0f (gainAt (exponentialOf 2.0f 0.0f) metres)

    same 0.5f (gainAt (linearOf 6.0f 2.0f 1.0f) 4.0f)
    same 1.0f (gainAt (linearOf 6.0f 2.0f 1.0f) 2.0f)
    same 0.0f (gainAt (linearOf 6.0f 2.0f 1.0f) 6.0f)

/// <summary>
/// Hand values with exact results: the linear model of reference 2, greatest 10, rolloff 1 gives 1, 0.75, 0.5, 0.25, 0
/// at 2, 4, 6, 8, 10 and stays at zero beyond; the inverse model of reference 1 and rolloff 1 gives 1, 1/2, 1/3 (within
/// its bound), 1/5 at 0.5, 2, 3, 5 metres; the exponential model of reference 1 and rolloff 1 gives 1/2, 1/4, 1/8 at 2, 4, 8
/// (within the bound of the two kernels).
/// </summary>
[<Fact>]
let ``the models give their hand values`` () =
    let linear = linearOf 2.0f 10.0f 1.0f

    for metres, expected in [ 0.0f, 1.0f; 2.0f, 1.0f; 4.0f, 0.75f; 6.0f, 0.5f; 8.0f, 0.25f; 10.0f, 0.0f; 11.0f, 0.0f; 1000.0f, 0.0f ] do
        same expected (gainAt linear metres)

    let inverse = inverseOf 1.0f 1.0f

    for metres, expected in [ 0.5f, 1.0; 1.0f, 1.0; 2.0f, 0.5; 3.0f, 1.0 / 3.0; 5.0f, 0.2 ] do
        within $"inverse at {metres}" ((inverseRelative ()) * expected) expected (gainAt inverse metres)

    let exponential = exponentialOf 1.0f 1.0f

    for metres, expected in [ 0.5f, 1.0; 1.0f, 1.0; 2.0f, 0.5; 4.0f, 0.25; 8.0f, 0.125 ] do
        let relative, _ = exponentialBound 1.0 (-Math.Log2(max (float metres) 1.0))
        within $"exponential at {metres}" (relative * expected) expected (gainAt exponential metres)

/// <summary>
/// Over a sweep of distances the gain of each model is from zero to one, with no negative sign, and never rises as
/// the distance grows.
/// </summary>
[<Fact>]
let ``a gain never rises with distance and stays from zero to one`` () =
    let models =
        [ linearOf 1.0f 20.0f 1.0f
          linearOf 6.0f 2.0f 0.75f
          inverseOf 1.5f 4.0f
          inverseOf 0.0f 1.0f
          exponentialOf 2.0f 0.5f
          exponentialOf 1.5f 4.0f
          exponentialOf 0.0f 1.0f ]

    let slack = 2.0 * roundoff

    for model in models do
        let gains = Array.init 4001 (fun step -> gainAt model (float32 step / 100.0f))

        for gain in gains do
            if Single.IsNegative gain || not (gain <= 1.0f) then
                Assert.Fail $"{model} gave {gain}"

        for step in 1 .. gains.Length - 1 do
            if float gains[step] > float gains[step - 1] + slack then
                Assert.Fail $"{model} rose from {gains[step - 1]} to {gains[step]} at step {step}"

/// <summary>
/// The parameters are checked at their makers and each refusal carries the number.
/// </summary>
[<Fact>]
let ``the makers refuse a distance or a parameter out of range with the number`` () =
    let nan = metresOf Single.NaN
    let infinity = metresOf Single.PositiveInfinity
    same true (Separation.create 0.0f<metre> |> Result.isOk)
    same true (Separation.create (-0.0f<metre>) |> Result.isOk)
    same (Error(SeparationOutsideRange(-1.0f<metre>))) (Separation.create (-1.0f<metre>) |> Result.map (fun _ -> ()))
    same true (match Separation.create nan with | Error(SeparationOutsideRange metres) -> Single.IsNaN(float32 metres) | _ -> false)
    same (Error(SeparationOutsideRange infinity)) (Separation.create infinity |> Result.map (fun _ -> ()))
    same (Error(ReferenceDistanceOutsideRange -1.0f<metre>)) (LinearAttenuation.create (-1.0f<metre>) 5.0f<metre> 0.5f |> Result.map (fun _ -> ()))
    same (Error(MaximumDistanceOutsideRange 0.0f<metre>)) (LinearAttenuation.create 1.0f<metre> 0.0f<metre> 0.5f |> Result.map (fun _ -> ()))
    same (Error(MaximumDistanceOutsideRange infinity)) (LinearAttenuation.create 1.0f<metre> infinity 0.5f |> Result.map (fun _ -> ()))
    same (Error(RolloffOutsideRange 1.5f)) (LinearAttenuation.create 1.0f<metre> 5.0f<metre> 1.5f |> Result.map (fun _ -> ()))
    same (Error(RolloffOutsideRange -0.5f)) (LinearAttenuation.create 1.0f<metre> 5.0f<metre> -0.5f |> Result.map (fun _ -> ()))
    same true (LinearAttenuation.create 0.0f<metre> 5.0f<metre> 1.0f |> Result.isOk)
    same (Error(ReferenceDistanceOutsideRange infinity)) (InverseAttenuation.create infinity 1.0f |> Result.map (fun _ -> ()))
    same (Error(RolloffOutsideRange Single.PositiveInfinity)) (InverseAttenuation.create 1.0f<metre> Single.PositiveInfinity |> Result.map (fun _ -> ()))
    same true (InverseAttenuation.create 1.0f<metre> 7.5f |> Result.isOk)
    same (Error(RolloffOutsideRange -0.25f)) (ExponentialAttenuation.create 1.0f<metre> -0.25f |> Result.map (fun _ -> ()))
    same true (match ExponentialAttenuation.create nan 1.0f with | Error(ReferenceDistanceOutsideRange metres) -> Single.IsNaN(float32 metres) | _ -> false)

/// <summary>
/// The hash of the gains of the three models over the stored rows (every row of the three stored tables as float32,
/// and seeded rows) equals the hash of the independent float32 evaluation in tools/hashes/place_hashes.py. A row of
/// the stored input is five numbers: the model (0 linear, 1 inverse, 2 exponential), the reference distance, the
/// greatest distance (read by the linear model alone), the rolloff factor and the distance.
/// </summary>
[<Fact>]
let ``the gains of the models hash to the stored hash of the independent evaluation`` () =
    let rows = storedInputs "place-distance" |> Array.chunkBySize 5
    same true (rows.Length > 1500)

    let gains =
        rows
        |> Array.map (fun row ->
            let model =
                match int row[0] with
                | 0 -> linearOf row[1] row[2] row[3]
                | 1 -> inverseOf row[1] row[3]
                | _ -> exponentialOf row[1] row[3]

            gainAt model row[4])

    let bytes = gains |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-distance") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())

/// <summary>
/// The low-pass law by hand with parameters whose arithmetic is exact: open 20000 Hz, floor 500 Hz, reach 2 m, falloff
/// 0.25 per metre. Up to the reach the cut-off is the open one; at 6 m, 4 m beyond, it is 20000 / 2; at 14 m 20000 / 4;
/// at 8 m 20000 / 2.5 = 8000; far away it is held at the floor.
/// </summary>
[<Fact>]
let ``the low-pass cut-off follows its law by hand`` () =
    let law =
        match DistanceLowPass.create 20000.0<hertz> 500.0<hertz> 2.0<metre> 0.25<1/metre> with
        | Ok law -> law
        | Error fault -> failwith $"refused: %A{fault}"

    let cutOffAt metres = Distance.cutOff law (separationOf metres) / 1.0<hertz>

    for metres, expected in [ 0.0f, 20000.0; 1.0f, 20000.0; 2.0f, 20000.0; 6.0f, 10000.0; 14.0f, 5000.0; 8.0f, 8000.0; 300.0f, 500.0; 1.0e30f, 500.0 ] do
        same expected (cutOffAt metres)

/// <summary>
/// The cut-off never rises with distance, is never above the open cut-off or below the floor, and is continuous at the
/// reach (the two sides of it differ by the slope times the step).
/// </summary>
[<Fact>]
let ``the low-pass cut-off falls steadily between its open value and its floor`` () =
    let law =
        match DistanceLowPass.create 18000.0<hertz> 400.0<hertz> 1.5<metre> 0.1<1/metre> with
        | Ok law -> law
        | Error fault -> failwith $"refused: %A{fault}"

    let cutOffs = Array.init 5001 (fun step -> Distance.cutOff law (separationOf (float32 step / 10.0f)) / 1.0<hertz>)

    for index in 0 .. cutOffs.Length - 1 do
        if cutOffs[index] > 18000.0 || cutOffs[index] < 400.0 then
            Assert.Fail $"{cutOffs[index]} is outside the open cut-off and the floor"

        if index > 0 && cutOffs[index] > cutOffs[index - 1] then
            Assert.Fail $"the cut-off rose at step {index}"

    let steepest = 18000.0 * 0.1
    same true (cutOffs |> Array.pairwise |> Array.forall (fun (before, after) -> before - after <= steepest * 0.1 + 1e-9))

/// <summary>
/// The parameters of the law are checked at its maker, each refusal carrying the number.
/// </summary>
[<Fact>]
let ``the low-pass maker refuses a parameter out of range with the number`` () =
    let made openCutOff floorCutOff reach falloff =
        DistanceLowPass.create openCutOff floorCutOff reach falloff |> Result.map (fun _ -> ())

    same (Ok ()) (made 20000.0<hertz> 500.0<hertz> 0.0<metre> 0.0<1/metre>)
    same (Ok ()) (made 500.0<hertz> 500.0<hertz> 2.0<metre> 1.0<1/metre>)
    same (Error(OpenCutOffOutsideRange 0.0<hertz>)) (made 0.0<hertz> 0.0<hertz> 2.0<metre> 0.25<1/metre>)
    same (Error(FloorCutOffOutsideRange 0.0<hertz>)) (made 20000.0<hertz> 0.0<hertz> 2.0<metre> 0.25<1/metre>)
    same (Error(FloorCutOffOutsideRange 30000.0<hertz>)) (made 20000.0<hertz> 30000.0<hertz> 2.0<metre> 0.25<1/metre>)
    same (Error(ReachOutsideRange -1.0<metre>)) (made 20000.0<hertz> 500.0<hertz> -1.0<metre> 0.25<1/metre>)
    same (Error(FalloffOutsideRange -0.25<1/metre>)) (made 20000.0<hertz> 500.0<hertz> 2.0<metre> -0.25<1/metre>)
    same (Error(FalloffOutsideRange (LanguagePrimitives.FloatWithMeasure<1/metre> Double.PositiveInfinity))) (made 20000.0<hertz> 500.0<hertz> 2.0<metre> (LanguagePrimitives.FloatWithMeasure<1/metre> Double.PositiveInfinity))

/// <summary>
/// The hash of the cut-offs (their float64 bit patterns) over the stored rows equals the hash of the independent
/// float64 evaluation in tools/hashes/place_hashes.py. A row of the stored input is five float32 numbers: the open
/// cut-off, the floor, the reach, the falloff and the distance.
/// </summary>
[<Fact>]
let ``the low-pass cut-offs hash to the stored hash of the independent evaluation`` () =
    let rows = storedInputs "place-low-pass" |> Array.chunkBySize 5
    same true (rows.Length > 1500)

    let cutOffs =
        rows
        |> Array.map (fun row ->
            match DistanceLowPass.create (float row[0] * 1.0<hertz>) (float row[1] * 1.0<hertz>) (float row[2] * 1.0<metre>) (float row[3] * 1.0<1/metre>) with
            | Ok law -> Distance.cutOff law (separationOf row[4]) / 1.0<hertz>
            | Error fault -> failwith $"refused: %A{fault}")

    let bytes = cutOffs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.DoubleToUInt64Bits value))
    same (storedHash "place-low-pass") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())
