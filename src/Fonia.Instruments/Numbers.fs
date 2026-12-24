module internal Fonia.Instruments.Numbers

open System
open System.Runtime.Intrinsics
open Fonia.Instruments.Signal

let lanes = 4

let innerRate = 2.0 * sampleRate

let innerStep = 1.0 / innerRate

/// <summary>A number between nought and one that depends only on an index.</summary>
/// <param name="index">The index.</param>
/// <returns>The number.</returns>
let chance index =
    let turned = Math.Abs(sin (float index * 12.9898 + 4.1414) * 43758.5453)
    turned - floor turned

/// <summary>Numbers laid side by side in fours, with noughts after the last of them.</summary>
/// <param name="values">The numbers.</param>
/// <returns>The vectors, as many as hold the numbers.</returns>
let inFours values =
    let whole = Array.append values (Array.zeroCreate ((lanes - Array.length values % lanes) % lanes))
    Array.init (Array.length whole / lanes) (fun index -> Vector256.Create<float>(values = whole, index = index * lanes))

/// <summary>Numbers laid side by side in fours, with noughts after the last of them, in an even number of vectors.</summary>
/// <param name="values">The numbers.</param>
/// <returns>The vectors.</returns>
let inPairedFours values =
    inFours (Array.append values (Array.zeroCreate ((2 * lanes - Array.length values % (2 * lanes)) % (2 * lanes))))

/// <summary>Numbers of single precision laid side by side in eights, with noughts after the last of them.</summary>
/// <param name="values">The numbers.</param>
/// <returns>The vectors, as many as hold the numbers.</returns>
/// <remarks>A number under a million millionth is taken as nought: a product of such numbers would leave the range in which a processor is quick.</remarks>
let inEights values =
    let whole =
        Array.init ((Array.length values + 2 * lanes - 1) / (2 * lanes) * 2 * lanes) (fun index ->
            match index < Array.length values && abs (Array.get values index) > 1.0e-12 with
            | true -> float32 (Array.get values index)
            | false -> 0.0f)

    Array.init (Array.length whole / (2 * lanes)) (fun index ->
        Vector256.Create<float32>(values = whole, index = index * 2 * lanes))

/// <summary>Rounds numbers to single precision, from one vector of eight on.</summary>
/// <param name="fours">The numbers in fours.</param>
/// <param name="eights">Where they are left, in eights.</param>
/// <param name="index">The next vector of eight.</param>
let rec narrow fours eights index =
    match index < Array.length eights with
    | false -> ()
    | true ->
        Array.set eights index (Vector256.Narrow(Vector256.AsDouble(Array.get fours (2 * index)), Array.get fours (2 * index + 1)))
        narrow fours eights (index + 1)

/// <summary>Brings numbers of single precision back to double, from one vector of eight on.</summary>
/// <param name="eights">The numbers in eights.</param>
/// <param name="fours">Where they are left, in fours.</param>
/// <param name="index">The next vector of eight.</param>
let rec widen eights fours index =
    match index < Array.length eights with
    | false -> ()
    | true ->
        Array.set fours (2 * index) (Vector256.WidenLower(Vector256.AsSingle(Array.get eights index)))
        Array.set fours (2 * index + 1) (Vector256.WidenUpper(Vector256.AsSingle(Array.get eights index)))
        widen eights fours (index + 1)

/// <summary>The same number four times.</summary>
/// <param name="number">The number.</param>
/// <returns>The vector.</returns>
let alike number = Vector256.Create(1.0 * number)

/// <summary>A sum with one product more, lane by lane.</summary>
/// <param name="total">The sum so far.</param>
/// <param name="one">The first number of the product.</param>
/// <param name="other">The second.</param>
/// <returns>The sum.</returns>
let private withProduct total (one: Vector256<'number>) (other: Vector256<'number>) = total + one * other

/// <summary>The end of a sum of products, one vector at a time.</summary>
/// <param name="ones">The first numbers.</param>
/// <param name="start">The place of the first vector among them.</param>
/// <param name="others">The second numbers.</param>
/// <param name="index">The next of the second vectors.</param>
/// <param name="total">The sum so far.</param>
/// <returns>The sum.</returns>
let rec private dotEnd ones start others index total =
    match index < Array.length others with
    | false -> Vector256.Sum total
    | true -> dotEnd ones start others (index + 1) (withProduct total (Array.get ones (start + index)) (Array.get others index))

/// <summary>A sum of products, four vectors at a time.</summary>
/// <param name="ones">The first numbers.</param>
/// <param name="start">The place of the first vector among them.</param>
/// <param name="others">The second numbers.</param>
/// <param name="index">The next of the second vectors.</param>
/// <param name="one">The sum of the first vector of each four.</param>
/// <param name="two">The sum of the second.</param>
/// <param name="three">The sum of the third.</param>
/// <param name="last">The sum of the fourth.</param>
/// <returns>The sum.</returns>
let rec private dotWide ones start others index one two three last =
    match index + 3 < Array.length others with
    | false -> dotEnd ones start others index (one + two + (three + last))
    | true ->
        dotWide
            ones
            start
            others
            (index + 4)
            (withProduct one (Array.get ones (start + index)) (Array.get others index))
            (withProduct two (Array.get ones (start + index + 1)) (Array.get others (index + 1)))
            (withProduct three (Array.get ones (start + index + 2)) (Array.get others (index + 2)))
            (withProduct last (Array.get ones (start + index + 3)) (Array.get others (index + 3)))

/// <summary>The sum of the products of a stretch of numbers with others.</summary>
/// <param name="ones">The numbers the stretch is taken from.</param>
/// <param name="start">The place of its first vector.</param>
/// <param name="others">The others, as many as the stretch is long.</param>
/// <returns>The sum.</returns>
let dotFrom ones start others =
    let none = Vector256<'number>.Zero
    dotWide ones start others 0 none none none none

/// <summary>Adds a multiple of numbers to others in their place, from one vector of them on.</summary>
/// <param name="factor">The factor, in every place of a vector.</param>
/// <param name="rows">The numbers.</param>
/// <param name="target">The vectors added to, as many as there are of the numbers.</param>
/// <param name="index">The next of them.</param>
let rec pour factor rows target index =
    match index < Array.length target with
    | false -> ()
    | true ->
        Array.set target index (withProduct (Array.get target index) factor (Array.get rows index))
        pour factor rows target (index + 1)

let halvingTaps = 64

let halving =
    let middle = float (halvingTaps - 1) / 2.0

    let raw =
        Array.init halvingTaps (fun index ->
            let away = float index - middle
            let around = tau * (float index + 0.5) / float halvingTaps
            let window = 0.42 - 0.5 * cos around + 0.08 * cos (2.0 * around)
            window * sin (Math.PI * 0.46 * away) / (Math.PI * away))

    raw |> Array.map (fun tap -> tap / Array.sum raw)

/// <summary>One sample of a filter run over others.</summary>
/// <param name="taps">The taps, in fours.</param>
/// <param name="inner">The samples.</param>
/// <param name="start">The place of the sample the first tap falls on.</param>
/// <param name="index">The next vector of taps.</param>
/// <param name="total">The sum so far.</param>
/// <returns>The sum.</returns>
let rec private filtered taps inner start index total =
    match index < Array.length taps with
    | false -> Vector256.Sum<float> total
    | true ->
        let under = Vector256.Create<float>(values = inner, index = start + index * lanes)
        filtered taps inner start (index + 1) (total + Array.get taps index * under)

/// <summary>Samples at twice the rate brought to the rate itself.</summary>
/// <param name="inner">The samples at twice the rate, after as many noughts as the filter is long.</param>
/// <returns>Half as many samples as follow the noughts.</returns>
/// <remarks>A low-pass of 64 taps under Blackman's window, which delays by a third of a millisecond.</remarks>
let halved inner =
    let taps = inFours halving

    Array.init ((Array.length inner - halvingTaps) / 2) (fun index ->
        filtered taps inner (2 * index + 2) 0 Vector256<float>.Zero)
