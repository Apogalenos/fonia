module Fonia.Music.Tests.TimeTests

open System
open System.Numerics
open System.Text.RegularExpressions
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia
open Fonia.Music
open Fonia.Music.Tests.Support

/// <summary>
/// A tempo map the test knows to be valid.
/// </summary>
/// <param name="first">The beats per minute from the start.</param>
/// <param name="changes">The beats and beats per minute of the changes.</param>
/// <returns>The map.</returns>
let private mapOf first changes =
    match TempoMap.make (first * 1.0<bpm>) (changes |> List.map (fun (beat, bpm) -> beat * 1.0<beat>, bpm * 1.0<bpm>)) with
    | Ok map -> map
    | Error faults -> failwithf "a valid map was refused: %A" faults

/// <summary>
/// A position in beats the test knows to be valid.
/// </summary>
/// <param name="beats">The beats.</param>
/// <returns>The position.</returns>
let private positionOf beats =
    match Beats.position (beats * 1.0<beat>) with
    | Ok position -> position
    | Error fault -> failwithf "a valid position was refused: %A" fault

/// <summary>
/// A number of beats as an exact fraction the test knows to be valid.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator, above zero.</param>
/// <returns>The beats.</returns>
let private fractionOf numerator denominator =
    match Rational.make (BigInteger(int numerator)) (BigInteger(int denominator)) |> Option.map Beats.ofRational with
    | Some(Ok beats) -> beats
    | _ -> failwith "a valid fraction of beats was refused"

/// <summary>
/// The sample of a position, known to be valid.
/// </summary>
/// <param name="map">The tempo map.</param>
/// <param name="rate">The rate in hertz.</param>
/// <param name="position">The position.</param>
/// <returns>The sample number.</returns>
let private sampleOf map rate position =
    match TempoMap.samples map (rate * 1<Hz>) position with
    | Ok sample -> sample
    | Error fault -> failwithf "a valid sample was refused: %A" fault

/// <summary>
/// A fraction as a numerator over a denominator in text.
/// </summary>
/// <param name="numerator">The numerator.</param>
/// <param name="denominator">The denominator.</param>
/// <returns>The text.</returns>
let private textOf (Rational.Fraction(numerator, denominator)) = $"{numerator}/{denominator}"

/// <summary>
/// A tempo map read from the stored text: the first tempo's bits, then each change as the beat's bits, an equals sign and the tempo's bits.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The map.</returns>
let private mapOfText text =
    let parts = Regex.Split(text, ";")
    let changes = parts |> Array.skip 1 |> Array.map (fun part -> part.Split '=' |> fun pair -> floatOfBits pair[0], floatOfBits pair[1])
    mapOf (floatOfBits parts[0]) (List.ofArray changes)

/// <summary>
/// A position read from the stored text: f: and the bits of a float64, or r: and a fraction.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The position.</returns>
let private positionOfText text =
    match Regex.Split(text, ":") |> List.ofArray with
    | [ "f"; bits ] -> positionOf (floatOfBits bits)
    | [ _; fraction ] ->
        let terms = fraction.Split '/'
        fractionOf (int64 terms[0]) (int64 terms[1])
    | _ -> failwith "a stored position was not read"

/// <summary>
/// Every stored case: the sample and the exact seconds of each position under each map at each rate, worked out by Python
/// with fractions, 740 lines: four rates by four maps by 26 positions, then the ties at the rates 1, 2, 3 and 4.
/// </summary>
[<Fact>]
let ``every stored position gives the exact seconds and the sample of the oracle`` () =
    let lines = storedLines "music-time.txt"
    same 740 (Array.length lines)

    for line in lines do
        let fields = line.Split ' '
        let map, position = mapOfText fields[1], positionOfText fields[2]
        same (line, fields[4]) (line, textOf (TempoMap.seconds map position))
        same (line, int64 fields[3]) (line, sampleOf map (int fields[0]) position)

/// <summary>
/// Worked by hand: at 120 beats a minute a beat is half a second, so a beat at 44 100 hertz is 22 050 samples; at 124 a beat
/// is 60/124 s, which is 21 338.7 samples, so 21 339; two beats at 124 are 120/124 s, 42 677.4, so 42 677.
/// </summary>
[<Fact>]
let ``a beat at a tempo is its fraction of a second and the nearest sample`` () =
    same 22050L (sampleOf (mapOf 120.0 []) 44100 (positionOf 1.0))
    same 21339L (sampleOf (mapOf 124.0 []) 44100 (positionOf 1.0))
    same 42677L (sampleOf (mapOf 124.0 []) 44100 (positionOf 2.0))
    same "15/31" (textOf (TempoMap.seconds (mapOf 124.0 []) (positionOf 0.5 |> Beats.add (positionOf 0.5))))
    same 0L (sampleOf (mapOf 124.0 []) 44100 (positionOf 0.0))
    same 0L (sampleOf (mapOf 124.0 []) 44100 (positionOf -0.0))

/// <summary>
/// Halves go to the even sample, by hand: at 120 a beat is half a second, so at one sample a second 1, 3, 5 and 7 beats are
/// 0.5, 1.5, 2.5 and 3.5 samples and fall on 0, 2, 2 and 4; at 60 and two samples a second a quarter beat is 0.5 and
/// three quarters is 1.5, so 0 and 2.
/// </summary>
[<Fact>]
let ``halves of a sample go to the even sample`` () =
    same [ 0L; 2L; 2L; 4L ] ([ 1.0; 3.0; 5.0; 7.0 ] |> List.map (positionOf >> sampleOf (mapOf 120.0 []) 1))
    same [ 0L; 2L ] ([ 0.25; 0.75 ] |> List.map (positionOf >> sampleOf (mapOf 60.0 []) 2))

/// <summary>
/// A tenth written as a float of beats is the binary fraction it is, not a tenth: at 60 beats a minute its seconds are
/// 3602879701896397 over 2^55, and a tenth would be 1/10.
/// </summary>
[<Fact>]
let ``a tenth of a beat as a float64 is the binary fraction it is`` () =
    same "3602879701896397/36028797018963968" (textOf (TempoMap.seconds (mapOf 60.0 []) (positionOf 0.1)))
    same false (textOf (TempoMap.seconds (mapOf 60.0 []) (positionOf 0.1)) = "1/10")

/// <summary>
/// Three thirds of a beat as exact fractions are exactly one beat, at every rate, and the samples between their ends add
/// up to the sample of the whole, where rounding each third on its own would not: at 44 101 and 120 beats a minute a
/// third of a beat is 7 350.17 samples.
/// </summary>
[<Fact>]
let ``three exact thirds of a beat end at the beat and the lengths between the ends add up`` () =
    let third = fractionOf 1 3
    let map = mapOf 120.0 []

    for rate in [ 44100; 44101; 48000; 96000 ] do
        let ends = [ third; Beats.add third third; Beats.add third (Beats.add third third) ] |> List.map (sampleOf map rate)
        same (sampleOf map rate (positionOf 1.0)) (List.last ends)
        same (sampleOf map rate (positionOf 1.0)) (List.sum (List.pairwise (0L :: ends) |> List.map (fun (before, after) -> after - before)))

    same [ 7350L; 14700L; 22050L ] ([ third; Beats.add third third; Beats.add third (Beats.add third third) ] |> List.map (sampleOf map 44101))

/// <summary>
/// A tempo that changes: 16 beats at 124 are 240/31 s; one more beat at 140 is 3/7 s, so 17 beats are 1773/217 s, worked by
/// hand; a change at the position itself adds nothing.
/// </summary>
[<Fact>]
let ``a tempo change at a stated beat adds the stretches by hand`` () =
    let map = mapOf 124.0 [ 16.0, 140.0 ]
    same "240/31" (textOf (TempoMap.seconds map (positionOf 16.0)))
    same "1773/217" (textOf (TempoMap.seconds map (positionOf 17.0)))
    same "15/62" (textOf (TempoMap.seconds map (positionOf 0.5)))
    same "240/31" (textOf (TempoMap.seconds (mapOf 124.0 [ 16.0, 140.0; 40.0, 90.5 ]) (positionOf 16.0)))

/// <summary>
/// The faults are values: a tempo of zero, below zero, not a number or infinite; a position below zero, not a number or
/// infinite; minus zero is zero; a length; a metre.
/// </summary>
[<Fact>]
let ``a tempo, a position or a metre that does not exist is refused with its kind`` () =
    same (Error(NotPositive Quantity.BeatsPerMinute)) (Tempo.ofBpm 0.0<bpm> |> Result.map ignore)
    same (Error(NotPositive Quantity.BeatsPerMinute)) (Tempo.ofBpm -124.0<bpm> |> Result.map ignore)
    same (Error(NotANumber Quantity.BeatsPerMinute)) (Tempo.ofBpm (nan * 1.0<bpm>) |> Result.map ignore)
    same (Error(Infinite Quantity.BeatsPerMinute)) (Tempo.ofBpm (infinity * 1.0<bpm>) |> Result.map ignore)
    same (Error(Infinite Quantity.BeatsPerMinute)) (Tempo.ofBpm (-infinity * 1.0<bpm>) |> Result.map ignore)
    same (Error(Negative Quantity.Position)) (Beats.position -0.5<beat> |> Result.map ignore)
    same (Error(NotANumber Quantity.Position)) (Beats.position (nan * 1.0<beat>) |> Result.map ignore)
    same (Error(Infinite Quantity.Position)) (Beats.position (infinity * 1.0<beat>) |> Result.map ignore)
    same (Error(Negative Quantity.Length)) (Beats.length -1.0<beat> |> Result.map ignore)
    same true (Beats.position -0.0<beat> = Ok Beats.zero)
    same (Error(NotPositive Quantity.BarLength)) (Metre.make 0.0<beat> |> Result.map ignore)
    same (Error(NotANumber Quantity.BarLength)) (Metre.make (nan * 1.0<beat>) |> Result.map ignore)
    same (Error(Negative Quantity.Position)) (Rational.make -1I 3I |> Option.get |> Beats.ofRational |> Result.map ignore)

/// <summary>
/// The faults of a map come together, in the order of its arguments: a bad first tempo, a bad change position, a bad change
/// tempo, and a change that is not after the one before.
/// </summary>
[<Fact>]
let ``every fault of a tempo map is found together`` () =
    same
        (Error [ NotPositive Quantity.BeatsPerMinute; Negative Quantity.Position; NotANumber Quantity.BeatsPerMinute ])
        (TempoMap.make 0.0<bpm> [ -1.0<beat>, 120.0<bpm>; 8.0<beat>, nan * 1.0<bpm> ] |> Result.map ignore)

    same
        (Error [ ChangeNotAfterPrevious 8.0<beat>; ChangeNotAfterPrevious 0.0<beat> ])
        (TempoMap.make 120.0<bpm> [ 8.0<beat>, 100.0<bpm>; 8.0<beat>, 90.0<bpm>; 0.0<beat>, 80.0<bpm> ] |> Result.map ignore)

    same
        (Error [ Negative Quantity.BarCount; Negative Quantity.Position ])
        (Metre.at Metre.fourFour -1.0<bar> -1.0<beat> |> Result.map ignore)

/// <summary>
/// A rate that is not above zero and a position too far for 2^62 samples are refused.
/// </summary>
[<Fact>]
let ``a rate not above zero and a sample beyond the range are refused`` () =
    let map = mapOf 124.0 []
    same (Error(RateNotPositive 0)) (TempoMap.samples map 0<Hz> (positionOf 1.0))
    same (Error(RateNotPositive -44100)) (TempoMap.samples map -44100<Hz> (positionOf 1.0))
    same (Error BeyondRange) (TempoMap.samples map 44100<Hz> (positionOf 1e300))
    same true (Result.isOk (TempoMap.samples map 44100<Hz> (positionOf 1e10)))

/// <summary>
/// A bar of four beats ends where the next begins, exactly, for ten thousand bars: the start of the next bar is the start of
/// this one plus the bar's beats, as exact fractions and as samples; bar 10 000 is beat 40 000, the stored case, and
/// metres of three and of three and a half beats keep to the same law.
/// </summary>
[<Fact>]
let ``a bar ends where the next begins with no drift over ten thousand bars`` () =
    let map = mapOf 124.0 [ 16.0, 140.0; 40.0, 90.5 ]
    let start metre bar = match Metre.at metre (float bar * 1.0<bar>) 0.0<beat> with | Ok position -> position | Error faults -> failwithf "%A" faults

    for beats in [ 4.0; 3.0; 3.5; 7.0 ] do
        let metre = match Metre.make (beats * 1.0<beat>) with | Ok value -> value | Error fault -> failwithf "%A" fault
        let bar = positionOf beats

        for number in 0..10000 do
            same (Beats.add (start metre number) bar) (start metre (number + 1))

        same (positionOf (beats * 10000.0)) (start metre 10000)
        same (sampleOf map 44100 (start metre 10000)) (sampleOf map 44100 (positionOf (beats * 10000.0)))

    let stored = storedLines "music-time.txt" |> Array.find (fun line -> line.StartsWith "44100 405f000000000000 f:40e3880000000000 ")
    same (int64 ((stored.Split ' ')[3])) (sampleOf (mapOf 124.0 []) 44100 (start Metre.fourFour 10000))
    same (Ok(positionOf 21.0)) (Metre.at Metre.fourFour 5.0<bar> 1.0<beat>)
    same (Ok(positionOf 4.0)) (Metre.at Metre.fourFour 1.0<bar> 0.0<beat>)

/// <summary>
/// The sample never goes back as the position goes forward, at every rate and under a map with changes: for any two
/// positions and any length added.
/// </summary>
[<Property>]
let ``a later position is never an earlier sample`` () =
    let thousandths = Gen.choose (0, 5000000) |> Gen.map (fun count -> float count / 1000.0)
    let cases = Gen.zip3 thousandths thousandths (Gen.elements [ 44100; 44101; 48000; 96000 ])
    let map = mapOf 124.0 [ 16.0, 140.0; 40.0, 90.5 ]

    Prop.forAll (Arb.fromGen cases) (fun (first, second, rate) ->
        let early, late = min first second, max first second
        let longer = Beats.add (positionOf early) (positionOf (late - early))
        sampleOf map rate (positionOf early) <= sampleOf map rate longer && sampleOf map rate longer <= sampleOf map rate (positionOf late))

/// <summary>
/// The same query twice gives the same answer, on separately made maps.
/// </summary>
[<Fact>]
let ``the same query twice gives the same answer`` () =
    for position in [ 0.1; 16.0; 123.456 ] do
        same
            (sampleOf (mapOf 124.0 [ 16.0, 140.0 ]) 44101 (positionOf position))
            (sampleOf (mapOf 124.0 [ 16.0, 140.0 ]) 44101 (positionOf position))
