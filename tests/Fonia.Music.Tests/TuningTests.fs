module Fonia.Music.Tests.TuningTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia
open Fonia.Music
open Fonia.Music.Tests.Support

/// <summary>
/// The note of a number the test knows to be in range.
/// </summary>
/// <param name="number">The number from 0 to 127.</param>
/// <returns>The note.</returns>
let private noteOf number =
    match Note.ofNumber number with
    | Ok note -> note
    | Error fault -> failwithf "a number in range was refused: %A" fault

/// <summary>
/// The tuning of a reference the test knows to be in range.
/// </summary>
/// <param name="reference">The frequency of A4 in hertz.</param>
/// <returns>The tuning.</returns>
let private tuningOf reference =
    match Tuning.equal (reference * 1.0<Hz>) with
    | Ok tuning -> tuning
    | Error fault -> failwithf "a reference in range was refused: %A" fault

/// <summary>
/// The frequency of a note as a plain float64.
/// </summary>
/// <param name="tuning">The tuning.</param>
/// <param name="number">The number of the note.</param>
/// <returns>The hertz.</returns>
let private hertzOf tuning number =
    float (Note.frequency tuning (noteOf number))

/// <summary>
/// Every stored line of the oracle: the reference, the note, the exact frequency and its nearest float64.
/// </summary>
/// <returns>The lines, read.</returns>
let private storedFrequencies () =
    storedLines "note-frequencies.txt"
    |> Array.map (fun line ->
        let fields = line.Split ' '
        floatOfBits fields[0], int fields[1], decimalFraction fields[2], floatOfBits fields[3])

/// <summary>
/// The frequency of every note is within the bound of two roundings of the exact value worked out in 60 digits: six
/// references and 128 notes, 768 stored lines.
/// </summary>
[<Fact>]
let ``every note of every stored reference is within two roundings of the exact value`` () =
    let lines = storedFrequencies ()
    same 768 (Array.length lines)

    for reference, number, exact, _ in lines do
        same (reference, number, true) (reference, number, withinTwoRoundings exact (hertzOf (tuningOf reference) number))

/// <summary>
/// The check has teeth: the nearest float64 of the oracle is within the bound, and a value one part in 10^12 away is not.
/// </summary>
[<Fact>]
let ``the bound refuses a value a part in a million million away from the exact one`` () =
    let _, _, exact, nearest = (storedFrequencies ())[69]
    same true (withinTwoRoundings exact nearest)
    same false (withinTwoRoundings exact (nearest * (1.0 + 1e-12)))

/// <summary>
/// With the reference 1 the frequency of the note 69 plus j is the table's own ratio 2^(j/12), which the oracle stores as
/// its nearest float64: the table equals the stored twelve, bit for bit.
/// </summary>
[<Fact>]
let ``the table of twelve ratios is the nearest float64 of each power of the twelfth root of two`` () =
    let lines = storedLines "note-ratios.txt"
    same 12 (Array.length lines)

    for line in lines do
        let fields = line.Split ' '
        same (int fields[0], floatOfBits fields[1]) (int fields[0], hertzOf (tuningOf 1.0) (69 + int fields[0]))

/// <summary>
/// The A notes are the reference times a power of two, exactly.
/// </summary>
[<Fact>]
let ``the A notes are the reference times a power of two, exactly`` () =
    same 440.0<Hz> (Note.frequency Tuning.standard A4)
    same 880.0<Hz> (Note.frequency Tuning.standard A5)
    same 220.0<Hz> (Note.frequency Tuning.standard A3)
    same 27.5<Hz> (Note.frequency Tuning.standard A0)
    same 13.75<Hz> (Note.frequency Tuning.standard (noteOf 9))
    same 7040.0<Hz> (Note.frequency Tuning.standard A8)
    same 415.0<Hz> (Note.frequency (tuningOf 415.0) A4)

/// <summary>
/// A4 is the reference of any valid tuning, bit for bit.
/// </summary>
[<Property>]
let ``A4 is the reference of any valid tuning`` () =
    let references = Gen.choose (1000, 100000000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)
    Prop.forAll (Arb.fromGen references) (fun reference -> hertzOf (tuningOf reference) 69 = reference)

/// <summary>
/// The octave law: a note an octave up has exactly twice the frequency, bit for bit.
/// </summary>
[<Fact>]
let ``a note an octave higher has exactly twice the frequency`` () =
    for reference in [ 440.0; 415.0; 432.0; 466.16; 392.0; 442.5; 1.0; 100000.0 ] do
        let tuning = tuningOf reference

        for number in 0..115 do
            same (2.0 * hertzOf tuning number) (hertzOf tuning (number + 12))

/// <summary>
/// Each semitone raises the frequency: strictly increasing over the 128 notes.
/// </summary>
[<Fact>]
let ``the frequency rises with every semitone`` () =
    for reference in [ 440.0; 415.0; 1.0; 100000.0 ] do
        let tuning = tuningOf reference
        let frequencies = [ for number in 0..127 -> hertzOf tuning number ]
        same true (frequencies |> List.pairwise |> List.forall (fun (below, above) -> below < above))

/// <summary>
/// The reference is refused when it is not a number, not finite, not above zero or outside 1 to 100 000 hertz, where every
/// result is a normal float64 and the bound of two roundings holds; the edges are pinned and the value is carried.
/// </summary>
[<Fact>]
let ``a reference outside one to a hundred thousand hertz or not a number is refused`` () =
    for reference in [ nan; infinity; -infinity; 0.0; -440.0; 0.99999999999; 100000.00000001; Double.MaxValue; Double.Epsilon ] do
        same true (Result.isError (Tuning.equal (reference * 1.0<Hz>)))

    same (Error(ReferenceRefused -440.0<Hz>)) (Tuning.equal -440.0<Hz>)

    for reference in [ 1.0; 100000.0; 440.0; 432.0 ] do
        same true (Result.isOk (Tuning.equal (reference * 1.0<Hz>)))

/// <summary>
/// The standard tuning is equal temperament at 440 hertz.
/// </summary>
[<Fact>]
let ``the standard tuning has the reference 440 hertz`` () =
    let (Tuning.Reference reference) = Tuning.standard
    same 440.0<Hz> reference
    same (Ok Tuning.standard) (Tuning.equal 440.0<Hz>)
