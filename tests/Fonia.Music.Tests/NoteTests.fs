module Fonia.Music.Tests.NoteTests

open System
open System.Reflection
open System.Text.RegularExpressions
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
/// The number of a note.
/// </summary>
/// <param name="number">The note, taken apart.</param>
/// <returns>The number.</returns>
let private numberOf (Note.Number number) = number

/// <summary>
/// The lines of the approved example that take a note apart, as approved.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The cut-off in hertz.</returns>
let private brightness note =
    match note with
    | Octave octave when octave < 3 -> 800.0<Hz>
    | Raised -> 2400.0<Hz>
    | _ -> 1600.0<Hz>

/// <summary>
/// Every named note value, found by reflection on the module that holds them.
/// </summary>
/// <returns>Each name with its note.</returns>
let private namedValues () =
    typeof<Note>.Assembly.GetType("Fonia.Music.NoteNames").GetProperties(BindingFlags.Public ||| BindingFlags.Static)
    |> Array.map (fun property -> property.Name, unbox<Note> (property.GetValue null))

/// <summary>
/// The number a name spells, worked out here from the letter, the accidental and the octave: the semitones of the natural
/// above C, plus one for a sharp and minus one for a flat, in the octave whose C is twelve times the octave plus twelve.
/// </summary>
/// <param name="name">A name such as A4, Cs5 or Bb2.</param>
/// <returns>The number.</returns>
let private numberSpelt name =
    let found = Regex.Match(name, "^([A-G])([sb]?)(\\d)$")
    let natural = "C D EF G A B".IndexOf(found.Groups[1].Value)
    let accidental = match found.Groups[2].Value with | "s" -> 1 | "b" -> -1 | _ -> 0
    12 * (int found.Groups[3].Value + 1) + natural + accidental

/// <summary>
/// Every number from 0 to 127 makes a note and the number comes back from it.
/// </summary>
[<Fact>]
let ``every number from nought to a hundred and twenty seven makes a note that gives the number back`` () =
    for number in 0..127 do
        same number (numberOf (noteOf number))

/// <summary>
/// The edges of the range are refused with the number asked for: minus one, 128, and the extremes of an integer.
/// </summary>
[<Fact>]
let ``a number outside nought to a hundred and twenty seven is refused with the number asked for`` () =
    for number in [ -1; 128; 1000; Int32.MinValue; Int32.MaxValue ] do
        same (Error(NoteOutOfRange(int64 number))) (Note.ofNumber number)

/// <summary>
/// The named values are exactly those from C0 (12) to G9 (127), with sharps and flats, and each is the number its name spells.
/// </summary>
[<Fact>]
let ``the named values are every note from C0 to G9 under its sharp and its flat name and each is the number its name spells`` () =
    let named = namedValues ()
    same 164 (Array.length named)

    for name, note in named do
        same (name, numberSpelt name) (name, numberOf note)

    same (set [ 12..127 ]) (named |> Array.map (snd >> numberOf) |> set)

/// <summary>
/// Notes a user will type, with their numbers by hand: middle C is C4 and A4 is 69.
/// </summary>
[<Fact>]
let ``the notes of the approved lines are the numbers a musician knows`` () =
    for note, number in [ A4, 69; C4, 60; C0, 12; G9, 127; C1, 24; A2, 45; E5, 76; Bb2, 46; Cs5, 73; C5, 72; F2, 41; A3, 57; C3, 48; E3, 52; D5, 74 ] do
        same number (numberOf note)

/// <summary>
/// A sharp and a flat of one key are one value: the values are equal and compare equal.
/// </summary>
[<Fact>]
let ``a sharp and the flat of the same key are one value`` () =
    same true (Cs4 = Db4 && Ds3 = Eb3 && Fs2 = Gb2 && Gs6 = Ab6 && As1 = Bb1)
    same false (Cs4 = D4)
    same true (compare C4 Cs4 < 0 && compare B3 C4 < 0)

/// <summary>
/// The octave of a note, with the lowest octave of the range reachable only through the maker: minus one.
/// </summary>
[<Fact>]
let ``the octave of a note counts middle C as the start of octave four`` () =
    let octaveOf (Octave octave) = octave
    same [ -1; -1; 0; 3; 4; 4; 5; 9 ] ([ 0; 11; 12; 59; 60; 71; 72; 127 ] |> List.map (noteOf >> octaveOf))
    same 4 (octaveOf A4)
    same 3 (octaveOf B3)
    same 0 (octaveOf C0)

/// <summary>
/// Raised is true on the five black keys of every octave, whichever way they were written, and false on the others.
/// </summary>
[<Fact>]
let ``raised is true on the five black keys of each octave and on no other`` () =
    let isRaised note =
        match note with
        | Raised -> true
        | _ -> false

    same
        [ false; true; false; true; false; false; true; false; true; false; true; false ]
        ([ C4; Cs4; D4; Ds4; E4; F4; Fs4; G4; Gs4; A4; As4; B4 ] |> List.map isRaised)

    same true (isRaised Db4 && isRaised Eb6 && isRaised Gb0 && isRaised Ab8 && isRaised Bb2)
    same 5 (List.length [ for number in 60..71 do if isRaised (noteOf number) then number ])

/// <summary>
/// The letter of a note is that of the natural at or below it, so a black key takes the letter of its sharp name.
/// </summary>
[<Fact>]
let ``the letter of a note is the natural at or below it`` () =
    let letterOf (Letter letter) = letter

    same
        [ Letter.C; Letter.C; Letter.D; Letter.D; Letter.E; Letter.F; Letter.F; Letter.G; Letter.G; Letter.A; Letter.A; Letter.B ]
        ([ C4; Cs4; D4; Ds4; E4; F4; Fs4; G4; Gs4; A4; As4; B4 ] |> List.map letterOf)

    same Letter.A (letterOf Bb2)
    same Letter.C (letterOf Db5)

/// <summary>
/// The approved lines that take a note apart: below the third octave, raised, and any other.
/// </summary>
[<Fact>]
let ``the approved brightness lines choose by octave first, then by raised, then the rest`` () =
    same 800.0<Hz> (brightness A2)
    same 800.0<Hz> (brightness Cs2)
    same 2400.0<Hz> (brightness Cs5)
    same 2400.0<Hz> (brightness Bb3)
    same 1600.0<Hz> (brightness A4)
    same 1600.0<Hz> (brightness C3)

/// <summary>
/// A note is matched by its value with the parameterised pattern Is, the form that works, where a note's name written as a
/// pattern would bind a new variable and match everything.
/// </summary>
[<Fact>]
let ``a note is matched by its value with the pattern Is`` () =
    let name note =
        match note with
        | Is A4 -> "concert pitch"
        | Is C4 -> "middle C"
        | _ -> "another"

    same [ "concert pitch"; "middle C"; "another" ] ([ A4; C4; Cs4 ] |> List.map name)

/// <summary>
/// The letters are only reachable qualified: the union is marked so, so that A to G do not enter a user's scope.
/// </summary>
[<Fact>]
let ``the letters need their qualifier so that no letter enters a user's scope`` () =
    same 1 (typeof<Letter>.GetCustomAttributes(typeof<RequireQualifiedAccessAttribute>, false) |> Array.length)

/// <summary>
/// Transposing by nothing changes nothing, and each step is the sum of numbers by hand at the edges.
/// </summary>
[<Fact>]
let ``transposing by semitones and by octaves moves the number and refuses what leaves the range`` () =
    same (Ok C5) (Note.transpose 3 A4)
    same (Ok A3) (Note.transpose -12 A4)
    same (Ok A5) (Note.shiftOctaves 1 A4)
    same (Ok A2) (Note.shiftOctaves -2 A4)
    same (Ok A4) (Note.transpose 0 A4)
    same (Ok G9) (Note.transpose 0 G9)
    same (Error(NoteOutOfRange 128L)) (Note.transpose 1 G9)
    same (Error(NoteOutOfRange -1L)) (Note.transpose -13 C0)
    same (Error(NoteOutOfRange(69L + int64 Int32.MaxValue))) (Note.transpose Int32.MaxValue A4)
    same (Error(NoteOutOfRange(69L + 12L * int64 Int32.MinValue))) (Note.shiftOctaves Int32.MinValue A4)

/// <summary>
/// The law of transposition: by n and then by m is by n plus m, whenever the step between stays in the range.
/// </summary>
[<Property>]
let ``transposing by n and then by m is transposing by n plus m when every step is in range`` () =
    let steps = Gen.choose (-150, 150) |> Gen.zip (Gen.choose (-150, 150)) |> Gen.zip (Gen.choose (0, 127))

    Prop.forAll (Arb.fromGen steps) (fun (number, (first, second)) ->
        let note = noteOf number
        let twice = Note.transpose first note |> Result.bind (Note.transpose second)
        let once = Note.transpose (first + second) note
        let middle = number + first
        middle < 0 || middle > 127 || twice = once)

/// <summary>
/// The intermediate refusal is pinned: a step out of range and back is refused, where the sum would be in range.
/// </summary>
[<Fact>]
let ``a step out of range and back is refused where the sum is in range`` () =
    same (Error(NoteOutOfRange 227L)) (Note.transpose 100 G9)
    same (Error(NoteOutOfRange 227L)) (Note.transpose 100 G9 |> Result.bind (Note.transpose -100))
    same (Ok G9) (Note.transpose 0 G9)

/// <summary>
/// An octave is twelve semitones for every note.
/// </summary>
[<Fact>]
let ``an octave is twelve semitones`` () =
    for number in 0..127 do
        let note = noteOf number
        same (Note.transpose 12 note) (Note.shiftOctaves 1 note)
        same (Note.transpose -12 note) (Note.shiftOctaves -1 note)
