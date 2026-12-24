module Fonia.Instruments.Tests.DrumTests

open System
open System.IO
open System.Runtime.Intrinsics
open Xunit
open Fonia
open Fonia.Instruments.Voice
open Fonia.Instruments.Numbers
open Fonia.Instruments.Membrane
open Fonia.Instruments.StruckDrum
open Fonia.Instruments.Cymbals
open Fonia.Instruments.SmallRoom
open Fonia.Instruments.Drumkit
open Fonia.Instruments.Fingerstyle
open Fonia.Music
open Fonia.Tests
open Fonia.Wav

let private kit = [ Drums.bassDrum; Drums.snare; Drums.closedHiHat ]

let private accepted = kit @ [ Acoustic.electricBassFinger ]

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 63; 101 ]

/// <summary>
/// A note of an instrument.
/// </summary>
/// <param name="number">Its number.</param>
/// <param name="onset">Its start in seconds.</param>
/// <param name="force">Its strength.</param>
/// <returns>The note, held 0.15 s.</returns>
let private struck number onset force =
    let note = Note.ofNumber number |> Result.defaultWith (fun _ -> failwith $"{number} is no note")
    Played.at (onset * 1.0<s>) note 0.15<s> |> Played.strength force

/// <summary>
/// The channels of notes.
/// </summary>
/// <param name="instrument">The instrument.</param>
/// <param name="notes">The notes.</param>
/// <returns>The channels.</returns>
let private channels instrument notes =
    instrument |> Instrument.recording notes |> Recording.channels |> Array.map Array.copy

/// <summary>
/// The largest absolute sample of channels.
/// </summary>
/// <param name="made">The channels.</param>
/// <returns>The peak.</returns>
let private peak made =
    made |> Array.fold (Array.fold (fun most x -> max most (abs x))) 0.0f

/// <summary>
/// The energy of channels.
/// </summary>
/// <param name="made">The channels.</param>
/// <returns>The sum of the squares.</returns>
let private energy made =
    made |> Array.sumBy (Array.sumBy (fun x -> float x * float x))

/// <summary>
/// Numbers of both signs that no rounding makes equal.
/// </summary>
/// <param name="salt">What tells one run from another.</param>
/// <param name="count">How many.</param>
/// <returns>The numbers.</returns>
let private ragged salt count =
    Array.init count (fun index -> sin (float (index * index + salt)) * float (index % 7 + 1))

/// <summary>
/// The numbers of vectors, one after the other.
/// </summary>
/// <param name="lanes">How many numbers a vector holds.</param>
/// <param name="vectors">The vectors.</param>
/// <returns>The numbers.</returns>
let private spread lanes vectors =
    vectors |> Array.collect (fun vector -> Array.init lanes (fun lane -> Vector256.GetElement(vector, lane)))

/// <summary>
/// The numbers with noughts after them up to a length.
/// </summary>
/// <param name="count">The length.</param>
/// <param name="numbers">The numbers.</param>
/// <returns>The numbers.</returns>
let private upTo count numbers =
    Array.append numbers (Array.zeroCreate (count - Array.length numbers))

/// <summary>
/// The levels of samples in five stretches of a quarter of a second, and those of their slopes.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>Ten levels in decibels.</returns>
let private levels samples =
    let slopes = samples |> Array.pairwise |> Array.map (fun (one, next) -> next - one)

    List.allPairs [ samples; slopes ] [ 0, 480; 480, 1440; 1440, 2880; 2880, 5760; 5760, 12000 ]
    |> List.map (fun (run, (from, upTo)) ->
        let power = Seq.init (upTo - from) (fun index -> Array.tryItem (from + index) run |> Option.fold (fun _ x -> x * x) 0.0) |> Seq.sum
        10.0 * log10 (max 1.0e-24 (power / float (upTo - from))))

/// <summary>
/// The strokes of the accepted scripts: the model, the strength, the place and the levels.
/// </summary>
/// <returns>The strokes.</returns>
let private scripted () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "Strokes.txt"))
    |> Array.map (fun line ->
        match line.Split '|' with
        | [| model; strength; place; heard |] -> model, float strength, int place, heard.Split ',' |> Array.map float |> List.ofArray
        | _ -> failwith "a line of the strokes is damaged")

let private readied = lazy (make bassDrumPlan, make snarePlan, hatOf hiHatPlan)

/// <summary>
/// Checks that numbers laid out in vectors come back in order with noughts after them, for lengths round every width.
/// </summary>
[<Fact>]
let ``numbers laid side by side come back in order with noughts after them`` () =
    for count in lengths do
        let numbers = ragged 3 count
        let fours, paired, eights = inFours numbers, inPairedFours numbers, inEights numbers
        Assert.Equal((count + 3) / 4, fours.Length)
        Assert.Equal((count + 7) / 8 * 2, paired.Length)
        Assert.Equal((count + 7) / 8, eights.Length)
        Assert.Equal<float array>(numbers |> upTo (4 * fours.Length), spread 4 fours)
        Assert.Equal<float array>(numbers |> upTo (4 * paired.Length), spread 4 paired)

        Assert.Equal<float32 array>(
            numbers |> Array.map (fun x -> match abs x > 1.0e-12 with | true -> float32 x | false -> 0.0f) |> upTo (8 * eights.Length),
            spread 8 eights
        )

/// <summary>
/// Checks that rounding to single precision and back gives each number as a conversion of it alone does.
/// </summary>
[<Fact>]
let ``rounding vectors to single precision and back rounds every number alone`` () =
    for count in lengths do
        let fours = inPairedFours (ragged 5 count)
        let eights = Array.create (fours.Length / 2) Vector256<float32>.Zero
        let back = Array.create fours.Length Vector256<float>.Zero
        narrow fours eights 0
        widen eights back 0
        let expected = spread 4 fours |> Array.map float32
        Assert.Equal<float32 array>(expected, spread 8 eights)
        Assert.Equal<float array>(expected |> Array.map float, spread 4 back)

/// <summary>
/// Checks that the sum of products over vectors is, bit for bit, the same sum lane by lane in the same order.
/// </summary>
[<Fact>]
let ``a sum of products over vectors is the sum lane by lane bit for bit`` () =
    for count in lengths do
        let others = inFours (ragged 7 count)
        let ones = inFours (ragged 11 (4 * others.Length + 8))
        let one, other = spread 4 ones, spread 4 others
        let wide = others.Length / 4 * 4

        let column vectors lane =
            vectors |> List.fold (fun total vector -> total + one[8 + 4 * vector + lane] * other[4 * vector + lane]) 0.0

        let within step lane = column [ step..4 .. wide - 1 ] lane
        let gathered = Array.init 4 (fun lane -> (within 0 lane + within 1 lane) + (within 2 lane + within 3 lane))

        let ended =
            Array.init 4 (fun lane ->
                [ wide .. others.Length - 1 ]
                |> List.fold (fun total vector -> total + one[8 + 4 * vector + lane] * other[4 * vector + lane]) gathered[lane])

        let expected = (ended[0] + ended[1]) + (ended[2] + ended[3])
        Assert.Equal(expected, dotFrom ones 2 others)

/// <summary>
/// Checks that a multiple poured over numbers is added to each of them alone.
/// </summary>
[<Fact>]
let ``a multiple poured over numbers is added to each alone`` () =
    for count in lengths do
        let rows, target = inFours (ragged 13 count), inFours (ragged 17 count)
        let expected = Array.map2 (fun row old -> old + 0.37 * row) (spread 4 rows) (spread 4 target)
        pour (alike 0.37) rows target 0
        Assert.Equal<float array>(expected, spread 4 target)

/// <summary>
/// Checks that halving the rate keeps a low tone and takes away one that would fold back.
/// </summary>
[<Fact>]
let ``halving the rate keeps a low tone and takes away one that would fold back`` () =
    let through hertz =
        Array.init 9664 (fun index -> sin (2.0 * Math.PI * hertz * float index / 96000.0))
        |> halved
        |> Array.skip 100
        |> Array.map abs
        |> Array.max

    Assert.InRange(through 1000.0, 0.999, 1.001)
    Assert.InRange(through 30000.0, 0.0, 1.0e-3)
    Assert.Empty(halved (Array.zeroCreate 64))

/// <summary>
/// Checks the Bessel functions against printed values.
/// </summary>
/// <param name="order">The order.</param>
/// <param name="x">The argument.</param>
/// <param name="value">The value of Abramowitz and Stegun's tables 9.1 and 9.2.</param>
[<Theory>]
[<InlineData(0, 0.0, 1.0)>]
[<InlineData(1, 0.0, 0.0)>]
[<InlineData(0, 1.0, 0.7651976866)>]
[<InlineData(1, 1.0, 0.4400505857)>]
[<InlineData(2, 5.0, 0.0465651163)>]
[<InlineData(0, 10.0, -0.2459357645)>]
[<InlineData(1, 10.0, 0.0434727462)>]
let ``a Bessel function has its printed value`` order x value =
    Assert.InRange(bessel order x - value, -1.0e-9, 1.0e-9)

/// <summary>
/// Checks that the modes of a skin stand at the printed zeros of the Bessel functions.
/// </summary>
[<Fact>]
let ``the modes of a skin stand at the zeros of the Bessel functions`` () =
    let modes = modesUnder 9.0

    for diameters, circles, zero in
        [ 0, 1, 2.404825558
          1, 1, 3.831705970
          2, 1, 5.135622302
          0, 2, 5.520078110
          3, 1, 6.380161896
          1, 2, 7.015586670 ] do
        let found = modes |> Seq.filter (fun mode -> mode.Diameters = diameters && mode.Circles = circles) |> Seq.exactlyOne
        Assert.InRange(found.Zero - zero, -1.0e-8, 1.0e-8)

/// <summary>
/// Checks the lowest modes of a free round plate against Leissa's tables for a Poisson's ratio of 0.33.
/// </summary>
/// <param name="lines">The nodal diameters.</param>
/// <param name="rank">The place among those with as many diameters.</param>
/// <param name="square">The square of the root, after Leissa, Vibration of Plates, table 2.5.</param>
[<Theory>]
[<InlineData(2, 0, 5.253)>]
[<InlineData(0, 0, 9.084)>]
[<InlineData(3, 0, 12.23)>]
[<InlineData(1, 0, 20.52)>]
let ``a free plate has the modes of the tables`` lines rank square =
    let mode = plateModes 0.33 6.0 |> Array.find (fun mode -> mode.Lines = lines && mode.Rank = rank)
    Assert.InRange(mode.Root * mode.Root, square * 0.985, square * 1.015)

/// <summary>
/// Checks that plates pressed together and lying still push at every touch as hard as the touch is deep, and never pull.
/// </summary>
[<Fact>]
let ``pressed plates at rest push as hard as they are deep and never pull`` () =
    let yields = Array.init 5 (fun here -> Array.init 5 (fun there -> 1.0e-5 / float (1 + abs (here - there))))
    let pressed = [| 6.0e-4; 1.0e-4; -4.0e-4; 5.0e-4; 2.0e-4 |]
    let forces = settled 3.0e5 yields pressed 2000 (Array.zeroCreate 5)

    forces
    |> Array.iteri (fun here force ->
        let depth = pressed[here] - Array.fold2 (fun total soft other -> total + soft * other) 0.0 yields[here] forces
        Assert.True(force >= 0.0)
        Assert.InRange(force - 3.0e5 * max 0.0 depth, -1.0e-6, 1.0e-6))

/// <summary>
/// Checks that the walls answer nothing to silence, and to one sample with their own answer.
/// </summary>
[<Fact>]
let ``the walls send back their answer to one sample and nothing to none`` () =
    let walls = ragged 19 101 |> Array.map ((*) 0.1)
    let click = Array.init 40 (fun index -> match index with | 0 -> 1.0 | _ -> 0.0)
    let back = returned walls click
    Assert.All(Array.map2 (fun expected value -> abs (expected - value)) walls (Array.truncate 101 back), fun away -> Assert.InRange(away, 0.0, 1.0e-6))
    Assert.All(returned walls (Array.zeroCreate 40), fun value -> Assert.Equal(0.0, value))

/// <summary>
/// Checks that passing over the wires that are too far away to touch changes no sample.
/// </summary>
/// <param name="strength">The strength.</param>
/// <param name="place">The place struck.</param>
[<Theory>]
[<InlineData(0.0, 0)>]
[<InlineData(0.3, 1)>]
[<InlineData(0.74, 72)>]
[<InlineData(1.0, 3)>]
let ``looking only at the wires that could touch changes no sample`` strength place =
    let _, drum, _ = readied.Value
    let every, needed = watched infinity drum strength place, strike drum strength place
    Assert.Equal<float array>(every.Above, needed.Above)
    Assert.Equal<float array>(every.Beneath, needed.Beneath)

/// <summary>
/// Checks each model against the levels of the scripts the accepted song was made with.
/// </summary>
/// <remarks>A rounding moves single touches of the snare's wires, on one processor otherwise than on another, so the snare is compared more widely than the rest. A stretch more than thirty decibels under the loudest is left out (D-019).</remarks>
[<Fact>]
let ``every drum model has the levels of the accepted scripts`` () =
    let bass, snare, hat = readied.Value

    let strokes = scripted ()
    Assert.Equal(16, strokes.Length)

    let far =
        strokes
        |> Array.Parallel.collect (fun (model, strength, place, expected) ->
            let made, width =
                match model with
                | "bass drum" -> (strike bass strength place).Above, 0.3
                | "snare above" -> (strike snare strength place).Above, 1.5
                | "snare beneath" -> (strike snare strength place).Beneath, 2.5
                | "hi-hat" -> strikeHat hat strength place |> withoutLows 1200.0 |> brightened 4000.0 10.0, 0.3
                | _ -> failwith $"{model} is no model"

            let loudest = expected |> List.chunkBySize 5 |> List.collect (fun run -> List.replicate 5 (List.max run))

            List.zip3 expected (levels made) loudest
            |> List.mapi (fun index (wanted, found, most) -> $"{model} at {strength}, stretch {index}: {found} for {wanted}", wanted > most - 30.0 && abs (found - wanted) > width)
            |> List.filter snd
            |> List.map fst
            |> Array.ofList)

    Assert.Empty far

/// <summary>
/// Checks the string under a finger against the samples of the accepted script.
/// </summary>
[<Fact>]
let ``the bass string has the samples of the accepted script`` () =
    let expected =
        File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "FingerLine.txt")).Split ',' |> Array.map float

    let line =
        [ 35, 0.0, 0.11, 0.88; 38, 0.11, 0.1, 0.76; 31, 0.5, 0.3, 0.8; 28, 0.9, 0.1, 1.0 ]
        |> List.map (fun (number, onset, held, force) ->
            { Midi = float number
              Onset = onset
              Held = held
              Strength = force })
        |> fingerLine fingeredBass

    expected
    |> Array.iteri (fun index wanted ->
        let found = Array.tryItem (300 * index) line |> Option.defaultValue 0.0
        Assert.InRange(found - wanted, -1.0e-9, 1.0e-9))

/// <summary>
/// Checks that the same strokes give the same samples and that a second stroke of a run is not the first again.
/// </summary>
[<Fact>]
let ``the same strokes give the same samples and no two strokes of a run are the same`` () =
    for drum in kit do
        let run = [ struck 60 0.0 0.7; struck 60 2.0 0.7; struck 60 4.0 0.7 ]
        let made = channels drum run
        Assert.Equal<float32 array array>(made, channels drum run)
        let stroke index = Array.sub made[0] (index * 96000) 48000
        Assert.NotEqual<float32 array>(stroke 0, stroke 1)
        Assert.NotEqual<float32 array>(stroke 1, stroke 2)
        Assert.Equal<float32 array>((channels drum [ struck 60 0.0 0.7 ])[0] |> Array.truncate 48000, stroke 0)

        for later in [ 1; 2 ] do
            let away = 10.0 * log10 (energy [| stroke later |] / energy [| stroke 0 |])
            Assert.InRange(away, -4.0, 4.0)

/// <summary>
/// Checks that a drum sounds its own note, whichever is asked for, and that a chord of strokes is no failure.
/// </summary>
[<Fact>]
let ``a drum sounds its own note whichever is asked for`` () =
    for drum in kit do
        Assert.Equal<float32 array array>(channels drum [ struck 60 0.0 0.7 ], channels drum [ struck 36 0.0 0.7 ])
        Assert.True(peak (channels drum [ struck 36 0.0 0.7; struck 60 0.0 0.7 ]) > 0.0f)

/// <summary>
/// Checks that each of the four carries more energy the harder it is played and that its single notes stay under full scale and end in silence.
/// </summary>
[<Fact>]
let ``the drums and the bass grow with strength and stay under full scale`` () =
    for instrument in accepted do
        let made = [ 0.0 .. 0.1 .. 1.0 ] |> List.map (fun force -> channels instrument [ struck 40 0.0 force ])

        for one in made do
            Assert.True(one |> Array.forall (Array.forall Single.IsFinite), Instrument.name instrument)
            Assert.InRange(peak one, 0.0f, 0.96f)
            Assert.True(one |> Array.forall (fun channel -> abs (Array.last channel) < 1.0e-4f), Instrument.name instrument)

        for softer, harder in made |> List.map energy |> List.pairwise do
            Assert.True(softer < harder, Instrument.name instrument)

/// <summary>
/// Checks that a fast roll of hard strokes is held under full scale and holds no broken number.
/// </summary>
[<Fact>]
let ``a fast roll of hard strokes stays under full scale`` () =
    for drum in kit do
        let made = channels drum [ for index in 0..31 -> struck 60 (0.03 * float index) 1.0 ]
        Assert.True(made |> Array.forall (Array.forall Single.IsFinite))
        Assert.InRange(peak made, 0.05f, 0.9601f)

/// <summary>
/// Checks that the string of the bass sounds every note it can play at its pitch.
/// </summary>
/// <remarks>The pitch is read from how far the phase of the lowest partial turns in 0.15 s.</remarks>
[<Fact>]
let ``the string of the bass sounds every note at its pitch`` () =
    [| 28..63 |]
    |> Array.Parallel.choose (fun number ->
        let hertz = 440.0 * 2.0 ** ((float number - 69.0) / 12.0)

        let line =
            fingerLine fingeredBass [ { Midi = float number; Onset = 0.0; Held = 0.6; Strength = 0.77 } ]

        let phase from =
            let seen turned =
                Seq.init 9600 (fun index ->
                    let window = 0.5 - 0.5 * cos (2.0 * Math.PI * (float index + 0.5) / 9600.0)
                    window * line[from + index] * turned (2.0 * Math.PI * hertz * float (from + index) / 48000.0))
                |> Seq.sum

            Math.Atan2(-(seen sin), seen cos)

        let turned = Math.IEEERemainder(phase 12000 - phase 4800, 2.0 * Math.PI)
        let cents = 1200.0 * Math.Log2(1.0 + turned / (2.0 * Math.PI * 0.15 * hertz))

        match abs cents < 3.0 with
        | true -> None
        | false -> Some $"{number}: {cents} cents")
    |> Assert.Empty
