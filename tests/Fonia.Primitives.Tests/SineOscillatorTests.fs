module Fonia.Primitives.Tests.SineOscillatorTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

let private limitOfPhaseSine = 2.4

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

/// <summary>
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// A ramp of frequency that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The frequency at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The frequency at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// A block of the oscillator, by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block and the phase after its last sample.</returns>
let private blockOf form pitch phase clock length =
    let target = Array.create length -99.0f

    let next =
        match form with
        | ByNumbers -> SineOscillator.fillNumbers pitch phase (clock * 1L<sample>) (Span<float32> target)
        | ByLanes -> SineOscillator.fillLanes pitch phase (clock * 1L<sample>) (Span<float32> target)

    target, next

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The pitch, the start phase and the stored rows of one stored steady vector.
/// </summary>
/// <param name="name">The vector's name.</param>
/// <returns>The pitch, the start phase, and the rows [n, phase, value, rate, frequency, startPhase].</returns>
let private steady name =
    let table = rows 6 name
    let row = table[0]
    Pitch.held (rateOf (int row[3])) (row[4] * 1.0<hertz>), Phase.ofSteps (uint32 row[5]), table

/// <summary>
/// The pitch, the start phase and the stored rows of one stored gliding vector.
/// </summary>
/// <param name="name">The vector's name.</param>
/// <returns>The pitch, the start phase, and the rows [n, phase, value, rate, rampStart, rampStartValue, rampEnd, rampEndValue, startPhase].</returns>
let private gliding name =
    let table = rows 9 name
    let row = table[0]
    Pitch.gliding (rateOf (int row[3])) (rampOf (int64 row[4]) row[5] (int64 row[6]) row[7]), Phase.ofSteps (uint32 row[8]), table

let private steadyNames = [ for rate in [ 44100; 48000; 96000; 44101 ] do for case in [ "a"; "b"; "c"; "d" ] -> $"oscillators/sine-fixed-{rate}-{case}" ]

let private glidingNames = [ for rate in [ 44100; 96000; 44101 ] do for case in [ "up"; "down"; "through-zero" ] -> $"oscillators/sine-ramp-{rate}-{case}" ]

let private stored = [ for name in steadyNames -> name, steady name ] @ [ for name in glidingNames -> name, gliding name ]

/// <summary>
/// The largest error, in units, of a block of the oscillator against the stored values, and the row of it.
/// </summary>
/// <param name="make">The function that makes the block from the pitch, the start phase and the length.</param>
/// <returns>The vectors where the error is above the limit, with the worst error found and its row.</returns>
/// <remarks>
/// The limit is 2.4 units in the last place of the true value, the limit of the phase sine of P1.S08: the conversion of
/// the 29-bit remainder to single precision costs at most half a unit, the rounded leading coefficient and the polynomial
/// the rest, analysed at 2.31 by simulation before the F# kernel was run. The oscillator adds nothing to it, because the
/// phase is an exact integer and is the same as the reference's.
/// </remarks>
let private overTheLimit make =
    [ for name, (pitch, start, table) in stored do
          let block = make pitch start table.Length
          let worst = table |> Array.mapi (fun index row -> unitsOfError row[2] (float (Array.item index block)), index) |> Array.maxBy fst

          if fst worst > limitOfPhaseSine then
              yield name, worst ]

/// <summary>
/// The oscillator under test: both forms agree, and the block is returned.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The phase of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private ofCode pitch start length =
    let byNumbers, _ = blockOf ByNumbers pitch start 0L length
    let byLanes, _ = blockOf ByLanes pitch start 0L length
    same (patternsOf byNumbers) (patternsOf byLanes)
    byLanes

/// <summary>
/// A planted wrong answer: the increment is one step short, as a truncation of the quotient would sometimes give.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The phase of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private oneStepShort pitch start length =
    match pitch with
    | Held(Phase.Phase step) -> fst (blockOf ByLanes (Held(Phase.ofSteps (step - 1u))) start 0L length)
    | Gliding _ -> fst (blockOf ByLanes pitch start 0L length)

/// <summary>
/// A planted wrong answer: the phase carried in double turns from the exact frequency, never rounded to an integer
/// increment, so that the reference would not see the phase the engine holds.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The phase of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private exactTurns pitch start length =
    match pitch with
    | Held(Phase.Phase step) ->
        let (Phase.Phase first) = start
        let turns = float step / 4294967296.0 + 1e-8
        Array.init length (fun index -> PhaseSine.number PhaseSine.sine (Phase.ofSteps (first + uint32 (turns * float index * 4294967296.0))))
    | Gliding _ -> ofCode pitch start length

/// <summary>
/// A planted wrong answer: a vector of the right length that starts every block of eight over from the phase it began.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The phase of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private forgetsItsPhase pitch start length =
    [| for first in 0..8 .. length - 1 -> fst (blockOf ByLanes pitch start (int64 first) (min 8 (length - first))) |] |> Array.concat

/// <summary>
/// The stored vectors have a good number of rows and each of their sixteen and nine cases is there.
/// </summary>
[<Fact>]
let ``the stored sine vectors are all there`` () =
    same 25 stored.Length
    same true (stored |> List.forall (fun (_, (_, _, table)) -> table.Length >= 512))

/// <summary>
/// At fixed and at ramped pitch the oscillator is within the analysed limit of the phase sine of the true sine of the
/// integer phase the reference holds, in both forms, on every stored vector.
/// </summary>
[<Fact>]
let ``the oscillator is within the limit of the phase sine of the stored vectors`` () =
    same [] (overTheLimit ofCode)

/// <summary>
/// The oscillator's sample is the phase sine of the stored integer phase, bit for bit: the engine holds exactly the phase
/// the reference holds, at every sample of every vector.
/// </summary>
[<Fact>]
let ``the oscillator holds exactly the integer phase of the reference`` () =
    for name, (pitch, start, table) in stored do
        let expected = table |> Array.map (fun row -> PhaseSine.number PhaseSine.sine (Phase.ofSteps (uint32 row[1])))
        same (name, patternsOf expected) (name, patternsOf (ofCode pitch start table.Length))

/// <summary>
/// Planted wrong answers: an increment one step short, a phase kept in double turns from the unrounded frequency, and a
/// phase that is forgotten between blocks are each refused by the check against the stored vectors.
/// </summary>
[<Fact>]
let ``the check refuses a short increment, an unrounded phase and a forgotten phase`` () =
    for name, wrong in [ "one step short", oneStepShort; "exact turns", exactTurns; "forgets its phase", forgetsItsPhase ] do
        if (overTheLimit wrong).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

let private pitches =
    let rates = Gen.elements [ 44100; 48000; 96000; 44101; 7 ]

    Gen.oneof
        [ Gen.map2 (fun hertz unit -> Pitch.held (rateOf hertz) (float unit / 1000.0 * float hertz * 1.0<hertz>)) rates (Gen.choose (-1500, 1500))
          Gen.map3
              (fun hertz (first, last) (startSample, length) -> Pitch.gliding (rateOf hertz) (rampOf (int64 startSample) (float first / 10.0) (int64 (startSample + length)) (float last / 10.0)))
              rates
              (Gen.zip (Gen.choose (-90000, 90000)) (Gen.choose (-90000, 90000)))
              (Gen.zip (Gen.choose (0, 100)) (Gen.choose (0, 200))) ]

/// <summary>
/// Any cut of the same span of samples into two blocks, the second begun from the first's returned phase on the clock
/// where it stopped, gives the same bits and the same last phase as the whole, in both forms, whatever the pitch.
/// </summary>
[<Property>]
let ``a block cut anywhere gives the same bits and the same final phase`` () =
    let cuts = Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip3 pitches cuts (Gen.zip (Gen.choose (0, Int32.MaxValue)) (Gen.choose (0, 150))))) (fun (pitch, (length, cut), (start, clock)) ->
        let phase = Phase.ofSteps (uint32 start)
        let clock = int64 clock

        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole, wholeEnd = blockOf form pitch phase clock length
            let head, middle = blockOf form pitch phase clock cut
            let tail, tailEnd = blockOf form pitch middle (clock + int64 cut) (length - cut)
            patternsOf whole = patternsOf (Array.append head tail) && wholeEnd = tailEnd))

/// <summary>
/// The blocks that the lengths 0, 1, 3, 4, 5, 7, 8, 9, 15, 16, 17, 31, 32, 33 and an odd length of 37 make, three in a row
/// in every order, give the bits and the final phase of one block of their sum, at a held and at a gliding pitch, in both
/// forms.
/// </summary>
[<Fact>]
let ``every run of three of the pinned block lengths equals the whole`` () =
    let held = Pitch.held (rateOf 48000) (1234.5<hertz>)
    let gliding = Pitch.gliding (rateOf 44101) (rampOf 20L 300.0 120L -4000.0)

    for pitch in [ held; gliding ] do
        for form in [ ByNumbers; ByLanes ] do
            for first in lengths do
                for second in lengths do
                    for third in lengths do
                        let phase = Phase.ofSteps 0xFFFFFF00u
                        let whole, wholeEnd = blockOf form pitch phase 7L (first + second + third)
                        let one, afterOne = blockOf form pitch phase 7L first
                        let two, afterTwo = blockOf form pitch afterOne (7L + int64 first) second
                        let three, afterThree = blockOf form pitch afterTwo (7L + int64 (first + second)) third
                        same (patternsOf whole) (patternsOf (Array.concat [ one; two; three ]))
                        same wholeEnd afterThree

/// <summary>
/// A ramp of constant frequency glides exactly as the held pitch of that frequency, bit for bit and phase for phase, at any
/// clock.
/// </summary>
[<Fact>]
let ``a flat ramp of frequency is the held pitch of that frequency`` () =
    for hertz in [ 44100; 48000; 44101 ] do
        for frequency in [ 440.0; 1000.5; -300.25; 0.0 ] do
            let flat = Pitch.gliding (rateOf hertz) (rampOf 5L frequency 900L frequency)
            let held = Pitch.held (rateOf hertz) (frequency * 1.0<hertz>)

            for clock in [ 0L; 3L; 5000L ] do
                let byGliding, glidingEnd = blockOf ByLanes flat (Phase.ofSteps 99u) clock 100
                let byHeld, heldEnd = blockOf ByNumbers held (Phase.ofSteps 99u) clock 100
                same (patternsOf byHeld) (patternsOf byGliding)
                same heldEnd glidingEnd

/// <summary>
/// The edges of the pitch: zero holds the sine of the start phase, half the rate alternates between two values, a quarter of
/// the rate steps a quarter of a period, and the phase returned is the start plus the length times the increment.
/// </summary>
[<Fact>]
let ``zero, half the rate and a quarter of it give their sequences by hand`` () =
    let rate = rateOf 48000
    let start = Phase.ofSteps 0x10000000u
    let still, stillEnd = blockOf ByLanes (Pitch.held rate 0.0<hertz>) start 0L 9
    let sine steps = PhaseSine.number PhaseSine.sine (Phase.ofSteps steps)
    same (Array.create 9 (sine 0x10000000u) |> patternsOf) (patternsOf still)
    same start stillEnd
    let alternating, alternatingEnd = blockOf ByLanes (Pitch.held rate 24000.0<hertz>) start 0L 9
    same ([| for index in 0..8 -> sine (0x10000000u + uint32 index * 0x80000000u) |] |> patternsOf) (patternsOf alternating)
    same (Phase.ofSteps (0x10000000u + 9u * 0x80000000u)) alternatingEnd
    let quarters, quartersEnd = blockOf ByNumbers (Pitch.held rate 12000.0<hertz>) start 0L 9
    same ([| for index in 0..8 -> sine (0x10000000u + uint32 index * 0x40000000u) |] |> patternsOf) (patternsOf quarters)
    same (Phase.ofSteps (0x10000000u + 9u * 0x40000000u)) quartersEnd
