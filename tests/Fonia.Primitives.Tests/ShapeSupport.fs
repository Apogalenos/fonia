module Fonia.Primitives.Tests.ShapeSupport

open System
open FsCheck.FSharp
open Xunit
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// The shapes under test, so that one set of checks serves each of them (a span cannot be passed as a function value).
/// </summary>
type Shape =
    | BandLimitedSaw
    | BandLimitedPulse of Duty
    | BandLimitedTriangle

let lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

/// <summary>
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let rateOf hertz =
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
let rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// A block of a shape, by one of the two forms.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="form">The form that fills the block.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block and the phase after its last sample.</returns>
let blockOf shape form pitch phase clock length =
    let target = Array.create length -99.0f
    let clock = clock * 1L<sample>

    let next =
        match shape, form with
        | BandLimitedSaw, ByNumbers -> Saw.fillNumbers pitch phase clock (Span<float32> target)
        | BandLimitedSaw, ByLanes -> Saw.fillLanes pitch phase clock (Span<float32> target)
        | BandLimitedPulse duty, ByNumbers -> Pulse.fillNumbers duty pitch phase clock (Span<float32> target)
        | BandLimitedPulse duty, ByLanes -> Pulse.fillLanes duty pitch phase clock (Span<float32> target)
        | BandLimitedTriangle, ByNumbers -> Triangle.fillNumbers pitch phase clock (Span<float32> target)
        | BandLimitedTriangle, ByLanes -> Triangle.fillLanes pitch phase clock (Span<float32> target)

    target, next

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The steps of a held pitch, as a pitch.
/// </summary>
/// <param name="steps">The increment.</param>
/// <returns>The held pitch.</returns>
let heldSteps steps = Held(Phase.ofSteps steps)

let pitches =
    let rates = Gen.elements [ 44100; 48000; 96000; 44101; 7 ]

    Gen.oneof
        [ Gen.map2 (fun hertz unit -> Pitch.held (rateOf hertz) (float unit / 1000.0 * float hertz * 1.0<hertz>)) rates (Gen.choose (-1500, 1500))
          Gen.map heldSteps (Gen.elements [ 0u; 1u; 0x10000000u; 0x3FFFFFFFu; 0x7FFFFFFFu; 0x80000000u; 0x80000001u; 0xFFFFFFFFu; 0xF0000000u ])
          Gen.map3
              (fun hertz (first, last) (startSample, length) -> Pitch.gliding (rateOf hertz) (rampOf (int64 startSample) (float first / 10.0) (int64 (startSample + length)) (float last / 10.0)))
              rates
              (Gen.zip (Gen.choose (-90000, 90000)) (Gen.choose (-90000, 90000)))
              (Gen.zip (Gen.choose (0, 100)) (Gen.choose (0, 200))) ]

/// <summary>
/// Whether any cut of a span into two blocks gives the same bits and the same last phase as the whole, in both forms.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="length">The length of the whole.</param>
/// <param name="cut">The length of the first block, from 0 to the length.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <returns>True when both forms agree with the whole.</returns>
let cutAgrees shape pitch length cut start clock =
    let phase = Phase.ofSteps (uint32 start)
    let clock = int64 clock

    [ ByNumbers; ByLanes ]
    |> List.forall (fun form ->
        let whole, wholeEnd = blockOf shape form pitch phase clock length
        let head, middle = blockOf shape form pitch phase clock cut
        let tail, tailEnd = blockOf shape form pitch middle (clock + int64 cut) (length - cut)
        patternsOf whole = patternsOf (Array.append head tail) && wholeEnd = tailEnd)

/// <summary>
/// Checks that every run of three of the pinned block lengths equals the whole, at a held and at a gliding pitch, in both
/// forms.
/// </summary>
/// <param name="shape">The shape.</param>
let everyRunOfThreeEqualsTheWhole shape =
    let held = Pitch.held (rateOf 48000) 1234.5<hertz>
    let gliding = Pitch.gliding (rateOf 44101) (rampOf 20L 300.0 120L -4000.0)
    let backward = Pitch.gliding (rateOf 48000) (rampOf 0L 900.0 60L -9000.0)

    for pitch in [ held; gliding; backward ] do
        for form in [ ByNumbers; ByLanes ] do
            for first in lengths do
                for second in lengths do
                    for third in lengths do
                        let phase = Phase.ofSteps 0xFFFFFF00u
                        let whole, wholeEnd = blockOf shape form pitch phase 7L (first + second + third)
                        let one, afterOne = blockOf shape form pitch phase 7L first
                        let two, afterTwo = blockOf shape form pitch afterOne (7L + int64 first) second
                        let three, afterThree = blockOf shape form pitch afterTwo (7L + int64 (first + second)) third
                        same (patternsOf whole) (patternsOf (Array.concat [ one; two; three ]))
                        same wholeEnd afterThree

/// <summary>
/// Checks that the vector form gives the bits of the scalar form and the same last phase, on every pinned length.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
let formsAgree shape pitch start =
    for length in lengths @ [ 64; 100; 257 ] do
        let phase = Phase.ofSteps start
        let byNumbers, numbersEnd = blockOf shape ByNumbers pitch phase 11L length
        let byLanes, lanesEnd = blockOf shape ByLanes pitch phase 11L length
        same (patternsOf byNumbers) (patternsOf byLanes)
        same numbersEnd lanesEnd

let unitOfRounding = Math.Pow(2.0, -24.0)

/// <summary>
/// The increment of the sample at an index, from the pitch's own function of the clock.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="clock">The clock of the first sample of the block.</param>
/// <param name="index">The index from the start of the block; minus one is the sample before the block.</param>
/// <returns>The steps.</returns>
let incrementOf pitch clock index =
    let (Phase.Phase steps) = Pitch.incrementAt pitch ((clock + int64 index) * 1L<sample>)
    steps

/// <summary>
/// The phases of the samples of a block and the increments that lead to and leave each, from the start phase by exact sums.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>For each sample, its steps, the increment that led to it and the increment that leaves it.</returns>
let flanked pitch start clock length =
    let leaving = Array.init length (incrementOf pitch clock)
    let led = Array.init length (fun index -> incrementOf pitch clock (index - 1))

    let steps = Array.scan (fun sum increment -> sum + increment) start leaving
    Array.init length (fun index -> Array.item index steps, Array.item index led, Array.item index leaving)

let rate = rateOf 48000

let cases =
    [ "held, 1 kHz", Pitch.held rate 1000.0<hertz>
      "held, 9 kHz", Pitch.held rate 9000.0<hertz>
      "held, a quarter of the rate", Pitch.held rate 12000.0<hertz>
      "held, half the rate", Pitch.held rate 24000.0<hertz>
      "held, backward 3 kHz", Pitch.held rate -3000.0<hertz>
      "held, backward 23 kHz", Pitch.held rate -23000.0<hertz>
      "held, zero", Pitch.held rate 0.0<hertz>
      "held, eight steps", heldSteps 8u
      "held, a thousand steps", heldSteps 1000u
      "gliding fast up", Pitch.gliding rate (rampOf 5L 1500.0 69L 21000.0)
      "gliding fast down", Pitch.gliding rate (rampOf 0L 20000.0 80L 700.0)
      "gliding through zero", Pitch.gliding rate (rampOf 0L 5000.0 200L -5000.0)
      "gliding at 96 kHz", Pitch.gliding (rateOf 96000) (rampOf 10L 100.0 250L 30000.0) ]

let starts = [ 0u; 0x12345679u; 0xFFFFF000u; 0xFFFFFF00u; 0xFFFFFF07u; 0x7FFFFFFFu ]

