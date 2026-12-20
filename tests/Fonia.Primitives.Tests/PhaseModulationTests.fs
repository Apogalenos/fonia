module Fonia.Primitives.Tests.PhaseModulationTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Analysis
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
/// A block of the operator by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="pitch">How the carrier's pitch moves.</param>
/// <param name="index">The index in turns.</param>
/// <param name="phase">The carrier's phase of the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="modulation">The modulating values.</param>
/// <returns>The block, as long as the modulation, and the carrier's phase after its last sample.</returns>
let private blockOf form pitch index phase clock modulation =
    let target = Array.create (Array.length modulation) -99.0f

    let next =
        match form with
        | ByNumbers -> PhaseModulation.fillNumbers pitch index phase (clock * 1L<sample>) (ReadOnlySpan<float32> modulation) (Span<float32> target)
        | ByLanes -> PhaseModulation.fillLanes pitch index phase (clock * 1L<sample>) (ReadOnlySpan<float32> modulation) (Span<float32> target)

    target, next

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The carrier's pitch, the index, the modulating values, and the stored rows of one stored phase-modulation vector.
/// </summary>
/// <param name="name">The vector's name.</param>
/// <returns>The pitch, the index, the modulation, the start phase and the rows
/// [n, modulator, offset, carrierPhase, phase, value, rate, frequency, index, startPhase].</returns>
let private stored name =
    let table = rows 10 name
    let row = table[0]
    Pitch.held (rateOf (int row[6])) (row[7] * 1.0<hertz>), float32 row[8], table |> Array.map (fun each -> float32 each[1]), Phase.ofSteps (uint32 row[9]), table

let private names = [ for rate in [ 48000; 44101 ] do for case in [ "a"; "b"; "c"; "d"; "e" ] -> $"oscillators/pm-{rate}-{case}" ]

let private vectors = names |> List.map (fun name -> name, stored name)

/// <summary>
/// The vectors where a candidate, which makes a block from the pitch, the index, the start phase and the modulation, is
/// not the stored one: not equal to the phase sine of the stored phase where the stored phase is the carrier's plus the
/// stored offset, or more than the limit from the stored value.
/// </summary>
/// <param name="make">The function that makes the block.</param>
/// <returns>The names of the vectors it gets wrong.</returns>
/// <remarks>
/// The limit is the 2.4 units in the last place of the phase sine (P1.S08; see SineOscillatorTests): the phase, with its
/// offset, is an exact integer and is the same as the reference's, so the operator adds nothing to it.
/// </remarks>
let private wrongOn make =
    [ for name, (pitch, index, modulation, start, table) in vectors do
          let block = make pitch index start modulation
          let exactPhase = table |> Array.map (fun row -> PhaseSine.number PhaseSine.sine (Phase.ofSteps (uint32 row[4])))
          let within = table |> Array.mapi (fun at row -> unitsOfError row[5] (float (Array.item at block))) |> Array.max <= limitOfPhaseSine

          if not (within && patternsOf block = patternsOf exactPhase) then
              yield name ]

/// <summary>
/// The operator under test, by both forms, which must agree bit for bit.
/// </summary>
/// <param name="pitch">How the carrier's pitch moves.</param>
/// <param name="index">The index in turns.</param>
/// <param name="start">The carrier's phase of the first sample.</param>
/// <param name="modulation">The modulating values.</param>
/// <returns>The block.</returns>
let private ofCode pitch index start modulation =
    let byNumbers, _ = blockOf ByNumbers pitch index start 0L modulation
    let byLanes, _ = blockOf ByLanes pitch index start 0L modulation
    same (patternsOf byNumbers) (patternsOf byLanes)
    byLanes

/// <summary>
/// The carrier's phase at each sample of a held pitch, by hand.
/// </summary>
/// <param name="pitch">The held pitch.</param>
/// <param name="start">The carrier's phase of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The steps of each sample.</returns>
let private carrierPhases pitch start length =
    match pitch, start with
    | Held(Phase.Phase step), Phase.Phase first -> Array.init length (fun at -> first + uint32 at * step)
    | Gliding _, _ -> failwith "the stored vectors are held"

/// <summary>
/// A planted wrong answer for the offset: the processor's conversion of the scaled value to a signed integer.
/// </summary>
/// <param name="turns">The modulating value times the index, in turns.</param>
/// <returns>The steps.</returns>
let private processorConversion turns = uint32 (int64 (turns * 4294967296.0f))

/// <summary>
/// A planted wrong answer for the offset: the scaled value truncated in place of rounded.
/// </summary>
/// <param name="turns">The modulating value times the index, in turns.</param>
/// <returns>The steps.</returns>
let private truncatedOffset turns =
    let scaled = float turns * 4294967296.0

    match Double.IsFinite scaled with
    | true -> uint32 (int64 (Math.IEEERemainder(Math.Truncate scaled, 4294967296.0)))
    | false -> 0u

/// <summary>
/// The vectors whose stored offsets differ from those of a candidate conversion.
/// </summary>
/// <param name="convert">The conversion under test, from the value times the index in turns to steps.</param>
/// <returns>The names.</returns>
let private wrongOffsets convert =
    [ for name, (_, index, modulation, _, table) in vectors do
          let actual = modulation |> Array.map (fun value -> convert (value * index))

          if actual <> (table |> Array.map (fun row -> uint32 row[2])) then
              yield name ]

/// <summary>
/// A planted wrong answer: the offset taken into the phase that runs on, as a feedback of the modulation into the
/// accumulator would, so that the carrier drifts.
/// </summary>
/// <param name="pitch">The held pitch.</param>
/// <param name="index">The index in turns.</param>
/// <param name="start">The carrier's phase of the first sample.</param>
/// <param name="modulation">The modulating values.</param>
/// <returns>The block.</returns>
let private offsetAccumulated pitch index start modulation =
    match pitch, start with
    | Held(Phase.Phase step), Phase.Phase first ->
        modulation
        |> Array.scan (fun steps value -> steps + step + PhaseOffset.ofNumber (value * index)) first
        |> Array.take (Array.length modulation)
        |> Array.map (fun steps -> PhaseSine.number PhaseSine.sine (Phase.ofSteps steps))
    | Gliding _, _ -> failwith "the stored vectors are held"

/// <summary>
/// A planted wrong answer: the index applied twice.
/// </summary>
/// <param name="pitch">The held pitch.</param>
/// <param name="index">The index in turns.</param>
/// <param name="start">The carrier's phase of the first sample.</param>
/// <param name="modulation">The modulating values.</param>
/// <returns>The block.</returns>
let private indexTwice pitch index start modulation = ofCode pitch (index * index) start modulation

/// <summary>
/// At the stored pitches, indices and modulations the operator holds exactly the integer phase of the reference,
/// carrier plus offset, at every sample of every vector, in both forms, and is within the limit of the phase sine of the
/// stored value.
/// </summary>
[<Fact>]
let ``the operator holds exactly the integer phase of the stored vectors`` () =
    same 10 vectors.Length
    same [] (wrongOn ofCode)

/// <summary>
/// The stored offsets are the offsets of the code's conversion of the modulating value times the index: the reference
/// and the code agree on the conversion of every stored sample, whole turns, infinities and zeros of both signs included.
/// </summary>
[<Fact>]
let ``the offset of each stored sample is the stored offset`` () =
    same [] (wrongOffsets PhaseOffset.ofNumber)

/// <summary>
/// Planted wrong answers: the processor's conversion and a truncated offset are refused by the check of the stored
/// offsets (one step of 2^-32 of a turn does not move a single-precision sine, so the offsets themselves are compared), and
/// an offset taken into the running phase and the index applied twice are refused by the check of the stored samples.
/// </summary>
[<Fact>]
let ``the check refuses the processor's conversion, a truncation, an accumulated offset and a doubled index`` () =
    for name, wrong in [ "processor conversion", processorConversion; "truncated", truncatedOffset ] do
        if (wrongOffsets wrong).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

    for name, wrong in [ "accumulated offset", offsetAccumulated; "index twice", indexTwice ] do
        if (wrongOn wrong).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

let private cases =
    let values = Gen.frequency [ 6, Gen.map (fun unit -> float32 unit / 1000.0f) (Gen.choose (-2000, 2000)); 1, Gen.elements [ 0.0f; -0.0f; 1.0f; -1.0f; 1e30f; 0.5f; 8388608.5f; Single.NaN ] ]
    let indices = Gen.elements [ 0.0f; 0.1f; 0.5f; 1.0f; 3.7f; 1000.0f; 1e8f ]
    let rampOf startSample first endSample last = match Ramp.create (startSample * 1L<sample>) first (endSample * 1L<sample>) last with Ok ramp -> ramp | Error error -> failwith $"%A{error}"

    let pitches =
        Gen.oneof
            [ Gen.map (fun unit -> Pitch.held (rateOf 48000) (float unit * 1.7<hertz>)) (Gen.choose (-20000, 20000))
              Gen.map2 (fun first last -> Pitch.gliding (rateOf 44101) (rampOf 10L (float first) 90L (float last))) (Gen.choose (-9000, 9000)) (Gen.choose (-9000, 9000)) ]

    Gen.zip3 (Gen.zip pitches indices) (Gen.zip (Gen.choose (0, Int32.MaxValue)) (Gen.choose (0, 120))) (Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.zip (Gen.arrayOfLength length values) (Gen.choose (0, length))))

/// <summary>
/// Any cut of a block, with the modulation cut where it is, the second part begun from the carrier's phase the first
/// returned on the clock where it stopped, gives the same bits and the same last phase as the whole, in both forms, at a
/// held and a gliding pitch, with any index, and with modulating values of every kind.
/// </summary>
[<Property>]
let ``a block cut anywhere gives the same bits and the same final phase`` () =
    Prop.forAll (Arb.fromGen cases) (fun ((pitch, index), (start, clock), (modulation, cut)) ->
        let phase = Phase.ofSteps (uint32 start)
        let clock = int64 clock

        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole, wholeEnd = blockOf form pitch index phase clock modulation
            let head, middle = blockOf form pitch index phase clock modulation[.. cut - 1]
            let tail, tailEnd = blockOf form pitch index middle (clock + int64 cut) modulation[cut..]
            patternsOf whole = patternsOf (Array.append head tail) && wholeEnd = tailEnd))

/// <summary>
/// The pinned block lengths 0, 1, 3, 4, 5, 7, 8, 9, 15, 16, 17, 31, 32, 33 and an odd length, three in a row in every order,
/// give the bits and the final phase of one block of their sum.
/// </summary>
[<Fact>]
let ``every run of three of the pinned block lengths equals the whole`` () =
    let lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]
    let pitch = Pitch.held (rateOf 48000) 1234.5<hertz>
    let modulation = Array.init 111 (fun at -> float32 (at % 23 - 11) / 7.0f)

    for form in [ ByNumbers; ByLanes ] do
        for first in lengths do
            for second in lengths do
                for third in lengths do
                    let total = first + second + third
                    let phase = Phase.ofSteps 0xFFFFFF00u
                    let whole, wholeEnd = blockOf form pitch 2.5f phase 7L modulation[.. total - 1]
                    let one, afterOne = blockOf form pitch 2.5f phase 7L modulation[.. first - 1]
                    let two, afterTwo = blockOf form pitch 2.5f afterOne (7L + int64 first) modulation[first .. first + second - 1]
                    let three, afterThree = blockOf form pitch 2.5f afterTwo (7L + int64 (first + second)) modulation[first + second .. total - 1]
                    same (patternsOf whole) (patternsOf (Array.concat [ one; two; three ]))
                    same wholeEnd afterThree

/// <summary>
/// An index of zero, or a modulation of zeros, gives the sine oscillator of the same pitch, bit for bit and phase for
/// phase.
/// </summary>
[<Fact>]
let ``no modulation is the sine oscillator`` () =
    let pitch = Pitch.held (rateOf 44101) 3000.25<hertz>
    let start = Phase.ofSteps 12345u
    let plain = Array.create 77 0.0f
    SineOscillator.fillLanes pitch start 0L<sample> (Span<float32> plain) |> ignore
    let silent, silentEnd = blockOf ByLanes pitch 3.0f start 0L (Array.create 77 0.0f)
    let unindexed, unindexedEnd = blockOf ByLanes pitch 0.0f start 0L (Array.init 77 (fun at -> float32 at / 3.0f))
    same (patternsOf plain) (patternsOf silent)
    same (patternsOf plain) (patternsOf unindexed)
    same silentEnd unindexedEnd

/// <summary>
/// As many samples are written as both spans hold, none beyond, and the phase returned is the one after the last written.
/// </summary>
[<Fact>]
let ``a modulation shorter or longer than the target is made as long as both hold`` () =
    let pitch = Pitch.held (rateOf 48000) 1000.0<hertz>
    let modulation = Array.init 20 (fun at -> float32 at / 10.0f)

    for targetLength in [ 0; 3; 7; 20; 21; 40 ] do
        for form in [ ByNumbers; ByLanes ] do
            let target = Array.create targetLength -99.0f

            let next =
                match form with
                | ByNumbers -> PhaseModulation.fillNumbers pitch 1.5f Phase.zero 0L<sample> (ReadOnlySpan<float32> modulation) (Span<float32> target)
                | ByLanes -> PhaseModulation.fillLanes pitch 1.5f Phase.zero 0L<sample> (ReadOnlySpan<float32> modulation) (Span<float32> target)

            let written = min 20 targetLength
            let expected, expectedEnd = blockOf form pitch 1.5f Phase.zero 0L modulation[.. written - 1]
            same (patternsOf expected) (patternsOf target[.. written - 1])
            same (Array.create (targetLength - written) -99.0f) target[written..]
            same expectedEnd next

let private pointCount = 4096

let private spectralRate = 65536

/// <summary>
/// The line amplitudes of a frame, as the coefficients of sines: bin k of the transform of a sine of N points and
/// amplitude b has the value minus i N b over two, so b is minus twice the imaginary part over N, and the real part is
/// the error.
/// </summary>
/// <param name="samples">The frame.</param>
/// <returns>For each bin from zero to half the frame, the coefficient of the sine and the real part scaled the same way.</returns>
let private lines samples =
    let block =
        match Block.ofPoints (samples |> Array.map (fun sample -> Complex(float sample, 0.0))) with
        | Ok block -> block
        | Error error -> failwith $"the frame is refused: %A{error}"

    let points = Fourier.forward block |> Block.points
    [| for bin in 0 .. pointCount / 2 -> -2.0 * points[bin].Imaginary / float pointCount, 2.0 * points[bin].Real / float pointCount |]

/// <summary>
/// The error of the frame's samples, analysed before the run: the carrier's phase is exact; the phase sine adds at most
/// 2.4 units in the last place, which is at most 2.4 times 2 to the power -23 of a value no larger than one; the
/// modulator is the same kernel, so its value has that error, which the index (in radians I, here I over two pi in turns)
/// carries into the phase, and the product of the modulator and the index has one rounding of half a unit in the last
/// place; the index of the engine is the float32 nearest I over two pi, one more rounding; the offset's rounding to a
/// step is 2 pi over 2^33 radians.
/// </summary>
/// <param name="index">The index of the theory, in radians.</param>
/// <returns>The bound on the error of any sample.</returns>
let private sampleError index =
    let sine = 2.4 * Math.Pow(2.0, -23.0)
    let rounding = Math.Pow(2.0, -24.0)
    sine + index * (sine + rounding + rounding) + 2.0 * Math.PI * Math.Pow(2.0, -33.0)

let private transformError = 1e-12

/// <summary>
/// The spectrum of a steady modulated tone at pitches that fit whole periods in the frame equals the stored partial
/// amplitudes of the closed form, line by line, within the bound that follows from the kernels' error and the
/// transform's; every bin that holds no partial, the direct current and the real parts are within the same bound of zero.
/// </summary>
[<Fact>]
let ``the spectrum of a modulated tone is the stored partials within the bound of the kernels`` () =
    let checkedLines = ref 0

    for carrier, modulator in [ 1, 1; 1, 2; 2, 1; 3, 2; 5, 4 ] do
        let table = rows 401 $"numerics/fm-partials-{carrier}-{modulator}"

        for fundamental in [ 32.0; 64.0 ] do
            let spacing = int (fundamental / (float spectralRate / float pointCount))
            let rate = rateOf spectralRate

            for row in table |> Array.filter (fun each -> List.contains each[0] [ 0.5; 1.0; 2.0; 3.0 ]) do
                let theory = row[0]
                let modulating = Array.zeroCreate pointCount
                SineOscillator.fillLanes (Pitch.held rate (fundamental * float modulator * 1.0<hertz>)) Phase.zero 0L<sample> (Span<float32> modulating) |> ignore
                let tone = Array.zeroCreate pointCount
                PhaseModulation.fillLanes (Pitch.held rate (fundamental * float carrier * 1.0<hertz>)) (float32 (theory / (2.0 * Math.PI))) Phase.zero 0L<sample> (ReadOnlySpan<float32> modulating) (Span<float32> tone) |> ignore
                let bound = 2.0 * sampleError theory + transformError

                lines tone
                |> Array.iteri (fun bin (coefficient, real) ->
                    let expected = if bin > 0 && bin % spacing = 0 && bin / spacing <= 400 then row[bin / spacing] else 0.0
                    let off = max (abs (coefficient - expected)) (abs real)

                    if off > bound then
                        Assert.Fail $"C:M {carrier}:{modulator}, fundamental {fundamental}, index {theory}, bin {bin}: off by {off}, above {bound}"

                    checkedLines.Value <- checkedLines.Value + 1)

    same true (checkedLines.Value > 80000)

/// <summary>
/// A planted wrong answer on the spectrum: an index twice as large moves the partials, and the same check refuses it.
/// </summary>
[<Fact>]
let ``the spectrum check refuses a doubled index`` () =
    let rate = rateOf spectralRate
    let table = rows 401 "numerics/fm-partials-1-1"
    let row = table |> Array.find (fun each -> each[0] = 2.0)
    let modulating = Array.zeroCreate pointCount
    SineOscillator.fillLanes (Pitch.held rate 32.0<hertz>) Phase.zero 0L<sample> (Span<float32> modulating) |> ignore
    let tone = Array.zeroCreate pointCount
    PhaseModulation.fillLanes (Pitch.held rate 32.0<hertz>) (float32 (4.0 / (2.0 * Math.PI))) Phase.zero 0L<sample> (ReadOnlySpan<float32> modulating) (Span<float32> tone) |> ignore
    let bound = 2.0 * sampleError 2.0 + transformError
    let worst = lines tone |> Array.mapi (fun bin (coefficient, _) -> abs (coefficient - (if bin > 0 && bin % 2 = 0 && bin / 2 <= 400 then row[bin / 2] else 0.0))) |> Array.max
    same true (worst > 100.0 * bound)
