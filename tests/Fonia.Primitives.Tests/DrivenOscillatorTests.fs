module Fonia.Primitives.Tests.DrivenOscillatorTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.ShapeSupport
open Fonia.Primitives.Tests.DrivenSupport
open Fonia.Vectors

/// <summary>
/// The stored input words of one hash case, each as a uint32 read little-endian.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The words.</returns>
let private storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash of one hash case.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The hash, trimmed of its line ending.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// The float32 whose bit pattern is a stored word.
/// </summary>
/// <param name="word">The word.</param>
/// <returns>The number.</returns>
let private singleOfWord word = BitConverter.UInt32BitsToSingle word

/// <summary>
/// The driven shape of a stored case, the rate, the first phase, the frequencies and what the case holds beside them.
/// </summary>
/// <param name="kind">The oscillator's name in the file name.</param>
/// <param name="words">The stored input words: tag 4, rate, start phase, clock, length, extra, the frequencies, and the modulation of the operator.</param>
/// <returns>The shape, the rate, the phase and the frequencies.</returns>
let private decodeCase kind words =
    same 4u (Array.item 0 words)
    let length = int (Array.item 4 words)
    let frequencies = Array.sub words 6 length |> Array.map singleOfWord

    let shape =
        match kind with
        | "sine" -> DrivenSine
        | "operator" -> DrivenOperator(singleOfWord (Array.item 5 words), Array.sub words (6 + length) length |> Array.map singleOfWord)
        | "saw" -> DrivenSaw
        | "pulse" -> DrivenPulse(dutyOf (Array.item 5 words))
        | "triangle" -> DrivenTriangle
        | other -> failwith $"a stored hash has an unknown oscillator {other}"

    shape, rateOf (int (Array.item 1 words)), Phase.ofSteps (Array.item 2 words), frequencies

let private kinds = [ "sine"; "operator"; "saw"; "pulse"; "triangle" ]

let private signalShapes = [ "constant"; "ramped"; "stepped"; "edges" ]

/// <summary>
/// For each of the twenty stored cases, both forms write the block whose bit patterns give the hash that the independent Python stored.
/// </summary>
[<Fact>]
let ``a driven oscillator gives the stored hash of each oscillator and each signal by both forms`` () =
    for kind in kinds do
        for signal in signalShapes do
            let name = $"driven-{kind}-{signal}"
            let shape, rate, phase, frequencies = decodeCase kind (storedInput name)
            same 1027 frequencies.Length

            for form in [ ByNumbers; ByLanes ] do
                StoredHash.expectHash (storedHash name) (fst (drivenBlock shape form rate frequencies phase))

/// <summary>
/// The twenty stored hashes differ from one another.
/// </summary>
[<Fact>]
let ``the twenty stored driven hashes differ from each other`` () =
    let hashes = [ for kind in kinds do for signal in signalShapes -> storedHash $"driven-{kind}-{signal}" ]
    same 20 (hashes |> List.distinct |> List.length)

/// <summary>
/// The increment of a signal's sample, worked by hand from R1 and R4: the exact quotient rounded to the nearest, ties to even.
/// </summary>
[<Fact>]
let ``the increment of a signal sample is the rounded quotient held within half the rate`` () =
    let cases =
        [ 48000, 440.0f, 39370534u
          48000, 1.0f, 89478u
          48000, -1.0f, 4294877818u
          48000, 0.0f, 0u
          48000, -0.0f, 0u
          48000, 5000.5f, 447437166u
          44101, 1000.0f, 97389340u
          96000, 0.5f, 22370u
          48000, 24000.0f, 2147483648u
          48000, -24000.0f, 2147483648u
          96000, 48000.0f, 2147483648u ]

    for hertz, frequency, expected in cases do
        let (Phase.Phase found) = PhaseIncrement.ofSignal (rateOf hertz) frequency
        same expected found

/// <summary>
/// A value beyond half the rate is held to the bound of its sign, an infinity likewise, and a not-a-number is no motion.
/// </summary>
[<Fact>]
let ``a frequency beyond half the rate is held to it and a not-a-number stands still`` () =
    let rate = rateOf 48000
    let increment frequency = PhaseIncrement.ofSignal rate frequency
    let bound = increment 24000.0f

    for beyond in [ 24000.5f; 30000.0f; 1.0e30f; Single.MaxValue; infinityf ] do
        same bound (increment beyond)

    for beyond in [ -24000.5f; -30000.0f; -1.0e30f; Single.MinValue; -infinityf ] do
        same bound (increment beyond)

    same Phase.zero (increment nanf)
    same Phase.zero (increment (BitConverter.UInt32BitsToSingle 0xFFC00001u))

/// <summary>
/// Inside the range the increment of a signal sample is the increment of the held frequency, for every single drawn from the range.
/// </summary>
[<Property(MaxTest = 500)>]
let ``inside the range a signal sample has the held increment of its frequency`` () =
    let samples = Gen.choose (-2400000, 2400000) |> Gen.map (fun hundredths -> float32 hundredths / 100.0f)

    Prop.forAll (Arb.fromGen samples) (fun frequency ->
        let rate = rateOf 48000
        PhaseIncrement.ofSignal rate frequency = PhaseIncrement.ofFrequency rate (float frequency * 1.0<hertz>))

let private edgeValues =
    [ 24000.0f; -24000.0f; 24000.5f; -30000.0f; infinityf; -infinityf; nanf; 1.0e30f; 0.0f; -0.0f; 1.0e-30f; -1.0e-30f; 12000.0f; 23999.9f; -23999.9f; 1.0f; Single.MaxValue; Single.Epsilon ]

let private signals =
    let ordinary = Gen.choose (-2400000, 2400000) |> Gen.map (fun hundredths -> float32 hundredths / 100.0f)
    let one = Gen.frequency [ 6, ordinary; 2, Gen.elements edgeValues ]
    Gen.sized (fun size -> Gen.choose (0, min size 260) |> Gen.bind (fun length -> Gen.listOfLength length one |> Gen.map Array.ofList))

let private signalsWithPhases =
    Gen.zip signals (Gen.elements [ 0u; 1u; 0x7FFFFFF0u; 0x12345678u; 0xFFFFF000u; 0xFFFFFFFFu ])

/// <summary>
/// For every oscillator and every signal drawn, the form by numbers and the form by lanes write the same bits and leave the same phase.
/// </summary>
[<Property(MaxTest = 300)>]
let ``the form by lanes equals the form by numbers for every driven oscillator`` () =
    Prop.forAll (Arb.fromGen signalsWithPhases) (fun (frequencies, start) ->
        let rate = rateOf 48000
        let phase = Phase.ofSteps start

        allDriven frequencies.Length
        |> List.forall (fun shape ->
            let numbers, afterNumbers = drivenBlock shape ByNumbers rate frequencies phase
            let lanes, afterLanes = drivenBlock shape ByLanes rate frequencies phase
            bitsOf numbers = bitsOf lanes && afterNumbers = afterLanes))

/// <summary>
/// Whatever the cuts, the pieces written one after the other with the phase carried equal the whole block bit for bit and leave the same phase.
/// </summary>
[<Property(MaxTest = 300)>]
let ``any cut of a driven block gives the bits of the whole block`` () =
    let drawn =
        signalsWithPhases
        |> Gen.bind (fun (frequencies, start) ->
            Gen.listOf (Gen.choose (0, frequencies.Length))
            |> Gen.map (fun cuts -> frequencies, start, cuts |> List.sort |> List.distinct))

    Prop.forAll (Arb.fromGen drawn) (fun (frequencies, start, cuts) ->
        let rate = rateOf 48000
        let phase = Phase.ofSteps start
        let edges = (0 :: cuts) @ [ frequencies.Length ] |> List.pairwise

        allDriven frequencies.Length
        |> List.forall (fun shape ->
            [ ByNumbers; ByLanes ]
            |> List.forall (fun form ->
                let whole, wholeNext = drivenBlock shape form rate frequencies phase

                let pieces, pieceNext =
                    edges
                    |> List.fold
                        (fun (written, carried) (first, last) ->
                            let piece, next = drivenBlock (sliceOf shape first (last - first)) form rate (Array.sub frequencies first (last - first)) carried
                            written @ [ piece ], next)
                        ([], phase)

                bitsOf whole = bitsOf (Array.concat pieces) && wholeNext = pieceNext)))

let private rates = [ 48000; 44101; 96000; 8000 ]

let private constants = [ 440.25f; -3000.5f; 24000.0f; -24000.0f; 0.0f; -0.0f; 1.0e-30f; 17000.125f; 1.0f; 3999.5f ]

let private longLengths = lengths @ [ 63; 64; 65; 127; 128; 129; 1027 ]

/// <summary>
/// A driven oscillator fed a constant frequency inside the range equals the held oscillator of that frequency bit for bit, in both forms, at every length and phase, and leaves the same phase.
/// </summary>
[<Fact>]
let ``a driven oscillator fed a constant equals the held oscillator bit for bit`` () =
    for hertz in rates do
        let rate = rateOf hertz
        let inRange = constants |> List.filter (fun frequency -> abs (float frequency) <= float hertz / 2.0)

        for frequency in inRange do
            for length in longLengths do
                for start in [ 0u; 0x12345678u; 0xFFFFFFF0u ] do
                    let frequencies = Array.create length frequency
                    let pitch = Pitch.held rate (float frequency * 1.0<hertz>)

                    for shape in allDriven length do
                        for form in [ ByNumbers; ByLanes ] do
                            let driven, drivenNext = drivenBlock shape form rate frequencies (Phase.ofSteps start)
                            let steady, steadyNext = steadyBlock (steadyOf shape) form pitch (Phase.ofSteps start) length

                            if bitsOf driven <> bitsOf steady || drivenNext <> steadyNext then
                                Assert.Fail $"{shape} {form} at {hertz} Hz, {frequency} Hz, {length} samples, phase {start} differs from the held oscillator"

/// <summary>
/// A frequency beyond half the rate gives the block of half the rate, an infinity likewise, and a not-a-number the block of no motion, in every oscillator and both forms.
/// </summary>
[<Fact>]
let ``the edges of the range give the block of the bound they are held to`` () =
    let rate = rateOf 48000
    let heldTo = [ 24000.5f, 24000.0f; -30000.0f, -24000.0f; infinityf, 24000.0f; -infinityf, -24000.0f; 1.0e30f, 24000.0f; Single.MinValue, -24000.0f; nanf, 0.0f ]

    for given, bound in heldTo do
        for length in [ 1; 4; 37 ] do
            for shape in allDriven length do
                for form in [ ByNumbers; ByLanes ] do
                    let found, foundNext = drivenBlock shape form rate (Array.create length given) (Phase.ofSteps 0x01234567u)
                    let expected, expectedNext = drivenBlock shape form rate (Array.create length bound) (Phase.ofSteps 0x01234567u)

                    if bitsOf found <> bitsOf expected || foundNext <> expectedNext then
                        Assert.Fail $"{shape} {form}: {given} Hz is not held as {bound} Hz"

/// <summary>
/// A block of no samples leaves the phase it was given and writes nothing.
/// </summary>
[<Fact>]
let ``an empty driven block leaves the phase`` () =
    let rate = rateOf 48000

    for shape in allDriven 0 do
        for form in [ ByNumbers; ByLanes ] do
            let block, next = drivenBlock shape form rate [||] (Phase.ofSteps 77u)
            same 0 block.Length
            same (Phase.ofSteps 77u) next

/// <summary>
/// Two different frequency signals give different blocks, so a driven oscillator does read its signal.
/// </summary>
[<Fact>]
let ``a driven oscillator follows its signal`` () =
    let rate = rateOf 48000
    let low = Array.create 64 220.0f
    let high = Array.create 64 221.0f

    for shape in allDriven 64 do
        let first, _ = drivenBlock shape ByLanes rate low Phase.zero
        let second, _ = drivenBlock shape ByLanes rate high Phase.zero
        Assert.NotEqual<uint32[]>(bitsOf first, bitsOf second)
