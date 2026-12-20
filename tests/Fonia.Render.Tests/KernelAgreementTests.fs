module Fonia.Render.Tests.KernelAgreementTests

open System
open System.IO
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// A saw is the saw kernel's own block, and its phase is carried to the next block.
/// </summary>
[<Fact>]
let ``a saw is the kernel's block and carries its phase`` () =
    let plan = planOfPatch (Patch.saw (key "saw") (steady 110.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let pitch = Pitch.held (rateOf 48000) (110.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let phase = Saw.fillLanes pitch Phase.zero 0L<sample> (Span<float32>(expectedOne))
    Saw.fillLanes pitch phase 100L<sample> (Span<float32>(expectedTwo)) |> ignore
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// Noise is the noise kernel's own block from the absolute clock: the second block continues the stream.
/// </summary>
[<Fact>]
let ``noise is the kernel's block from the absolute clock`` () =
    let noiseKey = NoiseKey.ofSeed 7UL 3UL
    let plan = planOfPatch (Patch.noise noiseKey)
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    Noise.fillLanes noiseKey 0UL<sample> (Span<float32>(expectedOne))
    Noise.fillLanes noiseKey 100UL<sample> (Span<float32>(expectedTwo))
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// The blocks of a hundred and sixty samples of a sine oscillator at a steady frequency from the first state.
/// </summary>
/// <param name="hertz">The frequency in hertz.</param>
/// <returns>The block of 100 samples and the block of 60 samples.</returns>
let private sineBlocks hertz =
    let pitch = Pitch.held (rateOf 48000) (hertz * 1.0<hertz>)
    let one = Array.zeroCreate 100
    let two = Array.zeroCreate 60
    let phase = SineOscillator.fillLanes pitch Phase.zero 0L<sample> (Span<float32>(one))
    SineOscillator.fillLanes pitch phase 100L<sample> (Span<float32>(two)) |> ignore
    one, two

/// <summary>
/// A ramp is the ramp kernel's own block, read from the absolute clock across two steps.
/// </summary>
[<Fact>]
let ``a ramp is the kernel's block from the absolute clock`` () =
    let plan = planOfPatch (Patch.ramp (lineBetween 0L 0.0 160L 1.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let ramp = rampOf 0L 0.0 160L 1.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    Ramp.fillLanes ramp 0L<sample> (Span<float32>(expectedOne))
    Ramp.fillLanes ramp 100L<sample> (Span<float32>(expectedTwo))
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// An envelope of one straight and one exponential segment is the envelope kernel's own block, read from the absolute clock.
/// </summary>
[<Fact>]
let ``an envelope is the kernel's block from the absolute clock`` () =
    let segments =
        [ { TimedSegment.StartTime = real64 0.0
            EndTime = real64 (float 100 / 48000.0)
            Movement = Movement.Straight(real64 0.0, real64 1.0) }
          { TimedSegment.StartTime = real64 (float 100 / 48000.0)
            EndTime = real64 (float 150 / 48000.0)
            Movement = Movement.Exponential(real64 1.0, real64 -2.0) } ]

    let plan = planOfPatch (Patch.envelope segments)
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60

    let envelope =
        match
            Envelope.ofSegments
                [ StraightSegment(0L, 0.0, 100L, 1.0)
                  ExponentialSegment(100L, 1.0, 150L, -2.0) ]
        with
        | Ok envelope -> envelope
        | Error faults -> failwith $"an envelope of the test is refused: %A{faults}"

    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    Envelope.fillLanes envelope 0L<sample> (Span<float32>(expectedOne))
    Envelope.fillLanes envelope 100L<sample> (Span<float32>(expectedTwo))
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A gain of a sine is the gain kernel's own block, with the sine kernel's blocks as its source.
/// </summary>
[<Fact>]
let ``a gain is the kernel's block of the sine kernel's source`` () =
    let plan = planOfPatch (Operators.sequence (sineOf "g" 440.0) (Patch.gain 0.5f))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let sourceOne, sourceTwo = sineBlocks 440.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    Product.gainLanes 0.5f (ReadOnlySpan<float32>(sourceOne)) (Span<float32>(expectedOne))
    Product.gainLanes 0.5f (ReadOnlySpan<float32>(sourceTwo)) (Span<float32>(expectedTwo))
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A ramped gain of a sine is the ramped gain kernel's own block, read from the absolute clock with a scratch block of the caller's.
/// </summary>
[<Fact>]
let ``a ramped gain is the kernel's block of the sine kernel's source`` () =
    let line = lineBetween 0L 1.0 160L 0.0
    let plan = planOfPatch (Operators.sequence (sineOf "r" 440.0) (Patch.rampedGain line))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let ramp = rampOf 0L 1.0 160L 0.0
    let sourceOne, sourceTwo = sineBlocks 440.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let scratchOne = Array.zeroCreate 100
    let scratchTwo = Array.zeroCreate 60

    Product.rampedGainLanes
        ramp
        0L<sample>
        (Span<float32>(scratchOne))
        (ReadOnlySpan<float32>(sourceOne))
        (Span<float32>(expectedOne))

    Product.rampedGainLanes
        ramp
        100L<sample>
        (Span<float32>(scratchTwo))
        (ReadOnlySpan<float32>(sourceTwo))
        (Span<float32>(expectedTwo))

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A product of two sines is the multiply kernel's own block of the two sine kernels' blocks.
/// </summary>
[<Fact>]
let ``a multiply is the kernel's block of the two sine kernels' sources`` () =
    let plan =
        planOfPatch (Operators.sequence (Operators.alongside (sineOf "x" 300.0) (sineOf "y" 440.0)) Patch.multiply)

    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let firstOne, firstTwo = sineBlocks 300.0
    let secondOne, secondTwo = sineBlocks 440.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60

    Product.multiplyLanes
        (ReadOnlySpan<float32>(firstOne))
        (ReadOnlySpan<float32>(secondOne))
        (Span<float32>(expectedOne))

    Product.multiplyLanes
        (ReadOnlySpan<float32>(firstTwo))
        (ReadOnlySpan<float32>(secondTwo))
        (Span<float32>(expectedTwo))

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A sum of two sines is the sum kernel's own block of the two sine kernels' blocks.
/// </summary>
[<Fact>]
let ``an add is the kernel's block of the two sine kernels' sources`` () =
    let plan =
        planOfPatch (Operators.sequence (Operators.alongside (sineOf "x" 300.0) (sineOf "y" 440.0)) Patch.add)

    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let firstOne, firstTwo = sineBlocks 300.0
    let secondOne, secondTwo = sineBlocks 440.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60

    Sum.addLanes
        (ReadOnlySpan<float32>(firstOne))
        (ReadOnlySpan<float32>(secondOne))
        (Span<float32>(expectedOne))

    Sum.addLanes
        (ReadOnlySpan<float32>(firstTwo))
        (ReadOnlySpan<float32>(secondTwo))
        (Span<float32>(expectedTwo))

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A modulated sine is the amplitude modulation kernel's own block of the carrier and modulator sine kernels' blocks.
/// </summary>
[<Fact>]
let ``an amplitude modulation is the kernel's block of the two sine kernels' sources`` () =
    let plan =
        planOfPatch (
            Operators.sequence (Operators.alongside (sineOf "c" 300.0) (sineOf "d" 5.0)) (Patch.amplitudeModulate 0.5f)
        )

    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let carrierOne, carrierTwo = sineBlocks 300.0
    let modulatorOne, modulatorTwo = sineBlocks 5.0
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60

    Product.amplitudeModulateLanes
        0.5f
        (ReadOnlySpan<float32>(carrierOne))
        (ReadOnlySpan<float32>(modulatorOne))
        (Span<float32>(expectedOne))

    Product.amplitudeModulateLanes
        0.5f
        (ReadOnlySpan<float32>(carrierTwo))
        (ReadOnlySpan<float32>(modulatorTwo))
        (Span<float32>(expectedTwo))

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A phase-modulated sine is the operator kernel's own block, the modulator a sine, and its carrier phase carries to the next block.
/// </summary>
[<Fact>]
let ``an operator is the kernel's block with the phase carried to the next block`` () =
    let plan =
        planOfPatch (
            Operators.sequence (sineOf "m" 220.0) (Patch.operator (key "operator") (steady 330.0) 0.25f)
        )

    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let modulationOne, modulationTwo = sineBlocks 220.0
    let pitch = Pitch.held (rateOf 48000) (330.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60

    let phase =
        PhaseModulation.fillLanes
            pitch
            0.25f
            Phase.zero
            0L<sample>
            (ReadOnlySpan<float32>(modulationOne))
            (Span<float32>(expectedOne))

    PhaseModulation.fillLanes
        pitch
        0.25f
        phase
        100L<sample>
        (ReadOnlySpan<float32>(modulationTwo))
        (Span<float32>(expectedTwo))
    |> ignore

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A pulse is the pulse kernel's own block, and its phase is carried to the next block.
/// </summary>
[<Fact>]
let ``a pulse is the kernel's block and carries its phase`` () =
    let duty = dutyOf 0x40000000u
    let plan = planOfPatch (Patch.pulse (key "pulse") 0.25 (steady 110.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let pitch = Pitch.held (rateOf 48000) (110.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let phase = Pulse.fillLanes duty pitch Phase.zero 0L<sample> (Span<float32>(expectedOne))
    Pulse.fillLanes duty pitch phase 100L<sample> (Span<float32>(expectedTwo)) |> ignore
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A triangle is the triangle kernel's own block, and its phase is carried to the next block.
/// </summary>
[<Fact>]
let ``a triangle is the kernel's block and carries its phase`` () =
    let plan = planOfPatch (Patch.triangle (key "triangle") (steady 110.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let pitch = Pitch.held (rateOf 48000) (110.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let phase = Triangle.fillLanes pitch Phase.zero 0L<sample> (Span<float32>(expectedOne))
    Triangle.fillLanes pitch phase 100L<sample> (Span<float32>(expectedTwo)) |> ignore
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A bank is the additive bank kernel's own block from the start phases, and the phases carry to the next block.
/// </summary>
[<Fact>]
let ``a bank is the kernel's block and carries its phases`` () =
    let rate = rateOf 48000

    let specs =
        [ { PartialSpec.Tuning = steady 220.0
            Loudness = Loudness.Constant(real32 0.5f)
            StartSteps = 0u }
          { PartialSpec.Tuning = Tuning.Sweeping(lineBetween 0L 330.0 160L 440.0)
            Loudness = Loudness.Moving(lineBetween 0L 0.25 160L 0.75)
            StartSteps = 0x40000000u } ]

    let plan = planOfPatch (Patch.bank (key "bank") specs)
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60

    let bank =
        { Bank.Rate = rate
          Partials =
            [ { Partial.Frequency = PartialFrequency.Steady(220.0 * 1.0<hertz>)
                Level = PartialLevel.Constant 0.5f
                StartPhase = Phase.ofSteps 0u }
              { Partial.Frequency = PartialFrequency.Sweeping(rampOf 0L 330.0 160L 440.0)
                Level = PartialLevel.Moving(rampOf 0L 0.25 160L 0.75)
                StartPhase = Phase.ofSteps 0x40000000u } ] }

    let startPhases = AdditiveBank.startPhases bank
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let sinesOne = Array.zeroCreate 100
    let levelsOne = Array.zeroCreate 100
    let sinesTwo = Array.zeroCreate 60
    let levelsTwo = Array.zeroCreate 60

    let phases =
        AdditiveBank.fillLanes
            bank
            startPhases
            0L<sample>
            (Span<float32>(sinesOne))
            (Span<float32>(levelsOne))
            (Span<float32>(expectedOne))

    AdditiveBank.fillLanes
        bank
        phases
        100L<sample>
        (Span<float32>(sinesTwo))
        (Span<float32>(levelsTwo))
        (Span<float32>(expectedTwo))
    |> ignore

    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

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
let private storedKernelHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// The double whose bit pattern is two uint32 words, the low half first.
/// </summary>
/// <param name="low">The low 32 bits.</param>
/// <param name="high">The high 32 bits.</param>
/// <returns>The double.</returns>
let private doubleOfWords low high =
    let low, high = low &&& 0xFFFFFFFFu, high &&& 0xFFFFFFFFu
    BitConverter.Int64BitsToDouble((int64 high <<< 32) ||| int64 low)

/// <summary>
/// A 64-bit word whose halves are two uint32 words, the low half first.
/// </summary>
/// <param name="low">The low 32 bits.</param>
/// <param name="high">The high 32 bits.</param>
/// <returns>The word.</returns>
let private wordOfHalves low high = (uint64 high <<< 32) ||| uint64 low

/// <summary>
/// The rate, the tuning, the start phase, the clock, the length and the extra words of a stored oscillator case.
/// </summary>
type private OscillatorCase =
    {
        /// The sample rate in hertz.
        Rate: int
        /// The held or sweeping tuning.
        Tuning: Tuning
        /// The phase of the first sample.
        StartPhase: Phase
        /// The clock of the first sample.
        Clock: int64
        /// The length of the block.
        Length: int
        /// The words that follow the tuning words.
        Extra: uint32[]
    }

/// <summary>
/// Decodes a stored oscillator case from its words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The decoded case.</returns>
let private decodeOscillatorCase words =
    let rate = int (Array.item 1 words)
    let startPhase = Phase.ofSteps (Array.item 2 words)
    let clock = int64 (Array.item 3 words)
    let length = int (Array.item 4 words)

    match Array.item 0 words with
    | 0u ->
        { Rate = rate
          Tuning = steady (doubleOfWords (Array.item 5 words) (Array.item 6 words))
          StartPhase = startPhase
          Clock = clock
          Length = length
          Extra = Array.skip 7 words }
    | 1u ->
        let line =
            { Line.StartTime = real64 (float (int64 (Array.item 5 words)) / float rate)
              StartValue = real64 (doubleOfWords (Array.item 6 words) (Array.item 7 words))
              EndTime = real64 (float (int64 (Array.item 8 words)) / float rate)
              EndValue = real64 (doubleOfWords (Array.item 9 words) (Array.item 10 words)) }

        { Rate = rate
          Tuning = Tuning.Sweeping line
          StartPhase = startPhase
          Clock = clock
          Length = length
          Extra = Array.skip 11 words }
    | tag -> failwith $"a stored hash has an unknown tag {tag}"

/// <summary>
/// Decodes a stored noise case from its words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The key, the absolute index of the first sample and the length of the block.</returns>
let private decodeNoiseCase words =
    let first = wordOfHalves (Array.item 0 words) (Array.item 1 words)
    let second = wordOfHalves (Array.item 2 words) (Array.item 3 words)
    let start = wordOfHalves (Array.item 4 words) (Array.item 5 words)
    let length = int (Array.item 6 words)
    NoiseKey.ofSeed first second, start, length

/// <summary>
/// The plan of a patch compiled at a stated sample rate for 1000 samples, which must pass.
/// </summary>
/// <param name="rate">The sample rate in hertz.</param>
/// <param name="patch">The patch.</param>
/// <returns>The plan.</returns>
let private planAt rate patch =
    let draft =
        { draftFor patch with
            RateHertz = rate }

    planOf (Compile.compile (specificationOf draft))

/// <summary>
/// The output block of one step of a patch from the first state at a stated rate and length.
/// </summary>
/// <param name="rate">The sample rate in hertz.</param>
/// <param name="patch">The patch.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The output.</returns>
let private patchBlock rate patch length =
    let plan = planAt rate patch
    let one, _, _ = stepBlock plan (workspaceOf plan) (initialOf plan) length
    one

/// <summary>
/// A sine patch reproduces the stored hash of the held sine case that starts at clock and phase zero.
/// </summary>
[<Fact>]
let ``a sine patch reproduces the stored hash of the held case from the first state`` () =
    let name = "sine-oscillator-held-a"
    let case = decodeOscillatorCase (storedInput name)
    same Phase.zero case.StartPhase
    same 0L case.Clock
    let patch = Patch.sine (key "sine") case.Tuning
    same (storedKernelHash name) (hashOf (patchBlock case.Rate patch case.Length))

/// <summary>
/// A sine patch reproduces the stored hash of the gliding sine case that starts at clock and phase zero.
/// </summary>
[<Fact>]
let ``a sine patch reproduces the stored hash of the gliding case from the first state`` () =
    let name = "sine-oscillator-gliding-a"
    let case = decodeOscillatorCase (storedInput name)
    same Phase.zero case.StartPhase
    same 0L case.Clock
    let patch = Patch.sine (key "sine") case.Tuning
    same (storedKernelHash name) (hashOf (patchBlock case.Rate patch case.Length))

/// <summary>
/// A saw patch reproduces the stored hash of the held saw case that starts at clock and phase zero.
/// </summary>
[<Fact>]
let ``a saw patch reproduces the stored hash of the held case from the first state`` () =
    let name = "saw-held-a"
    let case = decodeOscillatorCase (storedInput name)
    same Phase.zero case.StartPhase
    same 0L case.Clock
    let patch = Patch.saw (key "saw") case.Tuning
    same (storedKernelHash name) (hashOf (patchBlock case.Rate patch case.Length))

/// <summary>
/// A pulse patch reproduces the stored hash of the gliding pulse case that starts at clock and phase zero.
/// </summary>
[<Fact>]
let ``a pulse patch reproduces the stored hash of the gliding case from the first state`` () =
    let name = "pulse-gliding-a"
    let case = decodeOscillatorCase (storedInput name)

    let duty =
        match case.Extra with
        | [| threshold |] ->
            match Duty.ofThreshold threshold with
            | Ok duty -> duty
            | Error error -> failwith $"the stored duty of {name} is refused: %A{error}"
        | _ -> failwith $"the stored pulse case {name} does not hold one duty word"

    same Phase.zero case.StartPhase
    same 0L case.Clock
    let (Duty.Duty steps) = duty
    let patch = Patch.pulse (key "pulse") (float steps / 4294967296.0) case.Tuning
    same (storedKernelHash name) (hashOf (patchBlock case.Rate patch case.Length))

/// <summary>
/// A noise patch reproduces the stored hash of the noise case that starts at index zero.
/// </summary>
[<Fact>]
let ``a noise patch reproduces the stored hash of the case from the first state`` () =
    let name = "noise-a"
    let noiseKey, start, length = decodeNoiseCase (storedInput name)
    same 0UL start
    let patch = Patch.noise noiseKey
    same (storedKernelHash name) (hashOf (patchBlock 48000 patch length))
