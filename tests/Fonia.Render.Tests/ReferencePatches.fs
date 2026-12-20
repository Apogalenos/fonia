module Fonia.Render.Tests.ReferencePatches

open System
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// One reference render: a patch, the rate and the length of `docs/spec/reference-renders.md`, and the name of its stored files.
/// </summary>
type Reference =
    {
        /// The name of the stored files, `render-<name>.samples` and `render-<name>.sha256`.
        Name: string
        /// The patch, built with the five operators and the primitives.
        Patch: Patch
        /// The sample rate in hertz.
        RateHertz: int
        /// The number of samples.
        Length: int64
    }

/// <summary>
/// The segment of an envelope that moves in a straight line.
/// </summary>
/// <param name="rateHertz">The sample rate the start and end clocks are counted at.</param>
/// <param name="startSample">The clock where it starts.</param>
/// <param name="endSample">The clock where it ends.</param>
/// <param name="first">The value at the start.</param>
/// <param name="last">The value at the end.</param>
/// <returns>The segment.</returns>
let private straight rateHertz startSample endSample first last =
    { TimedSegment.StartTime = real64 (float (startSample * 1L) / float rateHertz)
      EndTime = real64 (float (endSample * 1L) / float rateHertz)
      Movement = Movement.Straight(real64 first, real64 last) }

/// <summary>
/// Two patches side by side with their outputs joined by a primitive of two inputs, the first operand first.
/// </summary>
/// <param name="first">The patch of the first operand.</param>
/// <param name="second">The patch of the second operand.</param>
/// <param name="join">The primitive of two inputs.</param>
/// <returns>The patch, with one output.</returns>
let private joined first second join = Operators.sequence (Operators.alongside first second) join

/// <summary>
/// One partial of the bell: a steady frequency, a level that falls in a straight line to zero at an end sample, a start phase.
/// </summary>
/// <param name="hertz">The frequency.</param>
/// <param name="level">The level at the clock 0.</param>
/// <param name="endSample">The clock where the level reaches zero.</param>
/// <param name="steps">The start phase in steps.</param>
/// <returns>The partial.</returns>
let private partialOf hertz level endSample steps =
    { PartialSpec.Tuning = steady hertz
      Loudness = Loudness.Moving(lineBetween 0L level endSample 0.0)
      StartSteps = steps }

/// <summary>
/// The source of the echoes of section 5.5: an oscillator of 880 hertz under a straight envelope that falls from one to zero in 2400 samples.
/// </summary>
/// <param name="name">The name that keys the oscillator.</param>
/// <returns>The patch, with no input and one output.</returns>
let private echoSource name =
    joined (sineOf name 880.0) (Patch.envelope [ straight 48000 0L 2400L 1.0 0.0 ]) Patch.multiply

let pmPair =
    let modulator = sineOf "mod" 480.0
    let index = BitConverter.Int32BitsToSingle 0x3EA2F983
    let carrier = Patch.operator (key "pm") (steady 240.0) index

    let decay =
        Patch.envelope
            [ { TimedSegment.StartTime = real64 0.0
                EndTime = real64 (float 24000 / 48000.0)
                Movement = Movement.Exponential(real64 1.0, real64 -10.0) } ]

    { Name = "pm-pair"
      Patch = joined (Operators.sequence modulator carrier) decay Patch.multiply
      RateHertz = 48000
      Length = 24000L }

let bell =
    let partials =
        [ partialOf 220.0 0.20 48000L 0x00000000u
          partialOf 440.0 0.25 44000L 0x40000000u
          partialOf 520.52 0.18 36000L 0x80000000u
          partialOf 662.64 0.15 30000L 0xC0000000u
          partialOf 880.0 0.10 24000L 0x20000000u
          partialOf 1106.16 0.06 18000L 0x60000000u
          partialOf 1171.28 0.04 12000L 0xA0000000u
          partialOf 1320.0 0.02 6000L 0xE0000000u ]

    { Name = "bell"
      Patch = Patch.bank (key "bell") partials
      RateHertz = 48000
      Length = 48000L }

let noiseBurst =
    { Name = "noise-burst"
      Patch =
        Operators.sequence
            (Patch.noise (Fonia.Primitives.NoiseKey.ofSeed 1UL 0UL))
            (Patch.rampedGain (lineBetween 0L 1.0 9000L 0.0))
      RateHertz = 48000
      Length = 12000L }

let ringPair =
    let ring = joined (sineOf "a" 500.0) (sineOf "b" 130.0) Patch.multiply
    let envelope = Patch.envelope [ straight 44100 0L 2205L 0.0 1.0; straight 44100 2205L 22050L 1.0 0.0 ]

    { Name = "ring-pair"
      Patch = joined ring envelope Patch.multiply
      RateHertz = 44100
      Length = 22050L }

let echoLong =
    { Name = "echo-long"
      Patch = echoOf "echo" 9600 0.5f (echoSource "osc")
      RateHertz = 48000
      Length = 48000L }

let echoOne =
    { Name = "echo-one"
      Patch = echoOf "echo" 1 0.75f (echoSource "osc")
      RateHertz = 48000
      Length = 12000L }

let forwardDelay =
    let decay =
        Patch.envelope
            [ { TimedSegment.StartTime = real64 0.0
                EndTime = real64 (float 24000 / 48000.0)
                Movement = Movement.Exponential(real64 (Math.ScaleB(1.0, -90)), real64 -12.0) } ]

    let source = joined (sineOf "osc" 880.0) decay Patch.multiply

    { Name = "forward-delay"
      Patch =
        Operators.sequence
            (Operators.split source (Operators.alongside Patch.wire (Patch.delay (key "forward") (float 4800 / 48000.0))))
            Patch.add
      RateHertz = 48000
      Length = 28800L }

let impulseOneHalf =
    { Name = "impulse-1-half"
      Patch = echoOf "echo" 1 0.5f impulse
      RateHertz = 48000
      Length = 128L }

let impulseThreeThreeQuarters =
    { Name = "impulse-3-three-quarters"
      Patch = echoOf "echo" 3 0.75f impulse
      RateHertz = 48000
      Length = 1000L }

let impulseNineThousandSixHundredHalf =
    { Name = "impulse-9600-half"
      Patch = echoOf "echo" 9600 0.5f impulse
      RateHertz = 48000
      Length = 28801L }

/// <summary>
/// The recording of reference-renders 18.1 as the engine's value: the 24000 words of `render-recording.input` at 48000 hertz.
/// </summary>
/// <returns>The recording.</returns>
let storedRecording () =
    let bytes = IO.File.ReadAllBytes(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "render-recording.input"))

    Clip.ofSamples 48000 (Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index)))

let recordingEcho =
    { Name = "recording-echo"
      Patch = echoOf "echo" 12000 0.5f (Patch.sampleSource (storedRecording ()))
      RateHertz = 48000
      Length = 60000L }

let sevenRenders = [ pmPair; bell; noiseBurst; ringPair; echoLong; echoOne; forwardDelay ]

let threeImpulses = [ impulseOneHalf; impulseThreeThreeQuarters; impulseNineThousandSixHundredHalf ]

/// <summary>
/// The render specification of a reference render, which must be valid.
/// </summary>
/// <param name="reference">The reference render.</param>
/// <returns>The specification.</returns>
let specificationFor reference =
    specificationOf
        { draftFor reference.Patch with
            RateHertz = reference.RateHertz
            LengthSamples = reference.Length }
