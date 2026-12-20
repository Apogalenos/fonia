module Fonia.Synth.Tests.ReferenceSoundTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Synth

/// <summary>
/// A reference render: a name, its patch and the specification it was stored under.
/// </summary>
type private Sound =
    {
        /// The name of its stored files.
        Name: string
        /// The patch built by hand with the five operators.
        ByHand: Patch
        /// The patch built with the surface.
        Piped: Patch
        /// The sample rate in hertz.
        RateHertz: int
        /// The length in samples.
        Length: int64
    }

/// <summary>
/// A key of the surface's names.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The key.</returns>
let private key name = NodeKey.named name

/// <summary>
/// A steady tuning in hertz.
/// </summary>
/// <param name="frequency">The frequency.</param>
/// <returns>The tuning.</returns>
let private steady frequency = Tuning.Steady(Real64.ofNumber frequency)

/// <summary>
/// A line as a hand-written record.
/// </summary>
/// <param name="endTime">The end time in seconds.</param>
/// <param name="startValue">The start value.</param>
/// <param name="endValue">The end value.</param>
/// <returns>The line from clock zero.</returns>
let private lineTo endTime startValue endValue =
    { Line.StartTime = Real64.ofNumber 0.0
      StartValue = Real64.ofNumber startValue
      EndTime = Real64.ofNumber endTime
      EndValue = Real64.ofNumber endValue }

/// <summary>
/// Two patches side by side, joined by a primitive.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <param name="join">The joining patch.</param>
/// <returns>The patch.</returns>
let private joined first second join = Operators.sequence (Operators.alongside first second) join

let private pmIndex = BitConverter.Int32BitsToSingle 0x3EA2F983

let private partialRows =
    [ 220.0, 0.20, 48000L, 0x00000000u
      440.0, 0.25, 44000L, 0x40000000u
      520.52, 0.18, 36000L, 0x80000000u
      662.64, 0.15, 30000L, 0xC0000000u
      880.0, 0.10, 24000L, 0x20000000u
      1106.16, 0.06, 18000L, 0x60000000u
      1171.28, 0.04, 12000L, 0xA0000000u
      1320.0, 0.02, 6000L, 0xE0000000u ]

let private sounds =
    [ { Name = "pm-pair"
        ByHand =
          joined
              (Operators.sequence (Patch.sine (key "sine") (steady 480.0)) (Patch.operator (key "operator") (steady 240.0) pmIndex))
              (Patch.envelope
                  [ { TimedSegment.StartTime = Real64.ofNumber 0.0
                      EndTime = Real64.ofNumber 0.5
                      Movement = Movement.Exponential(Real64.ofNumber 1.0, Real64.ofNumber -10.0) } ])
              Patch.multiply
        Piped =
          Synth.sine (Synth.hertz 480.0)
          |> Synth.modulateOperator (Synth.hertz 240.0) (float pmIndex)
          |> Synth.envelope [ Synth.exponential 0.0 0.5 1.0 -10.0 ]
        RateHertz = 48000
        Length = 24000L }
      { Name = "bell"
        ByHand =
          Patch.bank
              (key "bank")
              [ for hertz, level, finish, steps in partialRows ->
                    { PartialSpec.Tuning = steady hertz
                      Loudness = Loudness.Moving(lineTo (float finish / 48000.0) level 0.0)
                      StartSteps = steps } ]
        Piped =
          Synth.bank
              [ for hertz, level, finish, steps in partialRows ->
                    Synth.partial
                        (Synth.hertz hertz)
                        (Loudness.Moving(Synth.line 0.0 (float finish / 48000.0) level 0.0))
                        steps ]
        RateHertz = 48000
        Length = 48000L }
      { Name = "noise-burst"
        ByHand = Operators.sequence (Patch.noise (NoiseKey.ofSeed 1UL 0UL)) (Patch.rampedGain (lineTo (float 9000 / 48000.0) 1.0 0.0))
        Piped = Synth.noise 1UL |> Synth.rampedGain (Synth.line 0.0 (float 9000 / 48000.0) 1.0 0.0)
        RateHertz = 48000
        Length = 12000L }
      { Name = "ring-pair"
        ByHand =
          joined
              (joined (Patch.sine (key "sine") (steady 500.0)) (Patch.sine (key "sine") (steady 130.0)) Patch.multiply)
              (Patch.envelope
                  [ { TimedSegment.StartTime = Real64.ofNumber 0.0
                      EndTime = Real64.ofNumber (float 2205 / 44100.0)
                      Movement = Movement.Straight(Real64.ofNumber 0.0, Real64.ofNumber 1.0) }
                    { TimedSegment.StartTime = Real64.ofNumber (float 2205 / 44100.0)
                      EndTime = Real64.ofNumber (float 22050 / 44100.0)
                      Movement = Movement.Straight(Real64.ofNumber 1.0, Real64.ofNumber 0.0) } ])
              Patch.multiply
        Piped =
          Synth.sine (Synth.hertz 500.0)
          |> Synth.ringModulate (Synth.sine (Synth.hertz 130.0))
          |> Synth.envelope
              [ Synth.straight 0.0 (float 2205 / 44100.0) 0.0 1.0
                Synth.straight (float 2205 / 44100.0) (float 22050 / 44100.0) 1.0 0.0 ]
        RateHertz = 44100
        Length = 22050L } ]

/// <summary>
/// The stored hash of a render.
/// </summary>
/// <param name="name">The name of the render.</param>
/// <returns>The 64 hexadecimal digits.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.sha256")).Trim()

/// <summary>
/// The SHA-256 of samples written four bytes each, little-endian, by their bit patterns.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let private hashOf samples =
    samples
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// The hash of a patch rendered in outer blocks of a length.
/// </summary>
/// <param name="sound">The sound, for its rate and length.</param>
/// <param name="blockLength">The outer block length.</param>
/// <param name="patch">The patch.</param>
/// <returns>The hash of the first output, or the reason it could not be rendered.</returns>
let private renderedHash sound blockLength patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = sound.RateHertz
          LengthSamples = sound.Length
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft with
    | Error faults -> $"specification refused: %A{faults}"
    | Ok specification ->
        match Render.inBlocks blockLength specification with
        | Error fault -> $"refused: %A{fault}"
        | Ok rendering ->
            match Rendering.output 0 rendering with
            | None -> "no output"
            | Some samples -> hashOf (samples.ToArray())

/// <summary>
/// Checks that each reference sound rebuilt with pipes is the patch built by hand.
/// </summary>
[<Fact>]
let ``each reference sound rebuilt with pipes is the patch built by hand`` () =
    for sound in sounds do
        Assert.True((sound.ByHand = sound.Piped), $"{sound.Name}:\n{Print.patch sound.ByHand}\n{Print.patch sound.Piped}")
        Assert.Equal(PatchHash.hash sound.ByHand, PatchHash.hash sound.Piped)

/// <summary>
/// Checks that each reference sound rebuilt with pipes renders to its stored hash in every block length.
/// </summary>
[<Fact>]
let ``each reference sound rebuilt with pipes renders to its stored hash in every block length`` () =
    for sound in sounds do
        for blockLength in [ 1; 7; 127; 1000; 4096 ] do
            Assert.Equal(storedHash sound.Name, renderedHash sound blockLength sound.Piped)

/// <summary>
/// The samples a patch renders in blocks of a length, at the rate of a sound.
/// </summary>
/// <param name="sound">The sound, for its rate and its length.</param>
/// <param name="blockLength">The block length of the render.</param>
/// <param name="patch">The patch.</param>
/// <returns>The samples of the first output.</returns>
let private renderedSamples sound blockLength patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = sound.RateHertz
          LengthSamples = sound.Length
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun faults -> $"specification refused: %A{faults}") with
    | Error text -> failwith text
    | Ok specification ->
        match Render.inBlocks blockLength specification with
        | Error fault -> failwith $"refused: %A{fault}"
        | Ok rendering ->
            match Rendering.output 0 rendering with
            | None -> failwith "no output"
            | Some samples -> samples.ToArray()

/// <summary>
/// Checks that a definition played at a pitch from a parameter renders the very samples of the sound with that pitch written in the patch, in every block length, and that the pm-pair played so renders to the stored hash of the steady sound.
/// </summary>
[<Fact>]
let ``a played pitch renders the bits of the steady sound in every block length`` () =
    let plain = { (List.head sounds) with Length = 6000L }
    let pitch = Synth.parameter "pitch" Frequency 220.0

    for blockLength in [ 1; 7; 127; 1000; 4096 ] do
        let steadySamples = renderedSamples plain blockLength (Synth.sine (Synth.hertz 220.0))
        let playedSamples = renderedSamples plain blockLength (Synth.sineAt pitch)
        Assert.Equal<uint32[]>(steadySamples |> Array.map BitConverter.SingleToUInt32Bits, playedSamples |> Array.map BitConverter.SingleToUInt32Bits)

    let pair = List.find (fun sound -> sound.Name = "pm-pair") sounds

    let played =
        Synth.sine (Synth.hertz 480.0)
        |> Synth.modulateOperatorAt (Synth.parameter "pitch" Frequency 240.0) (float pmIndex)
        |> Synth.envelope [ Synth.exponential 0.0 0.5 1.0 -10.0 ]

    for blockLength in [ 1; 127; 4096 ] do
        Assert.Equal(storedHash pair.Name, renderedHash pair blockLength played)
