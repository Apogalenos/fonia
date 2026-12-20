module Fonia.Effects.Tests.ChainTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Effects
open Fonia.Synth
open Fonia.Patch.Tests.DraftSupport
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.ReferencePatches
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.HandTables

let private sweep =
    { SweepCentre = float 864 / 48000.0
      SweepDepth = float 144 / 48000.0
      SweepFrequency = Synth.hertz 1.46484375 }

let private pluckShape =
    [ Synth.exponential 0.0 (float 24000 / 48000.0) 1.0 -7.0
      Synth.straight (float 24000 / 48000.0) (float 26000 / 48000.0) 0.0078125 0.0 ]

let private pluck =
    Synth.saw (Synth.hertz 220.0)
    |> Synth.envelope pluckShape
    |> Filter.lowPass (Synth.hertz 1200.0) 0.7071067811865476
    |> Echo.echo 0.3 0.4
    |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0)

/// <summary>
/// The second reference chain: a clip through a chorus and the reverberation.
/// </summary>
/// <param name="clip">The clip.</param>
/// <returns>The patch.</returns>
let private treated clip =
    Synth.samples clip
    |> ModulatedDelay.chorus sweep 0.5 0.5
    |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0)

/// <summary>
/// The second chain on each channel of the bytes of a WAV file.
/// </summary>
/// <param name="bytes">The bytes of the file.</param>
/// <returns>One patch for each channel, or the reader's typed error.</returns>
let private treatedFile bytes =
    Synth.clipsOfWav bytes |> Result.map (List.map treated)

let private combs =
    let stored = Reverberation.storedSettings

    stored.CombDelays
    |> List.map (fun delay -> int (round (delay * 48000.0)), float (Reverberation.combGain stored.DecayLength delay))

let private reverberationOfSpecification = reverberationByHand combs [ 240, 0.7; 82, 0.7 ]

/// <summary>
/// The pluck of reference-renders 18.5 written as its node list: the saw and the envelope multiplied, the low-pass, the echo, the reverberation.
/// </summary>
/// <returns>The patch built with the five operators and the hand-built pieces.</returns>
let private pluckByHand () =
    let envelope =
        Patch.envelope
            [ { TimedSegment.StartTime = real64 0.0
                EndTime = real64 (float 24000 / 48000.0)
                Movement = Movement.Exponential(real64 1.0, real64 -7.0) }
              { TimedSegment.StartTime = real64 (float 24000 / 48000.0)
                EndTime = real64 (float 26000 / 48000.0)
                Movement = Movement.Straight(real64 0.0078125, real64 0.0) } ]

    let product = Operators.sequence (Operators.alongside (Patch.saw (key "saw") (steady 220.0)) envelope) Patch.multiply
    let lowPass = Operators.sequence product (Patch.biquad (key "biquad") (Lowpass(1200.0, 0.7071067811865476)))
    Operators.sequence (Operators.sequence lowPass (feedbackByHand "echo" 14400 0.4)) reverberationOfSpecification

/// <summary>
/// The second chain of reference-renders 18.6 written as its node list: the clip, the chorus of 18.3, the reverberation.
/// </summary>
/// <param name="clip">The clip.</param>
/// <returns>The patch built with the five operators and the hand-built pieces.</returns>
let private treatedByHand clip =
    Operators.sequence
        (Operators.sequence (Patch.sampleSource clip) (chorusByHand 1.46484375 864 144 0.5 0.5))
        reverberationOfSpecification

/// <summary>
/// Checks that three tenths of a second at forty-eight thousand hertz converts to fourteen thousand four hundred samples by the duration rule.
/// </summary>
[<Fact>]
let ``three tenths of a second at forty-eight thousand hertz is fourteen thousand four hundred samples`` () =
    match SampleRate.create 48000 with
    | Ok rate -> Assert.True((Duration.samples rate 0.3 = Ok 14400L<sample>), "the duration rule")
    | Error fault -> failwith $"a rate refused: %A{fault}"

/// <summary>
/// Checks that the first reference chain is, as a canonical table and by patch hash, the node list of 18.5.
/// </summary>
[<Fact>]
let ``the pluck chain equals its node list as a table and by hash`` () = sameTable (pluckByHand ()) pluck

/// <summary>
/// Checks that the second reference chain is, as a canonical table and by patch hash, the node list of 18.6.
/// </summary>
[<Fact>]
let ``the recording chain equals its node list as a table and by hash`` () =
    sameTable (treatedByHand (storedRecording ())) (treated (storedRecording ()))

/// <summary>
/// Checks that the pluck chain renders the stored chain-pluck at block lengths around every delay of its stages.
/// </summary>
[<Fact>]
let ``the pluck chain renders the stored chain-pluck at several block lengths`` () =
    for block in [ 1; 81; 82; 83; 1000; 7919; 14400; 14401; 96000 ] do
        let made = renderedIn 96000L block pluck
        Assert.True((bitsOf (storedRender "chain-pluck") = bitsOf made), $"block {block}")
        Assert.Equal(storedHash "chain-pluck", hashOf made)

/// <summary>
/// Checks that the recording chain renders the stored chain-recording at block lengths around the chorus's range and the delays of the reverberation.
/// </summary>
[<Fact>]
let ``the recording chain renders the stored chain-recording at several block lengths`` () =
    for block in [ 1; 81; 82; 83; 719; 720; 721; 1008; 1009; 5000; 72000 ] do
        let made = renderedIn 72000L block (treated (storedRecording ()))
        Assert.True((bitsOf (storedRender "chain-recording") = bitsOf made), $"block {block}")
        Assert.Equal(storedHash "chain-recording", hashOf made)

/// <summary>
/// Checks that piping through two stages one after the other is piping through their composition, for the stages of the pluck.
/// </summary>
[<Fact>]
let ``the stages of the pluck piped one by one equal their composition`` () =
    let source = Synth.saw (Synth.hertz 220.0) |> Synth.envelope pluckShape
    let filtered = Filter.lowPass (Synth.hertz 1200.0) 0.7071067811865476
    let echoed = Echo.echo 0.3 0.4
    sameTable (source |> filtered |> echoed) (source |> (filtered >> echoed))

/// <summary>
/// The samples of the stored recording as numbers.
/// </summary>
/// <returns>The samples, in order.</returns>
let private storedSamples () =
    let recording = storedRecording ()
    Array.init (Clip.length recording) (fun index -> Clip.sampleAt (int64 index) recording)

/// <summary>
/// The bytes of a WAV file of 32-bit floating-point samples holding some channels at 48000 hertz.
/// </summary>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The bytes of the file.</returns>
let private wavOf channels =
    match Fonia.Wav.Recording.create 48000 channels with
    | Error fault -> failwith $"not a recording: %A{fault}"
    | Ok recording ->
        match Fonia.Wav.WavWriter.write recording Fonia.Wav.Float32 with
        | Error fault -> failwith $"not written: %A{fault}"
        | Ok bytes -> bytes

/// <summary>
/// Checks the short way from the bytes of a mono WAV file to the second chain: the file gives one clip, equal to the stored one, and the chain on it renders the stored hash.
/// </summary>
[<Fact>]
let ``the bytes of a mono wav file give one clip that renders the stored chain-recording`` () =
    match Synth.clipsOfWav (wavOf [| storedSamples () |]) with
    | Ok [ clip ] -> Assert.True((clip = storedRecording ()), "the clip read is not the stored one")
    | other -> failwith $"expected one recording: %A{other}"

    match treatedFile (wavOf [| storedSamples () |]) with
    | Ok [ patch ] -> Assert.Equal(storedHash "chain-recording", hashOf (renderedIn 72000L 1000 patch))
    | other -> failwith $"expected one patch: %A{other}"

/// <summary>
/// Checks that a file of two channels is two recordings, channel zero first, each at the rate of the file.
/// </summary>
[<Fact>]
let ``a stereo wav file gives two recordings with channel zero first`` () =
    let left = [| 0.25f; -0.5f; 0.75f |]
    let right = [| 1.0f; 0.0f; -1.0f |]

    match Synth.clipsOfWav (wavOf [| left; right |]) with
    | Ok [ first; second ] ->
        Assert.True((first = Clip.ofSamples 48000 left), "channel zero")
        Assert.True((second = Clip.ofSamples 48000 right), "channel one")
    | other -> failwith $"expected two recordings: %A{other}"

/// <summary>
/// Checks that bytes that are not a WAV file are the reader's typed error and nothing is thrown, cut at every length of a short file.
/// </summary>
[<Fact>]
let ``bytes cut short or empty give the reader's typed error`` () =
    let whole = (wavOf [| [| 0.25f; -0.5f |] |]).ToArray()

    for length in 0 .. Array.length whole - 1 do
        match Synth.clipsOfWav (ReadOnlyMemory(Array.take length whole)) with
        | Error _ -> ()
        | Ok recordings -> Assert.True((length >= 44 && List.length recordings = 1), $"length {length}")

/// <summary>
/// Checks that faulty parameters anywhere in a chain are reported together when it is rendered, with no exception.
/// </summary>
[<Fact>]
let ``a chain of faulty parameters reports every fault from the render`` () =
    let faulty =
        Synth.saw (Synth.hertz Double.NaN)
        |> Filter.lowPass (Synth.hertz Double.NaN) 0.7
        |> Echo.echo (float 0 / 48000.0) 0.4

    let draft =
        { RenderDraft.Patch = faulty
          RateHertz = 48000
          LengthSamples = 4096L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (sprintf "%A") with
    | Error reason -> failwith reason
    | Ok specification ->
        match Render.inBlocks 1000 specification with
        | Error(PlanRefused faults) -> Assert.Equal(3, List.length faults)
        | Error other -> failwith $"expected the plan refused: %A{other}"
        | Ok _ -> failwith "a faulty chain rendered"

/// <summary>
/// The bytes of the WAV file of a chain, step by step as the README writes them.
/// </summary>
/// <param name="patch">The patch with no input and one output.</param>
/// <returns>The bytes, or the reason a step refused.</returns>
let private wavBytesOf patch =
    let draft =
        { RenderDraft.Patch = patch
          RateHertz = 48000
          LengthSamples = 96000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    RenderSpecification.create draft
    |> Result.mapError (sprintf "specification: %A")
    |> Result.bind (fun specification -> Render.run specification |> Result.mapError (sprintf "render: %A"))
    |> Result.bind (fun rendering ->
        match Rendering.output 0 rendering with
        | Some samples -> Fonia.Wav.Recording.create 48000 [| samples.ToArray() |] |> Result.mapError (sprintf "recording: %A")
        | None -> Error "no output")
    |> Result.bind (fun recording -> Fonia.Wav.WavWriter.write recording Fonia.Wav.Float32 |> Result.mapError (sprintf "wav: %A"))

/// <summary>
/// Checks the path of the README from a chain to a WAV file: the file reads back to the samples of the stored chain-pluck bit for bit.
/// </summary>
[<Fact>]
let ``the wav file of the pluck chain reads back to the stored chain-pluck`` () =
    match wavBytesOf pluck with
    | Error reason -> failwith reason
    | Ok bytes ->
        match Fonia.Wav.WavReader.read bytes with
        | Error fault -> failwith $"%A{fault}"
        | Ok recording ->
            let samples = (Fonia.Wav.Recording.channels recording)[0]
            Assert.True((bitsOf (storedRender "chain-pluck") = bitsOf samples), "samples read back")
