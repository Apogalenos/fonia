module Fonia.Files.Tests.ScoreFileTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Wav
open Fonia.Engine
open Fonia.Files
open Fonia.Engine.Tests
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ReadmeScore

/// <summary>
/// The grant the file offers for a request at 48 000 Hz with the given channels, encoding and dither.
/// </summary>
/// <param name="channels">The channels asked.</param>
/// <param name="encoding">The encoding asked.</param>
/// <param name="dither">The dither asked.</param>
/// <returns>The grant.</returns>
let private grantFor channels encoding dither =
    let request =
        {
            AskedRate = RateOf 48000
            AskedChannels = ChannelsOf channels
            AskedEncoding = EncodingOf encoding
            AskedDither = dither
            AskedAhead = AheadAutomatic
            SpecificationSeed = 0x5EEDUL
        }

    Request.grant request (WavFile.destination 48000)

/// <summary>
/// The README's score written as a file at a length of call, which must be written.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="callLength">The samples of each call.</param>
/// <returns>The bytes of the file and the journal.</returns>
let private fileAt grant callLength =
    match ScoreFile.render grant 4 0.01 callLength definitions melody 30000 with
    | Ok both -> both
    | Error fault -> failwith $"the score was not written: %A{fault}"

/// <summary>
/// Copies a one-channel stream to two channels, each sample twice in a row.
/// </summary>
/// <param name="samples">The one-channel samples.</param>
/// <returns>The samples interleaved by frame, each sample twice in a row.</returns>
let private copiedToTwo samples =
    samples |> Array.collect (fun sample -> [| sample; sample |])

/// <summary>
/// The README's score rendered, copied to two channels and written as a file at a length of call, which must be written.
/// </summary>
/// <param name="grant">The grant of two channels.</param>
/// <param name="callLength">The samples of each call.</param>
/// <returns>The bytes of the file and the journal.</returns>
let private fileAtTwo grant callLength =
    match Score.render grant.GrantedRate 4 0.01 callLength definitions melody 30000 with
    | Ok(samples, journal) ->
        match WavFile.ofSamples grant (ReadOnlyMemory(copiedToTwo samples)) with
        | Ok bytes -> bytes, journal
        | Error error -> failwith $"the file was not written: %A{error}"
    | Error fault -> failwith $"the score was not rendered: %A{fault}"

/// <summary>
/// The recording a file's bytes hold, which must be read.
/// </summary>
/// <param name="bytes">The file.</param>
/// <returns>The recording.</returns>
let private readBack bytes =
    match WavReader.read bytes with
    | Ok recording -> recording
    | Error error -> failwith $"the file was not read: %A{error}"

/// <summary>
/// The float32 file of the README's score reads back as the samples that an independent evaluation stored, bit for bit, at 48 000 Hz, with the journal it stored.
/// </summary>
[<Fact>]
let ``the float32 file of the README's score holds the stored samples bit for bit`` () =
    let bytes, journal = fileAt (grantFor 1 FloatingPoint32 DitherAutomatic) 4096
    let recording = readBack bytes
    same 48000 (Recording.sampleRate recording)
    same 1 (Recording.channelCount recording)
    let channel = (Recording.channels recording)[0]
    EngineSupport.sameSamples (EngineSupport.storedSamplesIn "example-melody") channel

    same
        (EngineSupport.storedJournalIn "example-melody" |> List.map EngineSupport.byName)
        (journal.Entries |> List.map (EngineSupport.lineOf true >> EngineSupport.byName))

/// <summary>
/// The 16-bit dithered stereo file of the README's score reads back as the codes that the quantising rule gives for the stored samples with each channel's offset at the frame's position, computed here from the tested offset function.
/// </summary>
[<Fact>]
let ``the dithered stereo file holds the stored samples quantised with each channel's own dither`` () =
    let stored = EngineSupport.storedSamplesIn "example-melody"
    let bytes, _ = fileAtTwo (grantFor 2 Integer16 DitherAutomatic) 777
    let recording = readBack bytes
    same 2 (Recording.channelCount recording)

    Recording.channels recording
    |> Array.iteri (fun channel read ->
        let key = Dither.channelKey 0x5EEDUL channel

        let expected =
            stored
            |> Array.mapi (fun index sample ->
                float32 (Packing.quantise 32768.0 (Dither.offsetAt (Triangular key) (uint64 index * 1UL<sample>)) sample) / 32768.0f)

        same expected read)

/// <summary>
/// The file is the bytes of the two steps taken apart: the render's samples written by the file function.
/// </summary>
[<Fact>]
let ``the composed function is the render followed by the file function`` () =
    let grant = grantFor 2 Integer24In32 DitherAutomatic

    let single = grantFor 1 Integer24In32 DitherAutomatic

    match Score.render 48000 4 0.01 4096 definitions melody 30000, ScoreFile.render single 4 0.01 4096 definitions melody 30000 with
    | Ok(samples, _), Ok(bytes, _) ->
        match WavFile.ofSamples single (ReadOnlyMemory samples) with
        | Ok apart -> same (apart.ToArray()) (bytes.ToArray())
        | Error error -> failwith $"the file function refused: %A{error}"
    | other -> failwith $"a step failed: %A{other}"

    match Score.render 48000 4 0.01 4096 definitions melody 30000 with
    | Ok(samples, _) ->
        match WavFile.ofSamples grant (ReadOnlyMemory(copiedToTwo samples)) with
        | Ok apart ->
            let bytes, _ = fileAtTwo grant 4096
            same (apart.ToArray()) (bytes.ToArray())
        | Error error -> failwith $"the file function refused: %A{error}"
    | Error fault -> failwith $"a step failed: %A{fault}"

/// <summary>
/// The length of the engine's calls does not change a byte of the file, dithered or not.
/// </summary>
[<Fact>]
let ``any length of call gives the same file`` () =
    let single = grantFor 1 Integer16 DitherAutomatic
    let stereo = grantFor 2 Integer24Packed DitherTriangular
    let whole, _ = fileAt single 30000

    for callLength in [ 1; 64; 777; 4096 ] do
        let bytes, _ = fileAt single callLength
        same (whole.ToArray()) (bytes.ToArray())

    let wholeTwo, _ = fileAtTwo stereo 30000

    for callLength in [ 1; 64; 777; 4096 ] do
        let bytes, _ = fileAtTwo stereo callLength
        same (wholeTwo.ToArray()) (bytes.ToArray())

/// <summary>
/// A length below zero is the render's own fault, and a dither on float32 granted by hand is the file's typed refusal, each carried in its own case.
/// </summary>
[<Fact>]
let ``a fault of the render and a fault of the file are each carried`` () =
    match ScoreFile.render (grantFor 1 Integer16 DitherAutomatic) 4 0.01 4096 definitions melody -1 with
    | Error(ScoreNotRendered(LengthBelowZero -1)) -> ()
    | other -> failwith $"expected the render's fault but got %A{other |> Result.map ignore}"

    let byHand = { grantFor 1 FloatingPoint32 DitherAutomatic with GrantedDither = TriangularFrom 1UL }

    match ScoreFile.render byHand 4 0.01 4096 definitions melody 30000 with
    | Error(FileNotWritten(NotPacked(DitherNotApplicable FloatingPoint32))) -> ()
    | other -> failwith $"expected the file's refusal but got %A{other |> Result.map ignore}"

/// <summary>
/// A render refuses a grant of two channels, and a request for 16384 channels, one beyond what the WAV destination offers, is granted one channel and written as one.
/// </summary>
[<Fact>]
let ``a render refuses two channels and writes the one channel granted for 16384 asked`` () =
    match ScoreFile.render (grantFor 2 Integer16 DitherAutomatic) 4 0.01 4096 definitions melody 30000 with
    | Error(RenderedChannelsDiffer(1, 2)) -> ()
    | other -> failwith $"expected the channel refusal but got %A{other |> Result.map ignore}"

    let tooManyAsked = grantFor 16384 Integer16 DitherAutomatic
    same 1 tooManyAsked.GrantedChannels
    same (Some(ChannelCountNotOffered 16384)) tooManyAsked.ChannelDifference

    match ScoreFile.render tooManyAsked 4 0.01 4096 definitions melody 30000 with
    | Ok _ -> ()
    | Error fault -> failwith $"expected the one-channel file but got %A{fault}"
