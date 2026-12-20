module Fonia.Trimmed.Program

open System
open System.IO
open Fonia
open Fonia.Music

let private rate = 48000

let private phrase =
    let tone = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8) |> Synth.envelope Envelope.pluck

    [ A4, 1.0<beat>; C5, 1.0<beat>; E5, 2.0<beat> ]
    |> Phrase.notes tone
    |> Phrase.tempo 120.0<bpm>

/// <summary>
/// Renders the phrase to the samples of its one channel, with a tail of a second.
/// </summary>
/// <returns>The samples, or the reason the phrase could not be compiled or rendered.</returns>
let private samples () =
    phrase
    |> Score.compile (rate * 1<Hz>)
    |> Result.mapError (fun faults -> $"compile refused {List.length faults} faults")
    |> Result.bind (fun compiled -> Score.render 1.0<s> compiled |> Result.mapError (fun _ -> "render refused"))

/// <summary>
/// Turns samples into the bytes of a WAV file of 32-bit floating point.
/// </summary>
/// <param name="channel">The samples of the one channel.</param>
/// <returns>The bytes, or the reason the recording or the file was refused.</returns>
let private bytesOf channel =
    Fonia.Wav.Recording.create rate [| channel |]
    |> Result.mapError (fun _ -> "recording refused")
    |> Result.bind (fun recording ->
        Fonia.Wav.WavWriter.write recording Fonia.Wav.Float32 |> Result.mapError (fun _ -> "wav refused"))

/// <summary>
/// Reads the size the data chunk of a WAV file states for its samples.
/// </summary>
/// <param name="bytes">The bytes of the file.</param>
/// <returns>The size in bytes of the data chunk, or none when the file has no data chunk.</returns>
let private dataSize bytes =
    let rec from position =
        match position + 8 <= Array.length bytes with
        | false -> None
        | true ->
            let size = BitConverter.ToInt32(bytes, position + 4)

            match Text.Encoding.ASCII.GetString(bytes, position, 4) with
            | "data" -> Some size
            | _ -> from (position + 8 + size + (size &&& 1))

    from 12

/// <summary>
/// Checks that the file is a WAV file whose data chunk holds exactly the samples, four bytes each, and that the samples sound.
/// </summary>
/// <param name="channel">The samples that were written.</param>
/// <param name="bytes">The bytes of the file.</param>
/// <returns>Ok with a line that says what was written, or the reason the file is wrong.</returns>
let private verdict channel bytes =
    let isWave = Text.Encoding.ASCII.GetString(bytes, 0, 4) = "RIFF" && Text.Encoding.ASCII.GetString(bytes, 8, 4) = "WAVE"
    let sounds = channel |> Array.exists (fun sample -> abs sample > 0.01f) && channel |> Array.forall Single.IsFinite

    match isWave, dataSize bytes, sounds with
    | true, Some size, true when size = 4 * Array.length channel ->
        Ok $"{Array.length channel} samples, {Array.length bytes} bytes"
    | false, _, _ -> Error "not a WAV file"
    | _, size, true -> Error $"the data chunk states {size}, not {4 * Array.length channel}"
    | _, _, false -> Error "the samples are silent or not finite"

/// <summary>
/// Renders the phrase, writes it as a WAV file in the temporary folder, reads it back and checks it.
/// </summary>
/// <param name="_">The command line, which is not used.</param>
/// <returns>Zero when the file is right, one when it is not.</returns>
[<EntryPoint>]
let main _ =
    let written =
        samples ()
        |> Result.bind (fun channel ->
            bytesOf channel
            |> Result.map (fun bytes -> Array.ofSeq (bytes.ToArray()))
            |> Result.bind (fun bytes ->
                let path = Path.Combine(Path.GetTempPath(), $"fonia-trimmed-{Environment.ProcessId}.wav")
                File.WriteAllBytes(path, bytes)
                let read = File.ReadAllBytes path
                File.Delete path
                verdict channel read))

    match written with
    | Ok line ->
        Console.Out.WriteLine line
        0
    | Error reason ->
        Console.Error.WriteLine reason
        1
