module Fonia.Play.Tests.PlayTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Play.Tests.PacedDevice

let settings =
    { PlaySettings.standard with
        TailSeconds = 0.05<s>
        RingFrames = 16384
        HoldSeconds = 0.2<s> }

let song =
    let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

    [ Phrase.note tone A4 0.5<beat>; Phrase.note tone C5 0.5<beat>; Phrase.note tone E5 1.0<beat> ]
    |> Phrase.after
    |> Phrase.tempo 240.0<bpm>

/// <summary>
/// A phrase played through the player, the ring and a device that chose 44 100 Hz gives the samples of the offline render at that rate, bit for bit, whatever the device's blocks, and the device is opened and released once.
/// </summary>
[<Fact>]
let ``a phrase played at the rate the device chose is its offline render bit for bit`` () =
    for rate in [ 44100; 48000; 96000; 22050 ] do
        let device = paced rate true
        same (Ok()) (Playing.score device.Backend settings song)

        let expected =
            match Score.compile (rate * 1<Hz>) song |> Result.mapError ignore |> Result.bind (fun compiled -> Score.render settings.TailSeconds compiled |> Result.mapError ignore) with
            | Ok samples -> samples
            | Error() -> failwith "the offline render was refused"

        let heard = device.Heard()
        same true (heard.Length >= expected.Length)
        same (patternsOf expected) (patternsOf (Array.sub heard 0 expected.Length))
        same 1 (device.Opened())
        same 1 (device.Released())

/// <summary>
/// A sound played held for the seconds the settings state and then released gives the samples the older functions render for the same definition and events, bit for bit.
/// </summary>
[<Fact>]
let ``a sound played is the render of its patch held and released`` () =
    let sound = Synth.sawAt 440.0<Hz> |> Synth.envelope Envelope.pad

    for rate in [ 44100; 48000 ] do
        let device = paced rate true
        same (Ok()) (Playing.sound device.Backend settings sound)

        let patch = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"%A{faults}")
        let release = Sound.release sound |> Option.defaultValue Score.defaultRelease |> fun seconds -> seconds / 1.0<s>
        let written = [ Fonia.Engine.Score.definition 1 1 release patch ]

        let events =
            [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 [])
              Fonia.Engine.Score.atSecond 0.2 (Fonia.Engine.Score.release 1) ]

        let length = int (ceil ((0.2 + release + 0.05) * float rate))

        match Fonia.Engine.Score.render rate 1 release 512 written events length with
        | Error fault -> failwith $"%A{fault}"
        | Ok(expected, _) ->
            let heard = device.Heard()
            same (patternsOf expected) (patternsOf (Array.sub heard 0 expected.Length))

/// <summary>
/// The sound with no length is held for two seconds by default, which the standard settings state.
/// </summary>
[<Fact>]
let ``the standard settings hold a sound for two seconds`` () =
    same 2.0<s> PlaySettings.standard.HoldSeconds

/// <summary>
/// A sound written on a note plays the same samples, bit for bit, as the sound written on that note's frequency in hertz, over the frames both devices took (a paced device takes as many blocks as its pace gives before the stop).
/// </summary>
[<Fact>]
let ``a sound on a note plays the samples of the sound on its frequency`` () =
    let heardOf sound =
        let device = paced 48000 true
        same (Ok()) (Playing.sound device.Backend settings sound)
        device.Heard()

    let onNote = heardOf (Synth.sawNote A4)
    let onFrequency = heardOf (Synth.sawAt 440.0<Hz>)

    let common = min onNote.Length onFrequency.Length
    same true (common > 9600)
    same (patternsOf (Array.sub onFrequency 0 common)) (patternsOf (Array.sub onNote 0 common))

/// <summary>
/// A sound that ends by itself, an echoed pluck, is played to its end and the frames played are the first frames of the older way (held two seconds, then released), bit for bit; the sound is not held for two seconds.
/// </summary>
[<Fact>]
let ``a sound that ends by itself is played to its end and is the first frames of the held render`` () =
    let sound =
        Synth.sawNote A4
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.06<s>; Feedback = 0.4 }

    for rate in [ 44100; 48000 ] do
        let device = paced rate true
        let holding = { settings with HoldSeconds = 2.0<s> }
        same (Ok()) (Playing.sound device.Backend holding sound)

        let wanted =
            match Playing.preparedSound holding sound rate with
            | Ok(_, length) -> length
            | Error fault -> failwith $"%A{fault}"

        same true (wanted < rate)

        let patch = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"%A{faults}")
        let release = Sound.release sound |> Option.defaultValue Score.defaultRelease |> fun seconds -> seconds / 1.0<s>
        let written = [ Fonia.Engine.Score.definition 1 1 release patch ]

        let events =
            [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 [])
              Fonia.Engine.Score.atSecond 2.0 (Fonia.Engine.Score.release 1) ]

        match Fonia.Engine.Score.render rate 1 release 512 written events (2 * rate) with
        | Error fault -> failwith $"%A{fault}"
        | Ok(expected, _) ->
            let heard = device.Heard()
            same (patternsOf (Array.sub expected 0 wanted)) (patternsOf (Array.sub heard 0 wanted))
            same true (heard.Length < 2 * rate)

/// <summary>
/// A sound holding a recording made at 48 000 Hz plays on a device of another rate: it lasts as long, and every frame away from its two ends is the closed form of its sine at the device's rate.
/// </summary>
[<Fact>]
let ``a recording plays at its pitch and length whatever the rate of the device`` () =
    let sine rate hertz index = 0.5 * sin (2.0 * System.Math.PI * hertz * float index / float rate)
    let clip = Fonia.Primitives.Clip.ofSamples 48000 (Array.init 24000 (sine 48000 1000.0 >> float32))
    let sound = Fonia.Patch.Patch.sampleSource clip |> Sound.lasting 0.5<s>

    for rate in [ 44100; 48000; 96000 ] do
        let device = paced rate true
        same (Ok()) (Playing.sound device.Backend settings sound)

        let heard = device.Heard()
        let frames = rate / 2
        same true (heard.Length >= frames)

        let apart =
            seq { 400 .. frames - 400 }
            |> Seq.map (fun index -> abs (float heard[index] - sine rate 1000.0 index))
            |> Seq.max

        Assert.InRange(apart, 0.0, 1e-5)
        same true (Array.sub heard frames (heard.Length - frames) |> Array.forall (fun sample -> sample = 0.0f))

        match Playing.preparedSound settings sound rate with
        | Ok(_, length) -> same frames length
        | Error fault -> failwith $"%A{fault}"
