module Fonia.Play.Tests.PlayTests

open System.Threading
open Xunit
open Fonia
open Fonia.Device
open Fonia.Output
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

/// <summary>
/// The backend of a paced device that holds what it took for a number of frames before it is heard, and notes the frames taken when it is released.
/// </summary>
/// <param name="held">The frames held.</param>
/// <param name="pacing">The paced device.</param>
/// <param name="atRelease">Where the frames taken at the release are noted.</param>
/// <param name="asked">Where the request is noted.</param>
/// <returns>The backend.</returns>
let private holding held pacing atRelease asked =
    { Open =
        fun request ->
            asked.contents <- request.AskedAhead

            pacing.Backend.Open request
            |> Result.map (fun opened ->
                let device = opened.Playing

                let playing =
                    { new IDevice with
                        /// <summary>The device's offer.</summary>
                        member _.Offered = device.Offered
                        /// <summary>The device's grant.</summary>
                        member _.Granted = device.Granted
                        /// <summary>The device's state.</summary>
                        /// <returns>The state.</returns>
                        member _.State() = device.State()
                        /// <summary>Starts the device.</summary>
                        /// <param name="source">The source.</param>
                        /// <returns>The answer.</returns>
                        member _.Start source = device.Start source
                        /// <summary>Stops the device.</summary>
                        /// <returns>The answer.</returns>
                        member _.Stop() = device.Stop()
                        /// <summary>The device's events.</summary>
                        /// <returns>The events.</returns>
                        member _.TakeEvents() = device.TakeEvents()
                        /// <summary>What was taken less what is held is heard.</summary>
                        /// <returns>The reading.</returns>
                        member _.Ahead() = PlaysAhead(max 0L (opened.FramesPlayed() - held), int held, int held, 0)
                        /// <summary>No means.</summary>
                        /// <param name="frames">The frames of a turn.</param>
                        /// <returns>The means that do nothing.</returns>
                        member _.Urgency _ = Urgency.none
                        /// <summary>The device's latency.</summary>
                        /// <returns>The answer.</returns>
                        member _.Latency() = device.Latency() }

                { opened with
                    Playing = playing
                    Release =
                        fun () ->
                            Volatile.Write(&atRelease.contents, opened.FramesPlayed())
                            opened.Release() }) }

/// <summary>
/// Playing asks the device to hold the seconds the settings state, and ends when the sound was heard, not when it was handed over: a device that holds 4800 frames has taken at least that many beyond the length when it is released, and the samples are the offline render's.
/// </summary>
[<Fact>]
let ``playing ends when the sound was heard and not when it was handed over`` () =
    let pacing = paced 48000 true
    let atRelease = ref 0L
    let asked = ref AheadAutomatic
    same (Ok()) (Playing.score (holding 4800L pacing atRelease asked) settings song)
    same (AheadOf 0.2) asked.Value

    match Score.compile 48000<Hz> song |> Result.mapError ignore |> Result.bind (fun compiled -> Score.render settings.TailSeconds compiled |> Result.mapError ignore) with
    | Error() -> Assert.Fail "the offline render was refused"
    | Ok expected ->
        same true (atRelease.Value >= int64 expected.Length + 4800L)
        same (patternsOf expected) (patternsOf (Array.sub (pacing.Heard()) 0 expected.Length))

/// <summary>
/// The standard depths: fifty milliseconds ahead of one-shot sounds and a fifth of a second ahead of songs; the ring is the settings' own on a device that takes sound ahead and longer by the same sound on one that takes none.
/// </summary>
[<Fact>]
let ``the sound held ready is as long on every device`` () =
    same (512, 256, 0.05) (OutputSettings.standard.RingFrames, OutputSettings.standard.LargestBlock, OutputSettings.standard.AheadSeconds)
    same (4096, 1024, 0.2) (PlaySettings.standard.RingFrames, PlaySettings.standard.LargestBlock, PlaySettings.standard.AheadSeconds)
    let pacing = paced 48000 true
    let bare = pacing.Backend.Open(Request.automatic 7UL)
    let ahead = (holding 10L pacing (ref 0L) (ref AheadAutomatic)).Open(Request.automatic 7UL)

    match bare, ahead with
    | Ok bare, Ok ahead ->
        same 2912 (Depth.ring 0.05 512 48000 (bare.Playing.Ahead()))
        same 512 (Depth.ring 0.05 512 48000 (ahead.Playing.Ahead()))
    | _ -> Assert.Fail "the paced device was refused"
