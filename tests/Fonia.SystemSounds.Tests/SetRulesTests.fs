module Fonia.SystemSounds.Tests.SetRulesTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia
open Fonia.Tests
open Fonia.SystemSounds.Tests.SetMeasures

let private madeNames =
    [ "tap"; "press"; "release"; "toggleOn"; "toggleOff"; "tick"; "keyStroke"; "select"
      "success"; "failure"; "warning"; "information"; "question"; "denied"; "correct"; "wrong"
      "add"; "remove"; "edit"; "save"; "undo"; "redo"; "copy"; "paste"
      "notify"; "send"; "receive"; "mention"; "reminder"; "invite"; "ring"; "hangUp"
      "alarm"; "timerStart"; "timerDone"; "countdown"; "snooze"; "hour"; "urgent"; "allClear"
      "scan"; "capture"; "connect"; "disconnect"; "lock"; "unlock"; "charging"; "batteryLow"
      "start"; "step"; "complete"; "pause"; "resume"; "cancel"; "refresh"; "transfer" ]

let private repeating = [ "alarm"; "ring"; "countdown" ]

let private pairs =
    [ "open", "close"
      "connect", "disconnect"
      "lock", "unlock"
      "toggleOn", "toggleOff"
      "pause", "resume"
      "undo", "redo"
      "send", "receive"
      "expand", "collapse"
      "forward", "back"
      "press", "release"
      "success", "failure"
      "correct", "wrong"
      "add", "remove"
      "alarm", "allClear"
      "charging", "batteryLow"
      "timerStart", "timerDone" ]

/// <summary>
/// The seconds of a render that holds the whole of a sound: two seconds, and four for the sounds that may repeat a figure.
/// </summary>
/// <param name="name">The name of the sound.</param>
/// <returns>The seconds.</returns>
let private secondsFor name =
    if List.contains name repeating then 4.0 else 2.0

let private renders =
    lazy
        (SystemSound.all
         |> List.map (fun (name, sound) -> name, sound, RenderSound.samples rate (secondsFor name) sound))

let private frames =
    lazy (renders.Value |> List.map (fun (name, _, samples) -> name, bandFrames (Array.map float samples)))

/// <summary>
/// The samples of a sound in double precision.
/// </summary>
/// <param name="samples">The single-precision samples.</param>
/// <returns>The samples widened.</returns>
let private widened samples = Array.map float samples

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
/// Fails with the facts when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value found.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but found %A{actual}"

/// <summary>
/// Checks R6: the list holds exactly the sounds made, each once, in the order of the specification's table.
/// </summary>
[<Fact>]
let ``the list holds exactly the sounds made in the order of the table`` () =
    same madeNames (SystemSound.all |> List.map fst)
    same (List.length madeNames) (List.length (List.distinct madeNames))

/// <summary>
/// Checks R1: every sound is at least ten milliseconds long and at most 400, or 1500 for the three that may repeat.
/// </summary>
[<Fact>]
let ``every sound is between ten and four hundred milliseconds long`` () =
    for name, _, samples in renders.Value do
        let longest = if List.contains name repeating then 1500.0 else 400.0

        match lengthMilliseconds (widened samples) with
        | Some length -> Assert.True(length >= 10.0 && length <= longest, $"{name} is {length} ms long")
        | None -> Assert.Fail $"{name} is silent"

/// <summary>
/// Checks R2: the peak of every sound at normal is between 0.25 and 0.40.
/// </summary>
[<Fact>]
let ``every sound peaks between a quarter and two fifths of full scale`` () =
    for name, _, samples in renders.Value do
        let found = peak (widened samples)
        Assert.True(found >= 0.25 && found <= 0.40, $"{name} peaks at {found}")

/// <summary>
/// Checks R2: the loudness of every sound is between minus 23 and minus 17 decibels of full scale.
/// </summary>
[<Fact>]
let ``every sound is between minus 23 and minus 17 decibels loud`` () =
    for name, _, samples in renders.Value do
        let found = loudnessDecibels (widened samples)
        Assert.True(found >= -23.0 && found <= -17.0, $"{name} is {found} dBFS")

/// <summary>
/// Checks R3: every sound starts from silence and rises by no more than half its peak in the first millisecond.
/// </summary>
[<Fact>]
let ``no sound starts with a click`` () =
    for name, _, samples in renders.Value do
        let wide = widened samples
        Assert.True(abs wide[0] <= 0.001, $"{name} starts at {wide[0]}")
        Assert.True(startShare wide <= 0.5, $"{name} reaches {startShare wide} of its peak in a millisecond")

/// <summary>
/// Checks R3: every sound has ended by itself by one and a half seconds, or three for the three that may repeat.
/// </summary>
[<Fact>]
let ``every sound has died away and is not cut`` () =
    for name, _, samples in renders.Value do
        let from = if List.contains name repeating then 3.0 else 1.5
        let found = peakAfter from (widened samples)
        Assert.True(found <= 0.0001, $"{name} still sounds at {found} after {from} s")

/// <summary>
/// Checks R4: the measure finds two sines a minor third apart nearer than two octaves and farther than the bound, so it can see.
/// </summary>
[<Fact>]
let ``the measure finds the calibration pair above the bound`` () =
    let pluck frequency =
        Synth.sineAt (frequency * 1.0<Hz>)
        |> Synth.envelope { Envelope.pluck with Attack = 0.002<s>; Decay = 0.1<s> }
        |> Synth.level 0.35
        |> RenderSound.samples rate 2.0
        |> widened

    let reference = pluck 1000.0
    let third = distance reference (pluck (1000.0 * 1.189207115))
    let octave = distance reference (pluck 2000.0)
    Assert.InRange(third, 2.1, 2.3)
    Assert.InRange(octave, 4.4, 4.7)
    Assert.Equal(0.0, distance reference reference)

/// <summary>
/// Checks R4: no two sounds of the set are nearer than two decibels.
/// </summary>
[<Fact>]
let ``no two sounds are nearer than two decibels`` () =
    for index, (first, left) in List.indexed frames.Value do
        for second, right in List.skip (index + 1) frames.Value do
            let found = distanceOfFrames left right
            Assert.True(found >= 2.0, $"{first} and {second} are {found} dB apart")

/// <summary>
/// Checks R4: each pair that is made is nearer to each other than the median distance between two sounds of the set.
/// </summary>
[<Fact>]
let ``a pair is nearer than the median distance of the set`` () =
    let all =
        [ for index, (_, left) in List.indexed frames.Value do
              for _, right in List.skip (index + 1) frames.Value -> distanceOfFrames left right ]
        |> List.sort

    let median = all[List.length all / 2]
    let framesOf name = frames.Value |> List.tryFind (fun (found, _) -> found = name) |> Option.map snd

    let made =
        pairs
        |> List.choose (fun (first, second) ->
            match framesOf first, framesOf second with
            | Some left, Some right -> Some(first, second, distanceOfFrames left right)
            | _ -> None)

    for first, second, found in made do
        Assert.True(found <= median, $"{first} and {second} are {found} dB apart and the median is {median}")

/// <summary>
/// Checks R5: every sound is a one-shot of oscillators that compiles: no port, an envelope last, a sustain of nothing.
/// </summary>
[<Fact>]
let ``every sound is a one-shot with a fixed pitch and no port`` () =
    for name, sound in SystemSound.all do
        Assert.True(Result.isOk (Sound.toPatch sound), $"{name} does not compile")

        match Sound.origin sound with
        | Origin.Oscillator(_, Source.Held _) -> ()
        | Origin.Oscillator(_, Source.Driven _)
        | Origin.Lifted _ -> Assert.Fail $"{name} does not start from an oscillator at a fixed frequency"

        let sustains =
            Sound.stages sound
            |> List.choose (fun stage ->
                match stage with
                | Stage.Enveloped envelope -> Some envelope.Sustain
                | _ -> None)

        Assert.True(List.tryLast sustains = Some 0.0, $"{name} has no envelope that ends in silence")

/// <summary>
/// Checks R5: the same sound rendered twice is the same bits.
/// </summary>
[<Fact>]
let ``every sound renders to the same bits twice`` () =
    for name, sound, samples in renders.Value do
        let again = RenderSound.samples rate (secondsFor name) sound
        Assert.True(hashOf samples = hashOf again, $"{name} differs between two renders")

/// <summary>
/// The stored hash of each sound: one line per sound, its name and the 64 digits.
/// </summary>
/// <returns>The pairs of a name and its hash.</returns>
let private stored () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "StoredHashes.txt"))
    |> Array.filter (fun line -> line.Trim() <> "")
    |> Array.map (fun line -> line.Split ' ' |> fun parts -> parts[0], parts[1])
    |> List.ofArray

/// <summary>
/// Checks R5: the hash of each rendered sound is the one stored, and the file holds exactly the sounds made.
/// </summary>
[<Fact>]
let ``every sound is the stored hash of its design`` () =
    same (SystemSound.all |> List.map fst) (stored () |> List.map fst)

    for name, _, samples in renders.Value do
        let expected = stored () |> List.find (fun (found, _) -> found = name) |> snd
        Assert.True(hashOf samples = expected, $"{name}: expected {expected} but rendered {hashOf samples}")

/// <summary>
/// Checks the strength: every sound made strong stays under full scale with room to spare, and soft is quieter than normal.
/// </summary>
[<Fact>]
let ``every sound made strong stays under 0.95 and made soft is quieter`` () =
    for name, sound, samples in renders.Value do
        let strong = RenderSound.samples rate (secondsFor name) (Strength.strong sound) |> widened |> peak
        let soft = RenderSound.samples rate (secondsFor name) (Strength.soft sound) |> widened |> peak
        Assert.True(strong < 0.95, $"{name} strong peaks at {strong}")
        Assert.True(soft < peak (widened samples), $"{name} soft is not quieter")

/// <summary>
/// Checks the user's three lines compile as written, as values that play when called.
/// </summary>
[<Fact>]
let ``the three lines of the user compile as written`` () =
    let lines =
        [ fun () -> SystemSound.success |> Audio.play
          fun () -> SystemSound.success |> Strength.soft |> Audio.play
          fun () -> SystemSound.failure |> Strength.strong |> Reverb.hall Reverb.small |> Audio.play ]

    same 3 (List.length lines)

/// <summary>
/// Checks that the three lines play over a simulated device: the same functions that Audio.play is made of, with the simulated backend.
/// </summary>
[<Fact>]
let ``the three lines play over a simulated device`` () =
    let play sound =
        Playing.sound (Backends.simulatedAt 48000) PlaySettings.standard sound

    same (Ok()) (SystemSound.success |> play)
    same (Ok()) (SystemSound.success |> Strength.soft |> play)
    same (Ok()) (SystemSound.failure |> Strength.strong |> Reverb.hall Reverb.small |> play)
