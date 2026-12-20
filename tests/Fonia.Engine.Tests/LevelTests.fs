module Fonia.Engine.Tests.LevelTests

open System
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.BusSupport

let private total = 12000

/// <summary>
/// A tone with a pitch port and a level port, rising and falling.
/// </summary>
/// <returns>The patch.</returns>
let private tone () =
    Synth.sineAt (Synth.parameter "pitch" Frequency 440.0)
    |> Synth.envelope [ Synth.straight 0.0 (float 240 / 48000.0) 0.0 1.0; Synth.straight (float 240 / 48000.0) (float 24000 / 48000.0) 1.0 0.0 ]
    |> Synth.ringModulate (Synth.parameter "level" Level 1.0)

/// <summary>
/// The two definitions: the tone, and the tone with a gain stage of 0.7.
/// </summary>
/// <returns>The written definitions.</returns>
let private written () =
    [ Score.definition 1 1 0.05 (tone ())
      Score.definition 2 1 0.05 (tone () |> Synth.gain 0.7) ]

/// <summary>
/// An engine of the two definitions.
/// </summary>
/// <returns>The engine.</returns>
let private engineOfTones () =
    let made = Score.definitions 48000 (written ()) |> Result.defaultWith (fun faults -> failwith $"%A{faults}")
    Engine.create 48000 8 (ScoreSupport.secondsAt48000 480) made |> Result.defaultWith (fun refused -> failwith $"%A{refused}")

/// <summary>
/// The events of a played note: its start and its release.
/// </summary>
/// <param name="definition">The definition started.</param>
/// <returns>The events.</returns>
let private noteOf definition =
    [ ev 0L 1L (Score.start definition 1 [ "pitch", 440.0 ]); ev 8000L 2L (Score.release 1) ]

/// <summary>
/// Plays events through calls of the given length.
/// </summary>
/// <param name="size">The length of the calls.</param>
/// <param name="events">The events.</param>
/// <returns>The run.</returns>
let private playedThrough size events =
    let engine = engineOfTones ()
    let lengths = List.replicate (total / size) size @ (if total % size = 0 then [] else [ total % size ])
    play (lentFor total engine) engine (deliveredFirst events lengths)

/// <summary>
/// Plays events through one call.
/// </summary>
/// <param name="events">The events.</param>
/// <returns>The run.</returns>
let private played events = playedThrough total events

/// <summary>
/// The level event of the first instance.
/// </summary>
/// <param name="at">The sample.</param>
/// <param name="sequence">The sequence number.</param>
/// <param name="level">The level.</param>
/// <returns>The event.</returns>
let private levelOf at sequence level =
    ev at sequence (SetLevel(TargetInstance(InstanceId 1L), level))

/// <summary>
/// The level as a ramp of a level over a length gives it at a sample, written out by hand from the closed form: the held value before the start, the end value from the end, a straight line between.
/// </summary>
/// <param name="start">The first sample of the ramp.</param>
/// <param name="length">The samples it lasts.</param>
/// <param name="from">The value at the start.</param>
/// <param name="target">The value at the end.</param>
/// <param name="sample">The sample.</param>
/// <returns>The factor, rounded once to single precision.</returns>
let private lineAt start length from target sample =
    match sample >= start + length, sample <= start with
    | true, _ -> float32 target
    | false, true -> float32 from
    | false, false -> float32 (from + ((target - from) * float (sample - start)) / float length)

/// <summary>
/// A constant level multiplies every sample by it, once, in single precision: the samples of a note with a level set before its first sample are the samples of the note without it, each times the level, bit for bit, release included.
/// </summary>
/// <param name="level">The level.</param>
[<Theory>]
[<InlineData(0.0)>]
[<InlineData(0.001)>]
[<InlineData(0.25)>]
[<InlineData(0.7)>]
[<InlineData(1.0)>]
[<InlineData(2.5)>]
let ``a constant level scales every sample exactly`` level =
    let g = float32 level
    let bare = played (noteOf 1)
    let levelled = played (levelOf 0L 3L g :: noteOf 1)
    sameSamples (bare.Heard |> Array.map (fun sample -> sample * g + 0.0f)) levelled.Heard
    same true (bare.Heard |> Array.exists (fun sample -> sample <> 0.0f))

/// <summary>
/// The constant level is the constant stage of a patch where nothing else is in play, and within two units in the last place where a fade is: the same note through a definition with a gain stage of the same value gives the same bits up to the release, and in the release the two differ by at most two units in the last place (measured: two), because the patch's stage multiplies by the gain before the engine's fade and the engine's level multiplies after it (DIVERGENCES.md, D-014).
/// </summary>
[<Fact>]
let ``a constant level equals the same note through the constant stage`` () =
    let through = played (noteOf 2)
    let levelled = played (levelOf 0L 3L (float32 0.7) :: noteOf 1)
    sameSamples (Array.sub through.Heard 0 8000) (Array.sub levelled.Heard 0 8000)

    let apart =
        Array.map2 (fun one other -> abs (BitConverter.SingleToInt32Bits one - BitConverter.SingleToInt32Bits other)) through.Heard levelled.Heard

    Assert.True((Array.max apart <= 2), $"the largest distance is {Array.max apart} units in the last place at {Array.findIndex (fun distance -> distance = Array.max apart) apart}")
    same true (apart |> Array.exists (fun distance -> distance = 1))

/// <summary>
/// A ramp of the level over a length is the ramp of the closed form applied to the rendered samples: the factor at each sample is the held value before the ramp, the end value after it and a straight line between, rounded once to single precision, and each sample is the bare note's times it, bit for bit. The ramps include one over a release, one of length zero, one of length one, and one that starts the note.
/// </summary>
/// <param name="start">The sample the ramp is asked for.</param>
/// <param name="length">The samples it lasts.</param>
/// <param name="target">The level it reaches.</param>
[<Theory>]
[<InlineData(1000L, 2000L, 0.0)>]
[<InlineData(1000L, 2000L, 3.0)>]
[<InlineData(1000L, 0L, 0.5)>]
[<InlineData(1000L, 1L, 0.5)>]
[<InlineData(0L, 5000L, 0.25)>]
[<InlineData(7000L, 4000L, 2.0)>]
[<InlineData(9000L, 100L, 5.0)>]
let ``a ramp of the level is the closed form applied to the samples`` start length target =
    let bare = played (noteOf 1)
    let ramped = played (ev start 3L (RampLevel(TargetInstance(InstanceId 1L), float32 target, length * 1L<sample>)) :: noteOf 1)
    let expected = bare.Heard |> Array.mapi (fun index sample -> sample * lineAt start length 1.0 (float (float32 target)) (int64 index) + 0.0f)
    sameSamples expected ramped.Heard

/// <summary>
/// A second ramp asked while the first runs starts from the level the first has at that sample, rounded to single precision as the samples were multiplied by it: the factor is continuous at the event.
/// </summary>
[<Fact>]
let ``a second ramp starts from the value the first has`` () =
    let bare = played (noteOf 1)

    let both =
        played
            (ev 1000L 3L (RampLevel(TargetInstance(InstanceId 1L), 0.2f, 2000L<sample>))
             :: ev 2000L 4L (RampLevel(TargetInstance(InstanceId 1L), 1.5f, 1000L<sample>))
             :: noteOf 1)

    let first = lineAt 1000L 2000L 1.0 (float 0.2f)
    let joint = float (first 2000L)

    let factor sample =
        match sample <= 2000L with
        | true -> first sample
        | false -> lineAt 2000L 1000L joint (float 1.5f) sample

    sameSamples (bare.Heard |> Array.mapi (fun index sample -> sample * factor (int64 index) + 0.0f)) both.Heard

/// <summary>
/// The caller's level is kept apart from the fade: a level asked after a release, whether it rises or falls, leaves the instance's removal where the release put it, and each sample is the released note's times the level's factor, so a fading instance is never made to sound again nor kept from its end.
/// </summary>
[<Fact>]
let ``a level asked during a release changes neither the fade nor the removal`` () =
    let bare = played (noteOf 1)
    let louder = played (ev 8500L 3L (RampLevel(TargetInstance(InstanceId 1L), 5.0f, 1000L<sample>)) :: noteOf 1)
    let quieter = played (ev 8500L 3L (SetLevel(TargetInstance(InstanceId 1L), 0.0f)) :: noteOf 1)
    let lifeOf run = VoiceTable.find (InstanceId 1L) (Engine.table run.Ended) |> Option.map _.Life
    same (lifeOf bare) (lifeOf louder)
    same (lifeOf bare) (lifeOf quieter)
    same None (lifeOf louder)
    sameSamples (bare.Heard |> Array.mapi (fun index sample -> sample * lineAt 8500L 1000L 1.0 5.0 (int64 index) + 0.0f)) louder.Heard
    sameSamples (bare.Heard |> Array.mapi (fun index sample -> if index >= 8500 then sample * 0.0f + 0.0f else sample)) quieter.Heard

    let lines run = run.Recorded |> List.map (lineOf true)
    same (lines bare |> List.length) (lines louder |> List.length |> fun count -> count - 1)

/// <summary>
/// A level that is not allowed (not a number, infinite, below zero) is refused as out of range and changes nothing; one for an instance or a bus that does not exist is refused as unknown.
/// </summary>
[<Fact>]
let ``a level that is not allowed or for nothing is refused with a reason`` () =
    let bare = played (noteOf 1)

    let refusedWith events =
        let made = played events
        sameSamples bare.Heard made.Heard
        made.Recorded |> List.choose (function Refused(_, reason) -> Some reason | _ -> None)

    same [ Reason.OutOfRange ] (refusedWith (levelOf 100L 3L Single.NaN :: noteOf 1))
    same [ Reason.OutOfRange ] (refusedWith (levelOf 100L 3L -0.5f :: noteOf 1))
    same [ Reason.OutOfRange ] (refusedWith (levelOf 100L 3L Single.PositiveInfinity :: noteOf 1))
    same [ Reason.OutOfRange ] (refusedWith (ev 100L 3L (RampLevel(TargetInstance(InstanceId 1L), Single.NaN, 10L<sample>)) :: noteOf 1))
    same [ Reason.UnknownInstance ] (refusedWith (ev 100L 3L (SetLevel(TargetInstance(InstanceId 9L), 0.5f)) :: noteOf 1))
    same [ Reason.UnknownBus ] (refusedWith (ev 100L 3L (SetLevel(TargetBus(BusName "none"), 0.5f)) :: noteOf 1))
    same [ Reason.UnknownBus ] (refusedWith (ev 100L 3L (RampLevel(TargetBus(BusName "none"), 0.5f, 10L<sample>)) :: noteOf 1))

/// <summary>
/// Whatever the length of the calls, a note with level events at samples that fall inside calls gives the same bits and the same journal.
/// </summary>
/// <param name="size">The length of the calls.</param>
[<Theory>]
[<InlineData(12000)>]
[<InlineData(4096)>]
[<InlineData(128)>]
[<InlineData(7)>]
[<InlineData(1)>]
let ``level events give the same bits and journal at every call length`` size =
    let events =
        [ levelOf 333L 3L 0.5f
          ev 1500L 4L (RampLevel(TargetInstance(InstanceId 1L), 1.5f, 3001L<sample>))
          levelOf 5000L 5L 0.9f ]
        @ noteOf 1

    let whole = played events
    let cut = playedThrough size events
    sameSamples whole.Heard cut.Heard
    same (whole.Recorded |> List.map (lineOf true)) (cut.Recorded |> List.map (lineOf true))

/// <summary>
/// A bus has a level too: the output of a bus with a level set before its first sample is the bus's output without it times the level, bit for bit (a zero is added to the main mix, so a signed zero is the same), and a ramp of a bus's level is the closed form over its output.
/// </summary>
/// <param name="level">The level.</param>
[<Theory>]
[<InlineData(0.0)>]
[<InlineData(0.5)>]
[<InlineData(1.7)>]
let ``the level of a bus scales its output exactly`` level =
    let g = float32 level
    let engine = busEngineOf MixedOnly 4 1

    let events extra =
        scheduled ([ declared "send" echoBusId ] @ startedInto 0L voiceId 1 "send" @ extra)

    let run extra = playedIn engine (events extra) 4096 24000
    let bare, _, _ = run []
    let levelled, _, _ = run [ Score.at 0L<sample> (SetLevel(TargetBus(BusName "send"), g)) ]
    sameSamples (bare |> Array.map (fun sample -> sample * g + 0.0f)) levelled
    same true (bare |> Array.exists (fun sample -> sample <> 0.0f))

    let ramped, _, _ = run [ Score.at 4000L<sample> (RampLevel(TargetBus(BusName "send"), g, 3000L<sample>)) ]
    sameSamples (bare |> Array.mapi (fun index sample -> sample * lineAt 4000L 3000L 1.0 (float g) (int64 index) + 0.0f)) ramped

/// <summary>
/// A piece with no level event is untouched: an instance that never had a level has the gain it always had, held at one, and an event that sets the level to one restores exactly that gain.
/// </summary>
[<Fact>]
let ``a level of one is the gain of an instance that never had a level`` () =
    let engine = engineOfTones ()
    let bare = play (lentFor total engine) engine (deliveredFirst (noteOf 1) [ total ])
    let one = play (lentFor total engine) engine (deliveredFirst (levelOf 0L 3L 2.0f :: levelOf 1L 4L 1.0f :: noteOf 1) [ total ])
    let gainOf run = VoiceTable.instances (Engine.table run.Ended) |> List.map (fun each -> Sounding.level each.State)
    same (gainOf bare) (gainOf one)
    let released = play (lentFor total engine) engine (deliveredFirst (noteOf 1) [ 8100 ])
    let shown = VoiceTable.instances (Engine.table released.Ended) |> List.map (fun each -> Sounding.level each.State |> function Fading _ -> true | _ -> false)
    same [ true ] shown
