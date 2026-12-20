module Fonia.Engine.Tests.HeldVoiceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Flow
open Fonia.Engine
open Fonia.Synth
open Fonia.Patch
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The ports of the held voice: a pitch in hertz and a level with no unit.
/// </summary>
type Voice =
    {
        /// <summary>The pitch, in hertz.</summary>
        Pitch: Port<hertz>
        /// <summary>The level, with no unit.</summary>
        Level: Port<1>
    }

let private sound =
    Score.declare
        7
        3
        0.05
        (Synth.sineAt (Synth.parameter "pitch" Frequency 440.0) |> Synth.ringModulate (Synth.parameter "level" Level 1.0))
        (fun key -> { Pitch = Port.hertz key "pitch"; Level = Port.dimensionless key "level" })

let private ports = snd sound

let private total = 12000

/// <summary>
/// Whether a result is accepted, or the failure of the test.
/// </summary>
/// <param name="what">What was asked.</param>
/// <param name="result">The result.</param>
/// <returns>The value.</returns>
let private ok what result =
    match result with
    | Ok found -> found
    | Error fault -> failwith $"{what}: %A{fault}"

/// <summary>
/// The samples of a written score rendered in calls of one length.
/// </summary>
/// <param name="callLength">The length of the calls.</param>
/// <param name="written">The written events.</param>
/// <returns>The samples.</returns>
let private rendered callLength written =
    let engine = Score.definitions 48000 [ fst sound ] |> ok "definitions" |> Engine.create 48000 4 0.01 |> ok "engine"
    let scheduled = Score.scheduleChecked engine written |> ok "schedule"
    let lent = Lent.make callLength 1 engine |> ok "lent"
    let output = Array.zeroCreate<float32> total

    [ for start in 0..callLength .. total - 1 -> min callLength (total - start) ]
    |> List.fold
        (fun (before, offset) count ->
            let next, _ = calledOnce lent output offset count before
            next, offset + count)
        (Engine.enter scheduled engine, 0)
    |> ignore

    output

/// <summary>
/// The pattern of a single-precision number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

let private callLengths = [ 1; 64; 128; 1000; 12000 ]

/// <summary>
/// A voice that is joined to a new pitch while it sounds equals, bit for bit, the voice started with the closed form of the same curve, at every length of call.
/// </summary>
[<Fact>]
let ``a joined voice equals the voice started with the closed form of the same pitch bit for bit`` () =
    let joined =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth) |> Score.atSecond 0.01 ]

    let closed =
        Flow.sequence
            [ Flow.forSeconds (seconds 0.01) (Flow.constant (hertz 440.0)) ]
            (Flow.between (hertz 440.0) (hertz 660.0) (seconds 0.05) Ease.smooth)

    let started =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base closed |> Score.atSecond 0.0 ]

    for length in callLengths do
        Assert.Equal<uint32[]>(Array.map bitsOf (rendered length started), Array.map bitsOf (rendered length joined))

/// <summary>
/// Two joins one after the other equal the closed form of the three curves, bit for bit.
/// </summary>
[<Fact>]
let ``two joins in a row equal the closed form of their curves bit for bit`` () =
    let joined =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth) |> Score.atSecond 0.01
          Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 550.0) (seconds 0.04) Ease.linear) |> Score.atSecond 0.08 ]

    let closed =
        Flow.sequence
            [ Flow.forSeconds (seconds 0.01) (Flow.constant (hertz 440.0))
              Flow.forSeconds (seconds 0.05) (Flow.between (hertz 440.0) (hertz 660.0) (seconds 0.05) Ease.smooth)
              Flow.forSeconds (seconds 0.02) (Flow.constant (hertz 660.0)) ]
            (Flow.between (hertz 660.0) (hertz 550.0) (seconds 0.04) Ease.linear)

    let started =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base closed |> Score.atSecond 0.0 ]

    for length in [ 64; 1000; 12000 ] do
        Assert.Equal<uint32[]>(Array.map bitsOf (rendered length started), Array.map bitsOf (rendered length joined))

/// <summary>
/// A join is phase continuous: where the pitch glides from 440 to 3000 hertz in two milliseconds, no step between two samples exceeds the largest step a sine of the largest pitch can take.
/// </summary>
[<Fact>]
let ``a quick join leaves no step between two samples above the largest a sine of the top pitch can take`` () =
    let joined =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 3000.0) (seconds 0.002) Ease.linear) |> Score.atSecond 0.01 ]

    let samples = rendered 128 joined
    let bound = 2.0 * Math.Sin(Math.PI * 3000.0 / 48000.0) + 1.0 / 1048576.0
    let largest = samples |> Array.pairwise |> Array.map (fun (before, after) -> abs (float (after - before))) |> Array.max
    Assert.True(largest <= bound, $"a step of {largest} exceeds {bound}")

/// <summary>
/// A level that ramps while the pitch is joined is the voice without the level, each sample times the level's closed form, the product rounded once in single precision.
/// </summary>
[<Fact>]
let ``a level that ramps beside a join is the joined voice times the line's closed form`` () =
    let joined =
        [ Score.atSecond 0.0 (Score.start 7 5 [])
          Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth) |> Score.atSecond 0.01 ]

    let ramped =
        joined
        @ [ Score.atSecond 0.0 (SetLevel(TargetInstance(InstanceId 5L), 1.0f))
            Score.atSecond 0.02 (RampLevel(TargetInstance(InstanceId 5L), 0.25f, 4800L<sample>)) ]

    let plain = rendered 128 joined
    let withLevel = rendered 128 ramped
    let start = 960
    let length = 4800

    let line sample =
        match sample >= start + length, sample <= start with
        | true, _ -> 0.25f
        | false, true -> 1.0f
        | false, false -> float32 (1.0 + ((0.25 - 1.0) * float (sample - start)) / float length)

    let expected = plain |> Array.mapi (fun index sample -> sample * line index)
    Assert.Equal<uint32[]>(Array.map bitsOf expected, Array.map bitsOf withLevel)
