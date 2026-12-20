module Fonia.Device.CoreAudio.Tests.LatencyTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// The latency made of figures built by hand, or a failed test.
/// </summary>
/// <param name="figures">The figures.</param>
/// <returns>The latency.</returns>
let private latencyOf figures =
    match Latency.create figures with
    | Ok latency -> latency
    | Error refusal -> failwith $"the figures were refused: %A{refusal}"

/// <summary>
/// What this Mac's built-in output reported when it was probed: a buffer of 512 frames, a device latency of 16 and a safety offset of 93.
/// </summary>
[<Fact>]
let ``the device reports its buffer, its latency and its safety offset, each with what it covers`` () =
    let fake = make [] builtIn
    let device = opened fake automatic

    let expected =
        latencyOf
            [ { Covers = Covers.Buffer; Amount = InFrames 512 }
              { Covers = Covers.Device; Amount = InFrames 16 }
              { Covers = Covers.SafetyOffset; Amount = InFrames 93 } ]

    same (LatencyReported expected) (device.Port.Latency())
    same 621 (Latency.frames 44100 expected)
    same (LatencyReported expected) (device.Port.Latency())

/// <summary>
/// A figure of zero is the system saying nothing, and is left out; with every figure zero nothing is reported.
/// </summary>
[<Fact>]
let ``a figure of zero is left out and no figure at all is not reported`` () =
    let without = make [] { builtIn with SafetyOffsetFrames = 0 }
    let expected = latencyOf [ { Covers = Covers.Buffer; Amount = InFrames 512 }; { Covers = Covers.Device; Amount = InFrames 16 } ]
    same (LatencyReported expected) ((opened without automatic).Port.Latency())
    let nothing = make [] { builtIn with BufferFrames = 0; LatencyFrames = 0; SafetyOffsetFrames = 0 }
    same LatencyNotReported ((opened nothing automatic).Port.Latency())

/// <summary>
/// The answer is a reading made when the device was opened and does not change when the system's report does, nor is it ever the answer that the latency is not yet known: a Mac has no gesture to wait for.
/// </summary>
[<Fact>]
let ``the latency is the reading of the opening and never not yet known`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, _ = counting 10 2
    let before = device.Port.Latency()
    same (Ok()) (device.Port.Start source)
    fake.Report { builtIn with BufferFrames = 1024 }
    same before (device.Port.Latency())
    same true (before <> LatencyNotYetKnown)
