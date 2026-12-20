module Fonia.Wav.Tests.RecordingTests

open System
open Xunit
open Fonia.Wav

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The error of a recording that must be refused, or a failed test.
/// </summary>
/// <param name="outcome">What Recording.create returned.</param>
/// <returns>The error.</returns>
let private refusal outcome =
    match outcome with
    | Error error -> error
    | Ok _ -> failwith "the recording was accepted"

/// <summary>
/// The recording a call must accept, or a failed test.
/// </summary>
/// <param name="outcome">What Recording.create returned.</param>
/// <returns>The recording.</returns>
let private accepted outcome =
    match outcome with
    | Ok recording -> recording
    | Error error -> failwithf "the recording was refused with %A" error

/// <summary>
/// A recording of one or more channels reports its rate, channels and frames.
/// </summary>
[<Fact>]
let ``a recording reports its rate, its channels and its frames`` () =
    let recording = accepted (Recording.create 44100 [| [| 0.5f; -0.5f; 0.0f |]; [| 1.0f; 2.0f; 3.0f |] |])
    same 44100 (Recording.sampleRate recording)
    same 2 (Recording.channelCount recording)
    same 3 (Recording.frameCount recording)
    same [| 1.0f; 2.0f; 3.0f |] (Array.item 1 (Recording.channels recording))

/// <summary>
/// A recording may have no frames.
/// </summary>
[<Fact>]
let ``a recording may have no frames`` () =
    same 0 (Recording.frameCount (accepted (Recording.create 8000 [| [||] |])))

/// <summary>
/// A sample rate that is not positive is refused with the rate.
/// </summary>
[<Fact>]
let ``a sample rate that is not positive is refused with the rate`` () =
    same (SampleRateNotPositive 0) (refusal (Recording.create 0 [| [| 0.0f |] |]))
    same (SampleRateNotPositive -44100) (refusal (Recording.create -44100 [| [| 0.0f |] |]))
    same (SampleRateNotPositive Int32.MinValue) (refusal (Recording.create Int32.MinValue [| [||] |]))

/// <summary>
/// A recording without channels is refused.
/// </summary>
[<Fact>]
let ``a recording without channels is refused`` () =
    same NoChannels (refusal (Recording.create 44100 [||]))

/// <summary>
/// Channels of different lengths are refused with the first channel that differs from the first channel.
/// </summary>
[<Fact>]
let ``channels of different lengths are refused with the first that differs`` () =
    same (ChannelLengthDiffers(1, 2, 1)) (refusal (Recording.create 44100 [| [| 0.0f; 0.0f |]; [| 0.0f |] |]))
    same (ChannelLengthDiffers(2, 0, 1)) (refusal (Recording.create 44100 [| [||]; [||]; [| 0.0f |] |]))

/// <summary>
/// A sample that is not finite is refused with its channel and frame, the first in channel order.
/// </summary>
[<Fact>]
let ``a sample that is not finite is refused with its channel and frame`` () =
    same (SampleNotFinite(0, 1)) (refusal (Recording.create 44100 [| [| 0.0f; Single.NaN |] |]))
    same (SampleNotFinite(1, 0)) (refusal (Recording.create 44100 [| [| 0.0f |]; [| Single.PositiveInfinity |] |]))
    same (SampleNotFinite(0, 1)) (refusal (Recording.create 44100 [| [| 0.0f; Single.NegativeInfinity |]; [| Single.NaN; 0.0f |] |]))

/// <summary>
/// Two recordings are the same bit for bit when the rate and every sample bit agree, and zeros of different signs differ.
/// </summary>
[<Fact>]
let ``two recordings are the same bit for bit only when every bit agrees`` () =
    let make rate channels = accepted (Recording.create rate channels)
    let reference = make 44100 [| [| 0.0f; 1.0f |]; [| 2.0f; 3.0f |] |]
    Assert.True(Recording.sameBits reference (make 44100 [| [| 0.0f; 1.0f |]; [| 2.0f; 3.0f |] |]))
    Assert.False(Recording.sameBits reference (make 48000 [| [| 0.0f; 1.0f |]; [| 2.0f; 3.0f |] |]))
    Assert.False(Recording.sameBits reference (make 44100 [| [| -0.0f; 1.0f |]; [| 2.0f; 3.0f |] |]))
    Assert.False(Recording.sameBits reference (make 44100 [| [| 0.0f; 1.0f |] |]))
    Assert.False(Recording.sameBits reference (make 44100 [| [| 0.0f |]; [| 2.0f |] |]))
    Assert.False(Recording.sameBits reference (make 44100 [| [| 0.0f; 1.0f |]; [| 2.0f; 3.5f |] |]))

/// <summary>
/// A recording owns its samples: an array the caller changes after making it, to a sample that is not finite or to another length, changes nothing of the recording, whose invariants were checked once.
/// </summary>
[<Fact>]
let ``a recording does not change when the caller changes the arrays it was made from`` () =
    let left = [| 0.25f; 0.5f; 0.75f |]
    let right = [| -0.25f; -0.5f; -0.75f |]
    let recording = accepted (Recording.create 44100 [| left; right |])
    left[1] <- Single.NaN
    right[2] <- Single.PositiveInfinity
    let channels = Recording.channels recording
    same [| 0.25f; 0.5f; 0.75f |] channels[0]
    same [| -0.25f; -0.5f; -0.75f |] channels[1]
    same 3 (Recording.frameCount recording)
