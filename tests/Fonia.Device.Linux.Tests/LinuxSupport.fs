module Fonia.Device.Linux.Tests.LinuxSupport

open System
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Linux

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let server =
    {
        ServerName = "pulseaudio"
        ServerVersion = "16.1"
        ProtocolVersion = 35
        DefaultSinkName = "fonia"
    }

let sink =
    {
        SinkName = "fonia"
        SinkRate = 48000
        SinkChannels = 2
    }

let grantedBuffer =
    {
        MaxLength = 4194304
        TargetLength = 15360
        PreBuffer = 15000
        MinRequest = 3840
    }

let automatic = Request.automatic 7UL

/// <summary>
/// A source that gives a counting sequence of float32 samples, the next one after the last, and as many as it is told it has.
/// </summary>
/// <param name="available">How many samples it can give in all.</param>
/// <returns>The source and the function that tells how many calls it has had.</returns>
let sequenceSource available =
    let given = ref 0
    let calls = ref 0

    let source =
        { new IFrameSource with
            /// <summary>Writes the next samples of the sequence, as many as are left, up to the span.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The whole frames written, taking two samples to a frame.</returns>
            member _.Fill target =
                calls.Value <- calls.Value + 1
                let samples = min target.Length (available - given.Value)
                let frames = samples / 2

                for index in 0 .. frames * 2 - 1 do
                    target[index] <- float32 (given.Value + index + 1)

                given.Value <- given.Value + frames * 2
                frames }

    source, (fun () -> calls.Value)

/// <summary>
/// The bits of a float32 sample, so that two samples are compared as they are and not as numbers.
/// </summary>
/// <param name="sample">The sample.</param>
/// <returns>Its bits.</returns>
let bitsOf sample = BitConverter.SingleToInt32Bits sample
