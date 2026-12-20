module Fonia.Device.Tests.DeviceSupport

open System
open System.Threading
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Device

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or built by another path.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let encodings =
    [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ]

let destination =
    {
        RatesOffered = OnlyRate 48000
        NaturalRate = 48000
        ChannelsOffered = 2
        NaturalChannels = 1
        EncodingsOffered = encodings
        NaturalEncoding = FloatingPoint32
    }

/// <summary>
/// A script of blocks asked on the caller's thread by a device that stays and takes the format.
/// </summary>
/// <param name="blocks">The frames of each block.</param>
/// <returns>The script.</returns>
let scriptOf blocks =
    {
        Offer = destination
        Blocks = blocks
        Driving = OnCallersThread
        Presence = Stays
        Acceptance = AcceptsFormat
    }

/// <summary>
/// A request for an encoding, a number of channels and a dither, with the seed 7.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="dither">The dither.</param>
/// <returns>The request.</returns>
let requestOf encoding channels dither =
    {
        Request.automatic 7UL with
            AskedEncoding = EncodingOf encoding
            AskedChannels = ChannelsOf channels
            AskedDither = dither
    }

/// <summary>
/// A simulated device opened, or a failed test when it is refused.
/// </summary>
/// <param name="script">What the device does.</param>
/// <param name="request">The request for the format.</param>
/// <returns>The simulation.</returns>
let opened script request =
    match SimulatedDevice.create script request with
    | Ok simulation -> simulation
    | Error fault -> failwithf "refused with %A" fault

/// <summary>
/// A source that gives the samples of an array in order and then nothing, and what it saw of the calls made on it.
/// </summary>
[<NoEquality; NoComparison>]
type Listening =
    {
        /// The source.
        Source: IFrameSource
        /// The length of the span lent in each call, in order.
        Lengths: unit -> int list
        /// The managed thread that made each call, in order.
        Threads: unit -> int list
    }

/// <summary>
/// A source over the samples of an array.
/// </summary>
/// <param name="samples">The samples, one channel.</param>
/// <returns>The source and what it saw.</returns>
let listeningTo samples =
    let position = ref 0
    let lengths = ref []
    let threads = ref []

    let source =
        { new IFrameSource with
            /// <summary>Gives the next samples of the array and notes the call.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The samples given.</returns>
            member _.Fill target =
                let given = min target.Length (Array.length samples - position.Value)
                Span<float32>(samples, position.Value, given).CopyTo target
                position.Value <- position.Value + given
                lengths.Value <- target.Length :: lengths.Value
                threads.Value <- Thread.CurrentThread.ManagedThreadId :: threads.Value
                given }

    {
        Source = source
        Lengths = fun () -> List.rev lengths.Value
        Threads = fun () -> List.rev threads.Value
    }

/// <summary>
/// A source over the interleaved samples of a number of channels that gives whole frames.
/// </summary>
/// <param name="channels">The channels of each frame.</param>
/// <param name="samples">The samples, interleaved.</param>
/// <returns>The source and what it saw.</returns>
let listeningToFrames channels samples =
    let position = ref 0
    let lengths = ref []
    let threads = ref []

    let source =
        { new IFrameSource with
            /// <summary>Gives the next whole frames of the array and notes the call.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                let available = min target.Length (Array.length samples - position.Value)
                let given = available - available % channels
                Span<float32>(samples, position.Value, given).CopyTo target
                position.Value <- position.Value + given
                lengths.Value <- target.Length :: lengths.Value
                threads.Value <- Thread.CurrentThread.ManagedThreadId :: threads.Value
                given / channels }

    {
        Source = source
        Lengths = fun () -> List.rev lengths.Value
        Threads = fun () -> List.rev threads.Value
    }

/// <summary>
/// The samples of a test stream: a sine of a made-up frequency, and the extremes at the start.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let samplesOf count =
    Array.init count (fun index ->
        match index with
        | 0 -> 1.0f
        | 1 -> -1.0f
        | 2 -> 0.0f
        | _ -> float32 (0.9 * sin (0.37 * float index)))

/// <summary>
/// The bytes the format function gives for the whole stream in one block at position zero.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="samples">The samples, interleaved, the granted channels per frame.</param>
/// <returns>The bytes.</returns>
let packedOnce grant samples =
    let target =
        Array.zeroCreate<byte> (int (Frames.byteCount grant (Array.length samples / grant.GrantedChannels)))

    match Frames.pack grant 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() -> target
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// Starts a device on a source and stops it, or fails the test on a fault.
/// </summary>
/// <param name="device">The device.</param>
/// <param name="source">The source.</param>
let runOnce (device: IDevice) source =
    match device.Start source with
    | Ok() ->
        match device.Stop() with
        | Ok() -> ()
        | Error fault -> failwithf "stop refused with %A" fault
    | Error fault -> failwithf "start refused with %A" fault
