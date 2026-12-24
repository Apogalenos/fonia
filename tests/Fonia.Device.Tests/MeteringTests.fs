[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.MeteringTests

open System
open Xunit
open Fonia
open Fonia.Output
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Tests.Allocation

/// <summary>
/// A port the test feeds itself: starting it keeps the source, and its state is what the test last set.
/// </summary>
/// <param name="channels">The channels granted.</param>
/// <param name="rate">The rate granted.</param>
/// <returns>The port, the cell holding the source and the cell holding the state.</returns>
let private held channels rate =
    let kept = ref None
    let state = ref Stopped

    let offer =
        { destination with
            RatesOffered = OnlyRate rate
            NaturalRate = rate
            ChannelsOffered = channels
            NaturalChannels = channels }

    let grant = Request.grant (requestOf FloatingPoint32 channels DitherNone) offer

    let port =
        { new IDevice with
            /// <summary>The offer.</summary>
            member _.Offered = offer
            /// <summary>The grant.</summary>
            member _.Granted = grant
            /// <summary>The state the test set.</summary>
            /// <returns>The state.</returns>
            member _.State() = state.Value
            /// <summary>Keeps the source.</summary>
            /// <param name="source">The source.</param>
            /// <returns>Unit.</returns>
            member _.Start source =
                kept.Value <- Some source
                state.Value <- Started
                Ok()
            /// <summary>Stops.</summary>
            /// <returns>Unit.</returns>
            member _.Stop() =
                state.Value <- Stopped
                Ok()
            /// <summary>No events.</summary>
            /// <returns>None.</returns>
            member _.TakeEvents() = []
            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = PlaysAsAsked
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency _ = Urgency.none
            /// <summary>No latency.</summary>
            /// <returns>Not reported.</returns>
            member _.Latency() = LatencyNotReported }

    port, kept, state

/// <summary>
/// A source whose sample at a frame and a channel is a function of both.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="sample">The sample of a frame and a channel.</param>
/// <returns>A source that fills every frame it is lent, from where it last stopped.</returns>
let private sourceOf channels sample =
    let next = ref 0

    { new IFrameSource with
        /// <summary>Fills the whole span.</summary>
        /// <param name="target">The span.</param>
        /// <returns>The frames.</returns>
        member _.Fill target =
            let frames = target.Length / channels

            for frame in 0 .. frames - 1 do
                for channel in 0 .. channels - 1 do
                    target[frame * channels + channel] <- sample (next.Value + frame) channel

            next.Value <- next.Value + frames
            frames }

/// <summary>
/// An observed port fed by a source, the function that asks it for one block and the function that reads it.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="source">The source.</param>
/// <returns>The function that asks for a block of frames and the reading.</returns>
let private fed channels source =
    let port, kept, _ = held channels 48000
    let observed, levels = Metering.observed port
    same (Ok()) (observed.Start source)

    let feed frames =
        let block = Array.create (frames * channels) 9.0f
        kept.Value.Value.Fill(Span<float32> block) |> ignore

    feed, levels

/// <summary>
/// Fails the test when a level is further than a thousandth of a decibel from the closed form.
/// </summary>
/// <param name="expected">The level by the closed form.</param>
/// <param name="actual">The level read.</param>
let private near expected actual =
    let value = float actual

    if not (abs (value - expected) < 0.001) then
        Assert.Fail $"expected {expected} dB but got {value} dB"

/// <summary>
/// The decibels of a magnitude, the closed form.
/// </summary>
/// <param name="magnitude">The magnitude.</param>
/// <returns>Twenty times its decimal logarithm.</returns>
let private decibels magnitude = 20.0 * Math.Log10 magnitude

/// <summary>
/// A sine of a thousand hertz at 48000 hertz: forty-eight samples to a period, so a cell holds ten periods.
/// </summary>
/// <param name="amplitude">The amplitude.</param>
/// <param name="frame">The frame.</param>
/// <returns>The sample.</returns>
let private sine amplitude frame =
    float32 (amplitude * Math.Sin(2.0 * Math.PI * float (frame % 48) / 48.0))

/// <summary>
/// The floor of every channel, at the frame stated.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="frame">The frame.</param>
/// <returns>The levels.</returns>
let private silentAt channels frame =
    { ChannelLevels =
        List.replicate
            channels
            { PeakLevel = OutputLevels.floorLevel
              RmsLevel = OutputLevels.floorLevel }
      EndFrame = frame * 1L<sample> }

/// <summary>
/// The floor is minus one hundred and twenty decibels.
/// </summary>
[<Fact>]
let ``the floor is minus one hundred and twenty decibels`` () =
    same -120.0<dB> OutputLevels.floorLevel

/// <summary>
/// A sine reads its peak and its root mean square on each of one, two and six channels.
/// </summary>
[<Fact>]
let ``a sine reads its peak and its root mean square on each of one, two and six channels`` () =
    for channels in [ 1; 2; 6 ] do
        let amplitude channel = 0.5 / float (channel + 1)
        let feed, levels = fed channels (sourceOf channels (fun frame channel -> sine (amplitude channel) frame))

        for _ in 1..20 do
            feed 512

        let read = levels ()
        same 10080L (int64 read.EndFrame)
        same channels read.ChannelLevels.Length

        read.ChannelLevels
        |> List.iteri (fun channel level ->
            near (decibels (amplitude channel)) level.PeakLevel
            near (decibels (amplitude channel / Math.Sqrt 2.0)) level.RmsLevel)

/// <summary>
/// A sine of amplitude one half reads minus 6.02 and minus 9.03 decibels.
/// </summary>
[<Fact>]
let ``a sine of amplitude one half reads minus 6.02 and minus 9.03 decibels`` () =
    let feed, levels = fed 1 (sourceOf 1 (fun frame _ -> sine 0.5 frame))
    feed 4800
    let level = levels().ChannelLevels[0]
    near -6.0206 level.PeakLevel
    near -9.0309 level.RmsLevel

/// <summary>
/// Silence reads the floor on every channel.
/// </summary>
[<Fact>]
let ``silence reads the floor on every channel`` () =
    let feed, levels = fed 2 (sourceOf 2 (fun _ _ -> 0.0f))
    feed 4800
    same (silentAt 2 4800L) (levels ())

/// <summary>
/// Before the first ten milliseconds every channel reads the floor at frame zero.
/// </summary>
[<Fact>]
let ``before the first ten milliseconds every channel reads the floor at frame zero`` () =
    let feed, levels = fed 2 (sourceOf 2 (fun _ _ -> 0.5f))
    same (silentAt 2 0L) (levels ())
    feed 479
    same (silentAt 2 0L) (levels ())

/// <summary>
/// A cell is read when its last frame has been handed over, and not one frame before.
/// </summary>
[<Fact>]
let ``a cell is read when its last frame has been handed over, and not one frame before`` () =
    for blocks, frame in [ [ 480 ], 480L; [ 481 ], 480L; [ 479; 1 ], 480L; [ 300; 300 ], 480L; [ 960 ], 960L; [ 0; 480; 0 ], 480L ] do
        let feed, levels = fed 1 (sourceOf 1 (fun _ _ -> 0.5f))
        List.iter feed blocks
        let read = levels ()
        same frame (int64 read.EndFrame)
        near (decibels 0.5) read.ChannelLevels[0].PeakLevel
        near (decibels 0.5) read.ChannelLevels[0].RmsLevel

/// <summary>
/// One sample of magnitude one is seen for fifty milliseconds and is then gone.
/// </summary>
[<Fact>]
let ``one sample of magnitude one is seen for fifty milliseconds and is then gone`` () =
    let feed, levels = fed 1 (sourceOf 1 (fun frame _ -> if frame = 100 then -1.0f else 0.0f))
    feed 480
    near 0.0 (levels().ChannelLevels[0].PeakLevel)
    near (10.0 * Math.Log10(1.0 / 480.0)) (levels().ChannelLevels[0].RmsLevel)
    feed 1920
    near 0.0 (levels().ChannelLevels[0].PeakLevel)
    near (10.0 * Math.Log10(1.0 / 2400.0)) (levels().ChannelLevels[0].RmsLevel)
    feed 480
    same (silentAt 1 2880L) (levels ())

/// <summary>
/// The window holds the last five cells of a long stream.
/// </summary>
[<Fact>]
let ``the window holds the last five cells of a long stream`` () =
    let feed, levels = fed 1 (sourceOf 1 (fun frame _ -> if frame < 48000 then 1.0f else 0.25f))

    for _ in 1..100 do
        feed 512

    let read = levels ()
    same 50880L (int64 read.EndFrame)
    near (decibels 0.25) read.ChannelLevels[0].PeakLevel
    near (decibels 0.25) read.ChannelLevels[0].RmsLevel

/// <summary>
/// A sample above one reads a positive level.
/// </summary>
[<Fact>]
let ``a sample above one reads a positive level`` () =
    let feed, levels = fed 1 (sourceOf 1 (fun _ _ -> -2.0f))
    feed 480
    near (decibels 2.0) (levels().ChannelLevels[0].PeakLevel)

/// <summary>
/// A sample below the floor reads exactly the floor.
/// </summary>
[<Fact>]
let ``a sample below the floor reads exactly the floor`` () =
    let feed, levels = fed 1 (sourceOf 1 (fun _ _ -> 1.0e-7f))
    feed 480
    same (silentAt 1 480L) (levels ())

/// <summary>
/// A sample that is not a finite number reads positive infinity on its channel alone.
/// </summary>
[<Fact>]
let ``a sample that is not a finite number reads positive infinity on its channel alone`` () =
    for bad in [ Single.NaN; Single.PositiveInfinity; Single.NegativeInfinity ] do
        let feed, levels = fed 2 (sourceOf 2 (fun frame channel -> if channel = 1 && frame = 7 then bad else 0.5f))
        feed 480
        let read = levels().ChannelLevels
        near (decibels 0.5) read[0].PeakLevel
        near (decibels 0.5) read[0].RmsLevel
        same Double.PositiveInfinity (float read[1].PeakLevel)
        same Double.PositiveInfinity (float read[1].RmsLevel)

/// <summary>
/// The frames a short fill leaves are silence, whatever the span held.
/// </summary>
[<Fact>]
let ``the frames a short fill leaves are silence, whatever the span held`` () =
    let short =
        { new IFrameSource with
            /// <summary>Fills half the span.</summary>
            /// <param name="target">The span.</param>
            /// <returns>Half the frames.</returns>
            member _.Fill target =
                target.Slice(0, target.Length / 2).Fill 0.5f
                target.Length / 2 }

    let port, kept, _ = held 1 48000
    let observed, levels = Metering.observed port
    same (Ok()) (observed.Start short)
    let block = Array.create 480 9.0f
    same 240 (kept.Value.Value.Fill(Span<float32> block))
    near (decibels 0.5) (levels().ChannelLevels[0].PeakLevel)
    near (10.0 * Math.Log10(0.25 / 2.0)) (levels().ChannelLevels[0].RmsLevel)

/// <summary>
/// A device that is not started reads the floor, before the start, after the stop and while it is interrupted or gone.
/// </summary>
[<Fact>]
let ``a device that is not started reads the floor, before the start, after the stop and while it is interrupted or gone`` () =
    let port, kept, state = held 2 48000
    let observed, levels = Metering.observed port
    same (silentAt 2 0L) (levels ())
    same (Ok()) (observed.Start(sourceOf 2 (fun _ _ -> 0.5f)))
    kept.Value.Value.Fill(Span<float32>(Array.zeroCreate 960)) |> ignore
    near (decibels 0.5) (levels().ChannelLevels[0].PeakLevel)

    for silent in [ Stopped; Gone; Interrupted; WaitingForGesture; Faulted("Exception", "broken") ] do
        state.Value <- silent
        same (silentAt 2 480L) (levels ())

    state.Value <- Started
    near (decibels 0.5) (levels().ChannelLevels[0].PeakLevel)
    same (Ok()) (observed.Stop())
    same (silentAt 2 480L) (levels ())

/// <summary>
/// The observed port answers as the port behind it.
/// </summary>
[<Fact>]
let ``the observed port answers as the port behind it`` () =
    let port, _, state = held 2 48000
    let observed, _ = Metering.observed port
    same port.Granted observed.Granted
    same port.Offered observed.Offered
    same (observed.State()) state.Value
    same LatencyNotReported (observed.Latency())
    same [] (observed.TakeEvents())

/// <summary>
/// The bytes a device is handed are the same with and without the observer, whole and short fills alike.
/// </summary>
[<Fact>]
let ``the bytes a device is handed are the same with and without the observer, whole and short fills alike`` () =
    let source () =
        let calls = ref 0
        let whole = sourceOf 2 (fun frame channel -> sine (0.7 / float (channel + 1)) frame)

        { new IFrameSource with
            /// <summary>Gives all, half or none of the frames lent, in turn.</summary>
            /// <param name="target">The span.</param>
            /// <returns>The frames.</returns>
            member _.Fill target =
                calls.Value <- calls.Value + 1

                match calls.Value % 3 with
                | 0 -> 0
                | 1 -> whole.Fill target
                | _ -> whole.Fill(target.Slice(0, target.Length / 4 * 2)) }

    let heard observe =
        let request = requestOf FloatingPoint32 2 DitherNone

        match SimulatedDevice.create (scriptOf [ 512; 0; 100; 481; 512; 7 ]) request with
        | Error fault -> failwith (DeviceFault.describe fault)
        | Ok simulation ->
            let device =
                match observe with
                | true -> fst (Metering.observed simulation.Device)
                | false -> simulation.Device

            same (Ok()) (device.Start(source ()))
            same (Ok()) (device.Stop())
            simulation.Heard()

    let plain = heard false
    let observed = heard true
    same plain.HeardBytes observed.HeardBytes
    same plain.FramesProvided observed.FramesProvided

/// <summary>
/// A reader on another thread sees only values the source can produce while a long play goes on.
/// </summary>
[<Fact>]
let ``a reader on another thread sees only values the source can produce while a long play goes on`` () =
    let script =
        { scriptOf (List.replicate 4000 512) with
            Driving = OnOwnThread }

    let request = requestOf FloatingPoint32 2 DitherNone

    match SimulatedDevice.create script request with
    | Error fault -> failwith (DeviceFault.describe fault)
    | Ok simulation ->
        let observed, levels = Metering.observed simulation.Device

        let amplitude frame = if frame / 480 % 7 = 0 then 0.5f else 0.25f
        let source = sourceOf 2 (fun frame channel -> if channel = 0 then amplitude frame else amplitude frame / 2.0f)
        same (Ok()) (observed.Start source)

        let allowed = [ decibels 0.5; decibels 0.25 ]
        let rec check seen readings =
            match readings with
            | 0 -> seen
            | _ ->
                let read = levels ()

                match read.EndFrame with
                | 0L<sample> -> check seen (readings - 1)
                | _ ->
                    let first = read.ChannelLevels[0]
                    let second = read.ChannelLevels[1]

                    if not (allowed |> List.exists (fun value -> abs (float first.PeakLevel - value) < 0.001)) then
                        Assert.Fail $"a peak of {float first.PeakLevel} dB cannot come from the source"

                    if not (abs (float first.PeakLevel - float second.PeakLevel - decibels 2.0) < 0.001) then
                        Assert.Fail $"the peaks of one reading disagree: {float first.PeakLevel} and {float second.PeakLevel}"

                    if not (abs (float first.RmsLevel - float second.RmsLevel - decibels 2.0) < 0.001) then
                        Assert.Fail $"the means of one reading disagree: {float first.RmsLevel} and {float second.RmsLevel}"

                    if float first.RmsLevel < decibels 0.25 - 0.001 || float first.RmsLevel > decibels 0.5 + 0.001 then
                        Assert.Fail $"a root mean square of {float first.RmsLevel} dB cannot come from the source"

                    check (seen + 1) (readings - 1)

        Assert.True(check 0 200000 > 0, "no reading met a sample")
        same (Ok()) (observed.Stop())

/// <summary>
/// The device's thread allocates nothing in a fill the observer watches.
/// </summary>
[<Fact>]
let ``the device's thread allocates nothing in a fill the observer watches`` () =
    let port, kept, _ = held 6 48000
    let observed, _ = Metering.observed port
    same (Ok()) (observed.Start(sourceOf 6 (fun _ _ -> 0.5f)))
    let source = kept.Value.Value
    let block = Array.zeroCreate<float32> (6 * 1024)

    let pass () =
        for size in 0..1024 do
            source.Fill(Span<float32>(block, 0, size * 6)) |> ignore

    same 0L (bytesOf pass)
