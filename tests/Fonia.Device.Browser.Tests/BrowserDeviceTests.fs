module Fonia.Device.Browser.Tests.BrowserDeviceTests

open System
open System.Threading.Tasks
open Xunit
open Fonia.Device
open Fonia.Device.Browser
open Fonia.Output
open Fonia.Device.Browser.Tests.FakePage
open Fonia.Device.Browser.Tests.PumpTests
open Fonia.Device.Browser.Tests.ProtocolTests

let settings = { RingFrames = 1000; ChunkFrames = 300 }

/// <summary>
/// Opens a device on a fake page.
/// </summary>
/// <param name="script">The page's script.</param>
/// <param name="request">The request.</param>
/// <returns>The opened device and what the page recorded.</returns>
let openedOn script request =
    let page, calls = pageOf script
    let result = (BrowserDevice.openWith page settings request).GetAwaiter().GetResult()

    match result with
    | Ok opened -> opened, calls
    | Error fault -> failwith $"the device was refused with %A{fault}"

/// <summary>
/// Opens a device on a fake page that is to refuse.
/// </summary>
/// <param name="script">The page's script.</param>
/// <returns>The refusal, without the device, and what the page recorded.</returns>
let refusedOn script =
    let page, calls = pageOf script
    (BrowserDevice.openWith page settings (Request.automatic 1UL)).GetAwaiter().GetResult() |> Result.map ignore, calls

let silent =
    { new IFrameSource with
        /// <summary>Fills the span with silence.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The samples, which are the whole span.</returns>
        member _.Fill target =
            target.Clear()
            target.Length }

/// <summary>
/// A source whose frames are numbered, every channel of a frame holding the frame's number.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The source.</returns>
let countedSource channels =
    let counter = ref 0
    { new IFrameSource with
        /// <summary>Fills the span with the next numbered frames.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames written.</returns>
        member _.Fill target =
            let frames = target.Length / channels

            for frame in 0 .. frames - 1 do
                for channel in 0 .. channels - 1 do
                    target[frame * channels + channel] <- float32 (counter.Value + frame)

            counter.Value <- counter.Value + frames
            frames }

/// <summary>
/// The device offers the context's rate only, its channels and float32, and grants the automatic request those.
/// </summary>
[<Fact>]
let ``the device offers the context's rate only, its channels and float32, and grants the automatic request those`` () =
    let opened, _ = openedOn running (Request.automatic 1UL)
    same (OnlyRate 48000) opened.Device.Offered.RatesOffered
    same 48000 opened.Device.Offered.NaturalRate
    same 2 opened.Device.Offered.ChannelsOffered
    same [ FloatingPoint32 ] opened.Device.Offered.EncodingsOffered
    same (48000, 2, FloatingPoint32) (opened.Device.Granted.GrantedRate, opened.Device.Granted.GrantedChannels, opened.Device.Granted.GrantedEncoding)

/// <summary>
/// A rate the context does not have is refused in the grant with its reason and never converted.
/// </summary>
[<Fact>]
let ``a rate the context does not have is refused in the grant with its reason and never converted`` () =
    let opened, _ = openedOn running { Request.automatic 1UL with AskedRate = RateOf 192000 }
    same 48000 opened.Device.Granted.GrantedRate
    same (Some(RateNotOffered 192000)) opened.Device.Granted.RateDifference

/// <summary>
/// A page that is isolated gets the shared ring and one that is not gets messages.
/// </summary>
[<Fact>]
let ``a page that is isolated gets the shared ring and one that is not gets messages`` () =
    let shared, callsA = openedOn running (Request.automatic 1UL)
    same SharedRing shared.Delivery
    same [ SharedRing ] callsA.Attached.Value
    let messages, callsB = openedOn { running with ScriptIsolated = false } (Request.automatic 1UL)
    same Messages messages.Delivery
    same [ Messages ] callsB.Attached.Value
    same None messages.SharedRefusal

/// <summary>
/// An isolated page whose shared ring is refused falls back to messages and says why.
/// </summary>
[<Fact>]
let ``an isolated page whose shared ring is refused falls back to messages and says why`` () =
    let fault = ModuleRefused "no shared buffer"
    let opened, calls = openedOn { running with ScriptSharedFault = Some fault } (Request.automatic 1UL)
    same Messages opened.Delivery
    same (Some fault) opened.SharedRefusal
    same [ SharedRing; Messages ] calls.Attached.Value

/// <summary>
/// A worklet the page refuses, a context it refuses and settings that are wrong are typed refusals that leave no context open.
/// </summary>
[<Fact>]
let ``a worklet the page refuses, a context it refuses and settings that are wrong are typed refusals that leave no context open`` () =
    let fault = WorkletNotAvailable
    let result, calls = refusedOn { running with ScriptAttachFault = Some fault }
    same (Error(PageFailed fault)) result
    same 1 calls.ContextsClosed.Value
    let result, calls = refusedOn { running with ScriptCreateFault = Some AudioNotAvailable }
    same (Error(PageFailed AudioNotAvailable)) result
    same 0 calls.ContextsClosed.Value
    let page, _ = pageOf running
    let chunk = (BrowserDevice.openWith page { settings with ChunkFrames = 0 } (Request.automatic 1UL)).GetAwaiter().GetResult() |> Result.map ignore
    same (Error(ChunkNotPositive 0)) chunk
    let ring = (BrowserDevice.openWith page { settings with RingFrames = 0 } (Request.automatic 1UL)).GetAwaiter().GetResult() |> Result.map ignore
    same (Error(SettingsRefused(FramesNotPositive 0))) ring

/// <summary>
/// A suspended context is the port's state of waiting for a gesture: start is accepted, the source is not called, nothing is written, the latency is not yet known, and the gesture lets the ring fill before the sound runs.
/// </summary>
[<Fact>]
let ``a suspended context is the state of waiting for a gesture and the gesture gives the sound its first frame`` () =
    let script = startingIn { running with ScriptResumeTo = ref Suspended } Suspended
    let opened, calls = openedOn script (Request.automatic 1UL)
    let asked = ref 0

    let counting =
        { new IFrameSource with
            /// <summary>Counts the calls and fills the span with silence.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The samples.</returns>
            member _.Fill target =
                asked.Value <- asked.Value + 1
                target.Clear()
                target.Length }

    same (Ok()) (opened.Device.Start counting)
    same WaitingForGesture (opened.Device.State())
    same LatencyNotYetKnown (opened.Device.Latency())
    same 0 (opened.Tick())
    same 0 asked.Value
    same [] (opened.Device.TakeEvents())
    same (Error AlreadyStarted) (opened.Device.Start counting)
    same true (calls.Resumed.Value >= 1)
    script.ScriptResumeTo.Value <- Running
    opened.Resume().GetAwaiter().GetResult() |> ignore
    same Started (opened.Device.State())
    same [ GestureGiven ] (opened.Device.TakeEvents())
    same true (asked.Value > 0)
    same [] (opened.Device.TakeEvents())

/// <summary>
/// The gesture fills the ring before the browser is asked to run the context.
/// </summary>
[<Fact>]
let ``the gesture primes the ring with the whole ring's frames before the context runs`` () =
    let script = startingIn running Suspended
    let opened, calls = openedOn script (Request.automatic 1UL)
    same (Ok()) (opened.Device.Start(countedSource 2))
    let model = calls.Made.Value.Value
    opened.Resume().GetAwaiter().GetResult() |> ignore
    same 1000 (Protocol.fill model.Ring model.Write.Value model.Read.Value)
    same [ for frame in 0 .. 127 do for _ in 0 .. 1 -> float32 frame ] (drain 1 model 128 |> List.ofArray)

/// <summary>
/// The frames the worklet drains are the frames the source gave, in order, and nothing is counted while the ring holds them.
/// </summary>
[<Fact>]
let ``the frames the worklet drains are the frames the source gave, in order, and nothing is counted while the ring holds them`` () =
    let opened, calls = openedOn running (Request.automatic 1UL)
    same (Ok()) (opened.Device.Start(countedSource 2))
    opened.Tick() |> ignore
    let model = calls.Made.Value.Value
    let first = drain 1 model 128 |> List.ofArray
    same [ for frame in 0 .. 127 do for _ in 0 .. 1 -> float32 frame ] first
    drain 1 model 128 |> ignore
    opened.Tick() |> ignore
    same 0 (opened.Underruns())
    same [] (opened.Device.TakeEvents())

/// <summary>
/// Starved quanta are a count from the start.
/// </summary>
[<Fact>]
let ``starved quanta become a count that starts at the start of the device`` () =
    let opened, calls = openedOn running (Request.automatic 1UL)
    let model = calls.Made.Value.Value
    drain 1 model 128 |> ignore
    same (Ok()) (opened.Device.Start(countedSource 2))
    drain 1 model 128 |> ignore
    drain 1 model 128 |> ignore
    same 2 (opened.Underruns())

/// <summary>
/// A closed context makes the device gone and says it was removed, once; start after that is refused.
/// </summary>
[<Fact>]
let ``a closed context makes the device gone and removed, once, and start after that is refused`` () =
    let script = startingIn running Running
    let opened, _ = openedOn script (Request.automatic 1UL)
    same (Ok()) (opened.Device.Start silent)
    script.ScriptState.Value <- Closed
    same 0 (opened.Tick())
    same [ DeviceRemoved ] (opened.Device.TakeEvents())
    same Gone (opened.Device.State())
    same (Error DeviceGone) (opened.Device.Start silent)
    same (Error DeviceGone) (opened.Device.Stop())
    same [] (opened.Device.TakeEvents())

/// <summary>
/// A context the system holds is the port's interruption, and gives the device back.
/// </summary>
[<Fact>]
let ``a context the system holds is an interruption that begins and ends`` () =
    let script = startingIn running Running
    let opened, _ = openedOn script (Request.automatic 1UL)
    same (Ok()) (opened.Device.Start silent)
    script.ScriptState.Value <- Held
    same Interrupted (opened.Device.State())
    same (Error AlreadyStarted) (opened.Device.Start silent)
    script.ScriptState.Value <- Running
    same Started (opened.Device.State())
    same [ InterruptionBegan; InterruptionEnded ] (opened.Device.TakeEvents())

/// <summary>
/// Starting twice, stopping an idle device and stopping a started one are as the port says.
/// </summary>
[<Fact>]
let ``starting twice, stopping an idle device and stopping a started one are as the port says`` () =
    let opened, _ = openedOn running (Request.automatic 1UL)
    same (Error NotStarted) (opened.Device.Stop())
    same Stopped (opened.Device.State())
    same (Ok()) (opened.Device.Start silent)
    same (Error AlreadyStarted) (opened.Device.Start silent)
    same (Ok()) (opened.Device.Stop())
    same Stopped (opened.Device.State())
    same 0 (opened.Tick())
    same (Ok()) (opened.Device.Start silent)

/// <summary>
/// Close releases the ring and closes the context once however often it is called.
/// </summary>
[<Fact>]
let ``close releases the ring and closes the context once however often it is called`` () =
    let opened, calls = openedOn running (Request.automatic 1UL)
    opened.Close().GetAwaiter().GetResult()
    opened.Close().GetAwaiter().GetResult()
    same (1, 1) (calls.SinksReleased.Value, calls.ContextsClosed.Value)
    same Gone (opened.Device.State())

/// <summary>
/// A worklet that reports an error is a faulted device, once, with the event.
/// </summary>
[<Fact>]
let ``a worklet that reports an error is a fault of the device and an event, once`` () =
    let opened, calls = openedOn running (Request.automatic 1UL)
    same (Ok()) (opened.Device.Start silent)
    calls.Made.Value.Value.Broken.Value <- true
    same 0 (opened.Tick())
    same (Faulted("WorkletError", "the worklet reported an error")) (opened.Device.State())
    same [ CallbackFaulted("WorkletError", "the worklet reported an error") ] (opened.Device.TakeEvents())
    same (Error(DeviceFaulted("WorkletError", "the worklet reported an error"))) (opened.Device.Start silent)
    opened.Tick() |> ignore
    same [] (opened.Device.TakeEvents())

/// <summary>
/// A source that throws is a fault of the device, once; the source is not called again and nothing is written.
/// </summary>
[<Fact>]
let ``a source that throws is a fault of the device and an event, once, and is not called again`` () =
    let opened, _ = openedOn running (Request.automatic 1UL)
    let asked = ref 0

    let throwing =
        { new IFrameSource with
            /// <summary>Counts the call and throws.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Nothing: it throws.</returns>
            member _.Fill target =
                asked.Value <- asked.Value + 1
                invalidOp "the source of the test throws" }

    same (Ok()) (opened.Device.Start throwing)
    same 0 (opened.Tick())
    same (Faulted("InvalidOperationException", "the source of the test throws")) (opened.Device.State())
    same [ CallbackFaulted("InvalidOperationException", "the source of the test throws") ] (opened.Device.TakeEvents())
    opened.Tick() |> ignore
    same 1 asked.Value

/// <summary>
/// The latency is what the context reports: the figures that are positive.
/// </summary>
[<Fact>]
let ``the latency is the context's own figures, the ones that are positive, and nothing when it reports none`` () =
    let figuresOf script =
        let opened, _ = openedOn script (Request.automatic 1UL)

        match opened.Device.Latency() with
        | LatencyReported latency -> Some(Latency.figures latency)
        | LatencyNotReported
        | LatencyNotYetKnown -> None

    same (Some [ { Covers = Buffer; Amount = InSeconds 0.0058 }; { Covers = Device; Amount = InSeconds 0.016 } ]) (figuresOf running)
    same (Some [ { Covers = Buffer; Amount = InSeconds 0.0058 } ]) (figuresOf { running with ScriptOutputLatency = 0.0 })
    same None (figuresOf { running with ScriptOutputLatency = 0.0; ScriptBaseLatency = 0.0 })

/// <summary>
/// The figures two real browsers reported to the check page in the headless runs of P13.B2e are told in seconds, each under its cover: Chrome a base latency and an output latency, Firefox an output latency alone (its base latency is zero).
/// </summary>
[<Fact>]
let ``the figures the real Chrome and Firefox reported are told in seconds under the buffer and the device`` () =
    let figuresOf script =
        let opened, _ = openedOn script (Request.automatic 1UL)

        match opened.Device.Latency() with
        | LatencyReported latency -> Some(Latency.figures latency)
        | LatencyNotReported
        | LatencyNotYetKnown -> None

    same (Some [ { Covers = Buffer; Amount = InSeconds 0.0058125 }; { Covers = Device; Amount = InSeconds 0.016 } ]) (figuresOf { running with ScriptBaseLatency = 0.0058125; ScriptOutputLatency = 0.016 })
    same (Some [ { Covers = Device; Amount = InSeconds 0.008916666 } ]) (figuresOf { running with ScriptBaseLatency = 0.0; ScriptOutputLatency = 0.008916666 })

/// <summary>
/// The block of a source that throws is silence: nothing of it reaches the ring, and the worklet plays nothing of it.
/// </summary>
[<Fact>]
let ``the block of a source that throws is silence and nothing reaches the ring`` () =
    let opened, calls = openedOn running (Request.automatic 1UL)
    let model = calls.Made.Value.Value

    let throwing =
        { new IFrameSource with
            /// <summary>Writes a loud block into the span lent and throws.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Nothing: it throws.</returns>
            member _.Fill target =
                target.Fill 1.0f
                invalidOp "the source of the test throws" }

    same (Ok()) (opened.Device.Start throwing)
    same 0 (opened.Tick())
    same 0 model.Write.Value
    same true (drain 1 model 128 |> Array.forall (fun sample -> sample = 0.0f))
    same 0 (opened.Tick())
    same 0 model.Write.Value
