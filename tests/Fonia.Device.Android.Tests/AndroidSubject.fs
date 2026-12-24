module Fonia.Device.Android.Tests.AndroidSubject

open System.Threading
open Fonia.Device
open Fonia.Output
open Fonia.Device.Contract
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// The parts of a plan that settle a run.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <returns>The offer, the blocks, the presence, the acceptance and the admission.</returns>
let private parts plan =
    match plan with
    | { Offer = offer; Blocks = blocks; Presence = presence; Acceptance = acceptance; Admission = admission } ->
        offer, blocks, presence, acceptance, admission

/// <summary>
/// The frames a plan's reported latency gives for one part, or the fallback when the system says nothing of it.
/// </summary>
/// <param name="fallback">The frames when the plan reports nothing of the part.</param>
/// <param name="covers">The part.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The frames.</returns>
let private framesOf fallback covers reports =
    reports
    |> Option.bind (fun latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = covers, figure.Amount with
            | true, InFrames frames -> Some frames
            | true, InSeconds _
            | false, _ -> None))
    |> Option.defaultValue fallback

/// <summary>
/// What the fake system reports of a stream for a request, a burst and the latency a plan reports: the burst and the buffer are the figures the plan gives when it gives any.
/// </summary>
/// <param name="offer">What the system is taken to offer.</param>
/// <param name="request">What the caller asks for.</param>
/// <param name="burst">The frames of one burst.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The facts the fake reports.</returns>
let private factsOf offer request burst reports =
    {
        StreamRate = offer.NaturalRate
        StreamChannels = (Request.grant request offer).GrantedChannels
        StreamEncoding = Some FloatingPoint32
        FramesPerBurst = framesOf burst Covers.Device reports
        BufferSize = framesOf (2 * burst) Covers.Buffer reports
        BufferCapacity = 8 * burst
        StreamPerformance = PerformanceNone
        StreamSharing = Shared
    }

/// <summary>
/// The calls of a fake that fail for a plan: the format it refuses, the library it lacks and the start it refuses because it is gone.
/// </summary>
/// <param name="acceptance">Whether the system takes the granted format.</param>
/// <param name="admission">What the system does when the device is opened and started.</param>
/// <param name="presence">Whether, and when, the device goes away.</param>
/// <returns>The names of the failing calls, each with what it comes to.</returns>
let private failingOf acceptance admission presence =
    let format =
        match acceptance with
        | AcceptsFormat -> []
        | RefusesFormat -> [ "open", Returned InvalidFormat ]

    let absent =
        match admission with
        | InterfaceAbsent name -> [ "open", LibraryAbsent name ]
        | RefusesStart status -> [ "start", Returned(Status.ofCode status.Code) ]
        | Admitted
        | AdmittedAfterGesture -> []

    let gone =
        match presence with
        | GoneBeforeStart -> [ "start", Returned Disconnected ]
        | Stays
        | GoneAfter _ -> []

    format @ absent @ gone

/// <summary>
/// How the fake answers a write for a plan: every write takes all it is offered, or the writes from an index onwards answer a disconnect.
/// </summary>
/// <param name="presence">Whether, and when, the device goes away.</param>
/// <returns>The reply of a write for its index and the frames offered.</returns>
let private replyOf presence =
    match presence with
    | GoneAfter n ->
        fun index frames ->
            match index >= n with
            | true -> -899
            | false -> frames
    | Stays
    | GoneBeforeStart -> fun _ frames -> frames

/// <summary>
/// The frames a system takes for each start before it holds the stream back: one burst for each block of the plan that is not empty.
/// </summary>
/// <param name="blocks">The plan's blocks.</param>
/// <param name="burst">The frames of one burst.</param>
/// <returns>The frames.</returns>
let private allowanceOf blocks burst =
    (blocks |> List.filter (fun frames -> frames <> 0) |> List.length) * burst

/// <summary>
/// Makes the fake for a plan and a burst, with any further failing calls in front.
/// </summary>
/// <param name="names">The calls the route makes to open, start, stop and close a stream.</param>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What the caller asks for.</param>
/// <param name="burst">The frames of one burst.</param>
/// <param name="extraFailing">The failing calls added before those the plan gives.</param>
/// <returns>The fake, which takes nothing until a start allows it one burst for each block of the plan that is not empty.</returns>
let private fakeOver names plan request burst extraFailing =
    let offer, blocks, presence, acceptance, admission = parts plan
    let facts = factsOf offer request burst plan.Reports
    let failing = extraFailing @ failingOf acceptance admission presence
    makeNamed names facts failing (replyOf presence) (16 * allowanceOf blocks burst + burst) 0

/// <summary>
/// The port of an opened stream, read through its record fields so that its type is settled.
/// </summary>
/// <param name="opened">The opened stream.</param>
/// <returns>The port.</returns>
let private openedDevice opened =
    match opened with
    | { Device = device; Reading = _ } -> device

/// <summary>
/// Wraps an opened stream in a rig: the start waits until the writing thread has filled at least once, until a throwing source is faulted, and until a device that goes away is gone.
/// </summary>
/// <param name="presence">Whether, and when, the device goes away.</param>
/// <param name="allowance">The frames the system takes at each start.</param>
/// <param name="fake">The fake the stream was opened over.</param>
/// <param name="opened">The opened stream.</param>
/// <returns>The rig over the wrapped port.</returns>
let private rigOf presence allowance fake opened =
    let device = openedDevice opened

    let heard =
        match fake with
        | { Calls = _; Heard = heard } -> heard

    let wrapper =
        { new IDevice with
            /// <summary>The opened stream's offer.</summary>
            member _.Offered = device.Offered
            /// <summary>The opened stream's grant.</summary>
            member _.Granted = device.Granted
            /// <summary>The state of the opened stream.</summary>
            /// <returns>The state.</returns>
            member _.State() = device.State()
            /// <summary>Starts the stream and waits for the first fill, a fault or the loss of the device as the plan says.</summary>
            /// <param name="source">Where the frames come from.</param>
            /// <returns>Unit, or the fault the opened stream gives.</returns>
            member _.Start source =
                let filled = new ManualResetEventSlim(false)
                let completed = ref false

                let guarded =
                    { new IFrameSource with
                        /// <summary>Fills from the source, marks the fill done and says when the fill completed normally.</summary>
                        /// <param name="target">The span lent.</param>
                        /// <returns>The frames given.</returns>
                        member _.Fill target =
                            try
                                let given = source.Fill target
                                completed.Value <- true
                                given
                            finally
                                filled.Set() }

                fake.Allow allowance
                let answer = device.Start guarded

                match answer with
                | Ok() ->
                    match filled.Wait 1000 with
                    | false -> ()
                    | true ->
                        match completed.Value with
                        | true -> ()
                        | false -> SpinWait.SpinUntil((fun () -> device.State() <> Started), 1000) |> ignore

                    match presence with
                    | GoneAfter _ -> SpinWait.SpinUntil((fun () -> device.State() <> Started), 5000) |> ignore
                    | Stays
                    | GoneBeforeStart -> ()
                | Error _ -> ()

                answer
            /// <summary>Stops the opened stream.</summary>
            /// <returns>Unit, or the fault.</returns>
            member _.Stop() = device.Stop()
            /// <summary>Takes the opened stream's events, oldest first.</summary>
            /// <returns>The events.</returns>
            member _.TakeEvents() = device.TakeEvents()
            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = device.Ahead()
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency frames = device.Urgency frames
            /// <summary>The opened stream's latency.</summary>
            /// <returns>The answer.</returns>
            member _.Latency() = device.Latency() }

    {
        Device = wrapper
        Heard = heard
        Callback = None
        Late = ignore
        Happen = ignore
    }

/// <summary>
/// Opens a stream through AAudio over one fake made from the plan.
/// </summary>
/// <param name="names">The calls the route makes to open, start, stop and close a stream.</param>
/// <param name="burst">The frames of one burst.</param>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What the caller asks for.</param>
/// <returns>The rig, or the fault the port gives.</returns>
let private single names burst plan request =
    let offer, blocks, presence, _, _ = parts plan
    let fake = fakeOver names plan request burst []

    match AaudioDevice.openWith fake.Calls request with
    | Error fault -> Error(AaudioDevice.faultOfOpening offer request fault)
    | Ok opened -> Ok(rigOf presence (allowanceOf blocks burst) fake opened)

/// <summary>
/// Opens a stream through the selector over two fakes made from the plan, choosing the fake the route that opened used.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What the caller asks for.</param>
/// <returns>The rig, or the fault the port gives.</returns>
let private choose plan request =
    let offer, blocks, presence, _, _ = parts plan
    let first = fakeOver aaudioNames plan request 480 []
    let second = fakeOver trackNames plan request 960 []

    match Selection.openWith (AaudioDevice.openWith first.Calls) (AaudioDevice.openWith second.Calls) request with
    | Error unplayable -> Error(Selection.faultOf offer request unplayable)
    | Ok chosen ->
        match chosen.Route with
        | AaudioRoute -> Ok(rigOf presence (allowanceOf blocks 480) first chosen.Stream)
        | TrackRoute -> Ok(rigOf presence (allowanceOf blocks 960) second chosen.Stream)

/// <summary>
/// Opens a stream through the selector over a fake of AAudio whose open always fails and the track fake the plan gives.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What the caller asks for.</param>
/// <returns>The rig, or the fault the port gives.</returns>
let private fallBack plan request =
    let offer, blocks, presence, acceptance, _ = parts plan

    let audioOutcome =
        match acceptance with
        | RefusesFormat -> Returned InvalidFormat
        | AcceptsFormat -> Returned NoService

    let first = fakeOver aaudioNames plan request 480 [ "open", audioOutcome ]
    let second = fakeOver trackNames plan request 960 []

    match Selection.openWith (AaudioDevice.openWith first.Calls) (AaudioDevice.openWith second.Calls) request with
    | Error unplayable -> Error(Selection.faultOf offer request unplayable)
    | Ok chosen ->
        match chosen.Route with
        | AaudioRoute -> Ok(rigOf presence (allowanceOf blocks 480) first chosen.Stream)
        | TrackRoute -> Ok(rigOf presence (allowanceOf blocks 960) second chosen.Stream)

/// <summary>
/// A subject over the fake system: it declares float32, its burst and its shapes, refuses a negative block before anything else, and opens through the function given.
/// </summary>
/// <param name="name">The subject's name.</param>
/// <param name="burst">The frames of one burst.</param>
/// <param name="shapes">The shapes the subject declares.</param>
/// <param name="opening">Opens the stream for the plan and the request, or says why it cannot.</param>
/// <returns>The subject.</returns>
let private subjectOver name burst shapes opening =
    {
        Name = name
        Period = burst
        Encodings = [ FloatingPoint32 ]
        Shapes = shapes
        Open =
            fun plan request ->
                let _, blocks, _, _, _ = parts plan

                match List.tryFind (fun frames -> frames < 0) blocks with
                | Some frames -> Error(BlockLengthNegative frames)
                | None -> opening plan request
    }

let private refusal = RefusesStartWith { Call = "AAudioStream_requestStart"; Code = -889 }

let private trackRefusal = RefusesStartWith { Call = "AudioTrack.play"; Code = -889 }

let aaudio =
    subjectOver
        "the AAudio backend over its fake seam"
        480
        [ OwnPeriod 480; OffersWhatItOpens; refusal; AbsentWithout "libaaudio.so"; ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInFrames Covers.Device ]; StopsFaultingSource ]
        (single aaudioNames 480)

let track =
    subjectOver
        "the AudioTrack backend over its fake seam"
        960
        [ OwnPeriod 960; OffersWhatItOpens; trackRefusal; ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInFrames Covers.Device ]; StopsFaultingSource ]
        (single trackNames 960)

let selector =
    subjectOver
        "the AAudio and AudioTrack selector over its fake seams"
        480
        [ OwnPeriod 480; OffersWhatItOpens; refusal; ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInFrames Covers.Device ]; StopsFaultingSource ]
        choose

let fallback =
    subjectOver
        "the AudioTrack fallback over its fake seams"
        960
        [ OwnPeriod 960; OffersWhatItOpens; trackRefusal; ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInFrames Covers.Device ]; StopsFaultingSource ]
        fallBack
