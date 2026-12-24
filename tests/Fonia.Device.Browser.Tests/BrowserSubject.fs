module Fonia.Device.Browser.Tests.BrowserSubject

open System.Threading.Tasks
open Xunit.Sdk
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage

let private period = 16

let private settings = { RingFrames = 256; ChunkFrames = 8 * period }

/// <summary>
/// What the fake worklet and its ring hold for one opened device.
/// </summary>
[<NoEquality; NoComparison>]
type private Cells =
    {
        /// The frames the system asks for in the turn that is coming, which is the room the ring shows the pump.
        Pending: int ref
        /// The write index last published.
        Written: int ref
        /// What the worklet played, newest part first: the frames copied in and the silence that made up the block.
        Heard: float32[] list ref
    }

/// <summary>
/// The sink a worklet gives when the system asks for as many frames as the cells say: the ring's room is the frames pending, and what is copied in is what is heard.
/// </summary>
/// <param name="cells">What the worklet holds.</param>
/// <param name="ring">The ring's shape.</param>
/// <returns>The sink.</returns>
let private sinkOver cells ring =
    { ReadIndex = fun () -> Protocol.advance ring cells.Written.Value (ring.Frames + cells.Pending.Value)
      Underruns = fun () -> 0
      CopyIn = fun _ block offset count -> cells.Heard.Value <- Array.sub block offset count :: cells.Heard.Value
      Failed = fun () -> false
      Publish =
        fun next ->
            let given = Protocol.fill ring next cells.Written.Value
            cells.Heard.Value <- Array.zeroCreate ((cells.Pending.Value - given) * ring.Channels) :: cells.Heard.Value
            cells.Written.Value <- next
            cells.Pending.Value <- 0
      Release = fun () -> Task.CompletedTask }

/// <summary>
/// Fails the test because the plan asks the browser's system for something it does not have.
/// </summary>
/// <param name="what">What was asked.</param>
/// <returns>Nothing: it raises.</returns>
let private unavailable what =
    raise (XunitException $"the browser's system has no such thing as {what}: the subject declares no shape for it")

/// <summary>
/// The fault of the port that a refusal of the page stands for.
/// </summary>
/// <param name="offer">What the plan says the system offers.</param>
/// <param name="request">The request the device was opened with.</param>
/// <param name="fault">Why the backend refused to open.</param>
/// <returns>The fault of the port.</returns>
let private faultOfOpening offer request fault =
    match fault with
    | PageFailed(NodeRefused _) -> FormatRefused(Request.grant request offer)
    | PageFailed AudioNotAvailable -> SystemAbsent "AudioContext"
    | PageFailed WorkletNotAvailable -> SystemAbsent "AudioWorklet"
    | PageFailed(ContextRefused reason)
    | PageFailed(ModuleRefused reason)
    | PageFailed(PageRefused reason) -> unavailable $"a refusal of the page ({reason})"
    | PageFailed(ShapeRefused shape) -> unavailable $"a ring shape refused ({shape})"
    | SettingsRefused shape -> unavailable $"settings refused ({shape})"
    | ChunkNotPositive frames -> unavailable $"a chunk of {frames} frames"

/// <summary>
/// The blocks a plan makes the system ask for: those before the device goes away, when it does.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <returns>The blocks, in order.</returns>
let private blocksOf plan =
    match plan.Presence with
    | GoneAfter count -> List.truncate count plan.Blocks
    | Stays
    | GoneBeforeStart -> plan.Blocks

/// <summary>
/// The seconds a plan's reported latency gives for one part, or zero when the system says nothing of it.
/// </summary>
/// <param name="covers">The part.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The seconds.</returns>
let private secondsOf covers reports =
    match reports with
    | None -> 0.0
    | Some latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = covers, figure.Amount with
            | true, InSeconds seconds -> Some seconds
            | true, InFrames _
            | false, _ -> None)
        |> Option.defaultValue 0.0

/// <summary>
/// Opens the browser device over a fake page that behaves as the plan says, with a worklet that drains the blocks of the plan one by one.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <param name="request">The request for the format.</param>
/// <returns>The rig, or why the device is not opened.</returns>
/// <remarks>
/// A block of the plan is the room the ring shows for one tick of the pump: the pump asks the source for as many frames as there is room for, which is the very cut the contract's blocks stand for. Frames the source does not give are made up with silence, as the worklet does. A block of nothing is a tick that finds no room.
/// </remarks>
let private openOver plan request =
    match plan.Blocks |> List.tryFind (fun frames -> frames < 0), plan.Admission with
    | Some frames, _ -> Error(BlockLengthNegative frames)
    | None, RefusesStart _ -> unavailable "a refusal of the start with a status"
    | None, InterfaceAbsent name -> unavailable $"the absence of {name}"
    | None, (Admitted | AdmittedAfterGesture) ->
        let waiting =
            match plan.Admission with
            | AdmittedAfterGesture -> true
            | Admitted
            | RefusesStart _
            | InterfaceAbsent _ -> false

        let script =
            { startingIn running (if waiting then Suspended else Running) with
                ScriptResumeTo = ref (if waiting then Suspended else Running)
                ScriptAttachFault =
                    match plan.Acceptance with
                    | RefusesFormat -> Some(NodeRefused "the node refused the channel layout")
                    | AcceptsFormat -> None
                ScriptBaseLatency = secondsOf Covers.Buffer plan.Reports
                ScriptOutputLatency = secondsOf Covers.Device plan.Reports }

        let cells = { Pending = ref 0; Written = ref 0; Heard = ref [] }
        let page, _ = pageOf script

        let attach _ ring =
            match script.ScriptAttachFault with
            | Some fault -> Task.FromResult(Error fault)
            | None -> Task.FromResult(Ok(sinkOver cells ring))

        let over =
            { page with Create = fun () -> page.Create() |> Result.map (fun context -> { context with Attach = attach }) }

        match (BrowserDevice.openWith over settings request).GetAwaiter().GetResult() with
        | Error fault -> Error(faultOfOpening plan.Offer request fault)
        | Ok opened ->
            let channels = opened.Device.Granted.GrantedChannels
            let queue = ref []

            let settle () =
                match cells.Pending.Value with
                | 0 -> ()
                | frames ->
                    cells.Heard.Value <- Array.zeroCreate (frames * channels) :: cells.Heard.Value
                    cells.Pending.Value <- 0

            let rec turns () =
                match queue.Value with
                | [] -> ()
                | frames :: rest ->
                    queue.Value <- rest
                    cells.Pending.Value <- frames
                    opened.Tick() |> ignore
                    settle ()
                    turns ()

            let drive () =
                turns ()

                match plan.Presence with
                | GoneAfter count when count <= List.length plan.Blocks -> script.ScriptState.Value <- Closed
                | GoneAfter _
                | Stays
                | GoneBeforeStart -> ()

            let start source =
                match plan.Presence with
                | GoneBeforeStart -> script.ScriptState.Value <- Closed
                | GoneAfter _
                | Stays -> ()

                match opened.Device.Start source with
                | Error fault -> Error fault
                | Ok() ->
                    queue.Value <- blocksOf plan

                    match opened.Device.State() with
                    | Started -> drive ()
                    | WaitingForGesture
                    | Stopped
                    | Interrupted
                    | Gone
                    | Faulted _ -> ()

                    Ok()

            let happen happening =
                match happening, opened.Device.State() with
                | GestureMade, WaitingForGesture ->
                    script.ScriptResumeTo.Value <- Running

                    match queue.Value with
                    | frames :: rest ->
                        queue.Value <- rest
                        cells.Pending.Value <- frames
                    | [] -> ()

                    opened.Resume().GetAwaiter().GetResult() |> ignore
                    settle ()
                    drive ()
                | CallTaken, Started -> script.ScriptState.Value <- Held
                | CallEnded, Interrupted -> script.ScriptState.Value <- Running
                | (GestureMade | CallTaken | CallEnded), (Stopped | Started | WaitingForGesture | Interrupted | Gone | Faulted _) -> ()

            let late () =
                cells.Pending.Value <- 4
                opened.Tick() |> ignore
                cells.Pending.Value <- 0

            Ok
                { Device =
                    { new IDevice with
                        /// <summary>What the device offers.</summary>
                        member _.Offered = opened.Device.Offered
                        /// <summary>The grant of the request.</summary>
                        member _.Granted = opened.Device.Granted
                        /// <summary>The state.</summary>
                        /// <returns>The state.</returns>
                        member _.State() = opened.Device.State()
                        /// <summary>Starts the device and, when it runs, lets the system ask for the plan's blocks.</summary>
                        /// <param name="source">Where the frames come from.</param>
                        /// <returns>Unit, or the fault.</returns>
                        member _.Start source = start source
                        /// <summary>Stops the device.</summary>
                        /// <returns>Unit, or the fault.</returns>
                        member _.Stop() = opened.Device.Stop()
                        /// <summary>Takes the events.</summary>
                        /// <returns>The events, oldest first.</returns>
                        member _.TakeEvents() = opened.Device.TakeEvents()
                        /// <summary>What the device holds of the sound it was handed.</summary>
                        /// <returns>The reading.</returns>
                        member _.Ahead() = opened.Device.Ahead()
                        /// <summary>The platform's means to run a thread ahead of others.</summary>
                        /// <param name="frames">The frames of a turn.</param>
                        /// <returns>The means.</returns>
                        member _.Urgency frames = opened.Device.Urgency frames
                        /// <summary>What the context reports of its latency.</summary>
                        /// <returns>The answer.</returns>
                        member _.Latency() = opened.Device.Latency() }
                  Heard = fun () -> Streams.packedOnce opened.Device.Granted (cells.Heard.Value |> List.rev |> Array.concat)
                  Callback = None
                  Late = late
                  Happen = happen }

/// <summary>
/// A subject over the fake page for a browser, which declares the latency figures that browser's context reports.
/// </summary>
/// <param name="name">The subject's name.</param>
/// <param name="figures">The figures the browser reports, each with the unit it is told in.</param>
/// <returns>The subject.</returns>
let private subjectOf name figures =
    { Name = name
      Period = period
      Encodings = [ FloatingPoint32 ]
      Shapes = [ WaitsForGesture; CanBeInterrupted; StopsFaultingSource; ReportsLatencyOf figures; MayReportNothing ]
      Open = openOver }

let chrome =
    subjectOf "the browser backend over its fake page, as Chrome reports its latency" [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]

let firefox =
    subjectOf "the browser backend over its fake page, as Firefox reports its latency" [ ReportedInSeconds Covers.Device ]
