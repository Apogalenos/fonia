module Fonia.Device.Contract.ShapeChecks

open System
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract

let private request = Streams.requestOf FloatingPoint32 1 DitherNone

let private reported =
    match Latency.create [ { Covers = Buffer; Amount = InFrames 512 }; { Covers = Device; Amount = InSeconds 0.003 } ] with
    | Ok latency -> latency
    | Error refusal -> failwithf "refused with %A" refusal

let private throwing =
    { new IFrameSource with
        /// <summary>Throws.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>Nothing: it throws.</returns>
        member _.Fill target = raise (InvalidOperationException "the source broke") }

/// <summary>
/// Verifies that a refusal by the system keeps the call and the code the subject declares and does not make the device gone.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifySystemRefusal subject =
    for status in Streams.statusesOf subject do
        let plan = { Streams.planFor subject [ 4 ] with Admission = RefusesStart status }
        let rig = Streams.opened subject plan request
        let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
        Streams.same (Error(SystemRefused status)) (rig.Device.Start source)
        Streams.same Stopped (rig.Device.State())
        Streams.same (Error NotStarted) (rig.Device.Stop())

/// <summary>
/// Verifies that an absent interface is refused at open as SystemAbsent with the name the subject declares.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifySystemAbsent subject =
    for declared in Streams.absencesOf subject do
        let plan = { Streams.planFor subject [ 4 ] with Admission = InterfaceAbsent declared }

        match subject.Open plan request with
        | Error(SystemAbsent name) -> Streams.same declared name
        | Error fault -> Xunit.Assert.Fail $"expected SystemAbsent but got %A{fault}"
        | Ok _ -> Xunit.Assert.Fail "expected SystemAbsent but the device opened"

/// <summary>
/// Verifies the waiting for a gesture and the run after it.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyGestureWaits subject =
    let plan = { Streams.planFor subject [ 4; 4 ] with Admission = AdmittedAfterGesture; Reports = Some reported }
    let rig = Streams.opened subject plan request
    let listening = Streams.listeningToFrames 1 (Streams.samplesOf 64)
    Streams.same (Ok()) (rig.Device.Start listening.Source)
    Streams.same WaitingForGesture (rig.Device.State())
    Streams.same LatencyNotYetKnown (rig.Device.Latency())
    Streams.same 0 (Array.length (rig.Heard()))
    Streams.same [] (listening.Lengths())
    Streams.same (Error AlreadyStarted) (rig.Device.Start listening.Source)
    Streams.same [] (rig.Device.TakeEvents())
    rig.Happen GestureMade
    Streams.same Started (rig.Device.State())
    Streams.same [ GestureGiven ] (rig.Device.TakeEvents())
    Streams.same [] (rig.Device.TakeEvents())
    Streams.same [ 4; 4 ] (listening.Lengths())
    Streams.same (Streams.packedOnce rig.Device.Granted (listening.Given())) (rig.Heard())
    Streams.same (Ok()) (rig.Device.Stop())
    let waiting = Streams.opened subject plan request
    Streams.same (Ok()) (waiting.Device.Start listening.Source)
    Streams.same (Ok()) (waiting.Device.Stop())
    Streams.same Stopped (waiting.Device.State())

/// <summary>
/// The figures a subject declares that its system reports.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The figures, each with the unit it is told in, in the order the shapes declare them.</returns>
let declaredFigures subject =
    let ofShape shape =
        match shape with
        | ReportsLatencyInFrames -> [ ReportedInFrames Buffer; ReportedInFrames Device; ReportedInFrames SafetyOffset ]
        | ReportsLatencyInSeconds -> [ ReportedInSeconds Buffer; ReportedInSeconds Device; ReportedInSeconds SafetyOffset ]
        | ReportsLatencyOf figures -> figures
        | RefusesWithStatus
        | CanBeAbsent
        | WaitsForGesture
        | CanBeInterrupted
        | StopsFaultingSource
        | OwnPeriod _
        | OwnBurst _
        | OffersRatesUpTo
        | OffersWhatItOpens
        | RefusesStartWith _
        | AbsentWithout _
        | MayReportNothing
        | LatencyOnceStarted -> []

    List.collect ofShape subject.Shapes

/// <summary>
/// The figure a system that reports one thing in one unit says for the contract's plans, and the frames it comes to at 48 000 hertz as worked by hand.
/// </summary>
/// <param name="reported">What is reported and in which unit.</param>
/// <returns>The figure, and its frames: a buffer of 512 frames or 0.01 seconds (480 frames), a device of 16 frames or 0.003 seconds (144), a safety offset of 93 frames or 0.002 seconds (96), a stream of 700 frames or 0.005 seconds (240), a queue of 2000 frames or 0.05 seconds (2400).</returns>
let private figureOf reported =
    match reported with
    | ReportedInFrames Buffer -> { Covers = Buffer; Amount = InFrames 512 }, 512
    | ReportedInFrames Device -> { Covers = Device; Amount = InFrames 16 }, 16
    | ReportedInFrames SafetyOffset -> { Covers = SafetyOffset; Amount = InFrames 93 }, 93
    | ReportedInFrames Stream -> { Covers = Stream; Amount = InFrames 700 }, 700
    | ReportedInFrames Queue -> { Covers = Queue; Amount = InFrames 2000 }, 2000
    | ReportedInSeconds Buffer -> { Covers = Buffer; Amount = InSeconds 0.01 }, 480
    | ReportedInSeconds Device -> { Covers = Device; Amount = InSeconds 0.003 }, 144
    | ReportedInSeconds SafetyOffset -> { Covers = SafetyOffset; Amount = InSeconds 0.002 }, 96
    | ReportedInSeconds Stream -> { Covers = Stream; Amount = InSeconds 0.005 }, 240
    | ReportedInSeconds Queue -> { Covers = Queue; Amount = InSeconds 0.05 }, 2400

/// <summary>
/// Whether a figure is positive and finite in its own unit.
/// </summary>
/// <param name="figure">The figure.</param>
/// <returns>True when it is.</returns>
let private soundFigure figure =
    match figure.Amount with
    | InFrames frames -> frames > 0
    | InSeconds seconds -> not (Double.IsNaN seconds || Double.IsInfinity seconds) && seconds > 0.0

/// <summary>
/// The unit and cover of a figure, as a subject declares them.
/// </summary>
/// <param name="figure">The figure.</param>
/// <returns>What it reports and in which unit.</returns>
let private reportedOf figure =
    match figure.Amount with
    | InFrames _ -> ReportedInFrames figure.Covers
    | InSeconds _ -> ReportedInSeconds figure.Covers

/// <summary>
/// The latency a rig answers at the moment its subject declares it is known: before any start, or once a start has succeeded and before the stop that ends the run.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="rig">The rig, not yet started.</param>
/// <returns>The answer.</returns>
let private latencyAsked subject rig =
    match Streams.declares LatencyOnceStarted subject with
    | false -> rig.Device.Latency()
    | true ->
        let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
        Streams.same (Ok()) (rig.Device.Start source)
        let answer = rig.Device.Latency()
        Streams.same (Ok()) (rig.Device.Stop())
        answer

/// <summary>
/// Verifies that the latency the system reports is the device's (and that no report is none, for a subject that declares it may report nothing) and consists of exactly the figures the subject declares, each in its unit, each positive and finite, and that the whole in frames is the sum of the figures, read at the moment the subject declares its latency is known.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyLatencyReported subject =
    let declared = declaredFigures subject
    let figures = declared |> List.map figureOf

    let reported =
        match Latency.create (List.map fst figures) with
        | Ok latency -> latency
        | Error refusal -> failwithf "refused with %A" refusal

    match Streams.declares MayReportNothing subject with
    | true -> Streams.same LatencyNotReported (latencyAsked subject (Streams.opened subject (Streams.planFor subject [ 4 ]) request))
    | false -> ()

    let rig = Streams.opened subject { Streams.planFor subject [ 4 ] with Reports = Some reported } request

    match latencyAsked subject rig with
    | LatencyReported latency ->
        Streams.same reported latency
        let told = Latency.figures latency
        Streams.same (List.sort (List.map reportedOf (List.map fst figures))) (List.sort (List.map reportedOf told))
        Streams.same true (told |> List.forall soundFigure)
        Streams.same (List.sumBy snd figures) (Latency.frames rig.Device.Granted.GrantedRate latency)
    | other -> Xunit.Assert.Fail $"expected a reported latency but got %A{other}"

/// <summary>
/// Verifies the states and the events of an interruption and its end.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyInterruption subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4 ]) request
    let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same (Ok()) (rig.Device.Start source)
    rig.Happen CallTaken
    Streams.same Interrupted (rig.Device.State())
    Streams.same (Error AlreadyStarted) (rig.Device.Start source)
    rig.Happen CallEnded
    Streams.same Started (rig.Device.State())
    Streams.same [ InterruptionBegan; InterruptionEnded ] (rig.Device.TakeEvents())
    Streams.same [] (rig.Device.TakeEvents())
    Streams.same (Ok()) (rig.Device.Stop())

/// <summary>
/// Verifies that a source that throws is stopped at the edge.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyFaultingSource subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4; 4 ]) request
    Streams.same (Ok()) (rig.Device.Start throwing)
    let fault = "InvalidOperationException", "the source broke"
    Streams.same (Faulted fault) (rig.Device.State())
    Streams.same [ CallbackFaulted fault ] (rig.Device.TakeEvents())
    Streams.same [] (rig.Device.TakeEvents())
    Streams.same true (rig.Heard() |> Array.forall (fun byte -> byte = 0uy))
    Streams.same (Error(DeviceFaulted fault)) (rig.Device.Stop())

/// <summary>
/// Whether a subject declares a shape.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="subject">The subject.</param>
/// <returns>True when the subject declares it.</returns>
let private shaped shape subject = List.contains shape subject.Shapes

let checks =
    [ { Sentence = Rules.systemRefusal; Applies = (fun subject -> not (List.isEmpty (Streams.statusesOf subject))); Verify = verifySystemRefusal }
      { Sentence = Rules.systemAbsent; Applies = (fun subject -> not (List.isEmpty (Streams.absencesOf subject))); Verify = verifySystemAbsent }
      { Sentence = Rules.gestureWaits; Applies = shaped WaitsForGesture; Verify = verifyGestureWaits }
      { Sentence = Rules.latencyReported; Applies = (fun subject -> not (List.isEmpty (declaredFigures subject))); Verify = verifyLatencyReported }
      { Sentence = Rules.interruption; Applies = shaped CanBeInterrupted; Verify = verifyInterruption }
      { Sentence = Rules.faultingSource; Applies = shaped StopsFaultingSource; Verify = verifyFaultingSource } ]
