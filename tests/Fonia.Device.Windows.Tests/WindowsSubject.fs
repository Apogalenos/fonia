module Fonia.Device.Windows.Tests.WindowsSubject

open System
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// The rate a plan's offer stands for: its only rate, or its highest.
/// </summary>
/// <param name="offer">What the system reports it offers.</param>
/// <returns>The rate in hertz.</returns>
let private rateOf offer =
    match offer.RatesOffered with
    | OnlyRate rate -> rate
    | RatesUpTo most -> most

/// <summary>
/// The figure a plan's reported latency gives for one part, in the unit the system reports it in.
/// </summary>
/// <param name="covers">The part.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The amount, or nothing when the system says nothing of that part.</returns>
let private amountOf covers reports =
    reports
    |> Option.bind (fun latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = covers with
            | true -> Some figure.Amount
            | false -> None))

/// <summary>
/// The seconds a plan's reported latency gives for one part, in the 100 nanosecond units the system counts in.
/// </summary>
/// <param name="fallback">What the fake gives when the plan reports nothing of the part.</param>
/// <param name="covers">The part.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The units, or the fallback when the system says nothing of the part in seconds.</returns>
let private hundredNanosecondsOf fallback covers reports =
    match amountOf covers reports with
    | Some(InSeconds seconds) -> int64 (round (seconds * 1.0e7))
    | Some(InFrames _)
    | None -> fallback

/// <summary>
/// The bytes of the first channels of each frame of a buffer, the channels the source was lent.
/// </summary>
/// <param name="channels">The channels the source was lent.</param>
/// <param name="wide">The channels of a frame of the buffer.</param>
/// <param name="given">The buffer as it was given back.</param>
/// <returns>The bytes of those samples, little-endian.</returns>
let private heardOf channels wide given =
    given.Samples
    |> Array.chunkBySize wide
    |> Array.collect (fun frame -> Array.take channels frame |> Array.collect BitConverter.GetBytes)

/// <summary>
/// Drives the plan's blocks through a started device: for each block it sets the room the buffer has, lets the loop take one turn, and waits for the turn to end.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <param name="fake">The fake of the system.</param>
/// <param name="device">The opened device.</param>
/// <param name="bufferFrames">The frames the buffer holds.</param>
/// <returns>The positions among the buffers given back of those that carry a block, oldest first.</returns>
let private drive plan fake device bufferFrames =
    let drivenBlock kept (index, frames) =
        match plan.Presence with
        | GoneAfter blocks when index >= blocks -> kept
        | Stays
        | GoneBeforeStart
        | GoneAfter _ ->
            let before = List.length (fake.Given())
            let fullBefore = (device.Counts()).FullTurns
            fake.OnPadding(fun () -> struct (0, bufferFrames - frames))
            fake.Tick()

            match frames with
            | 0 ->
                eventually (fun () -> (device.Counts()).FullTurns > fullBefore) |> ignore
                kept
            | _ ->
                eventually (fun () -> List.length (fake.Given()) > before || device.Device.State() <> Started) |> ignore

                match List.length (fake.Given()) > before with
                | true -> kept @ [ before ]
                | false -> kept

    let carried = plan.Blocks |> List.indexed |> List.fold drivenBlock []

    match plan.Presence with
    | GoneAfter blocks when blocks <= List.length plan.Blocks ->
        fake.OnPadding(fun () -> struct (Hresult.code DeviceInvalidated, 0))
        fake.Tick()
        eventually (fun () -> device.Device.State() = Gone) |> ignore
    | Stays
    | GoneBeforeStart
    | GoneAfter _ -> ()

    carried

let subject =
    {
        Name = "the Windows backend over its fake seam"
        Period = 480
        Encodings = [ FloatingPoint32 ]
        Shapes = [ RefusesStartWith { Call = "IAudioClient::Start"; Code = -2004287478 }; AbsentWithout "ole32.dll"; ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInSeconds Covers.Device; ReportedInSeconds Covers.Stream ]; StopsFaultingSource ]
        Open =
            fun plan request ->
                match List.tryFind (fun frames -> frames < 0) plan.Blocks with
                | Some frames -> Error(BlockLengthNegative frames)
                | None ->
                    let channels = plan.Offer.ChannelsOffered
                    let bufferFrames =
                        match amountOf Covers.Buffer plan.Reports with
                        | Some(InFrames frames) -> frames
                        | Some(InSeconds _)
                        | None -> max 1 (List.max (0 :: plan.Blocks))

                    let mix = { stereoMix with Rate = rateOf plan.Offer; Channels = channels; ChannelMask = 0u }
                    let reading = { builtIn with Mix = mix; DefaultPeriod = hundredNanosecondsOf builtIn.DefaultPeriod Covers.Device plan.Reports }

                    let failing =
                        match plan.Acceptance with
                        | AcceptsFormat -> []
                        | RefusesFormat -> [ "Supports", Returned UnsupportedFormat ]

                    let admission =
                        match plan.Admission with
                        | InterfaceAbsent _ -> [ "Read", LibraryAbsent ]
                        | RefusesStart status -> [ "Start", Returned(Hresult.ofCode status.Code |> Option.defaultValue (Unrecognised status.Code)) ]
                        | Admitted
                        | AdmittedAfterGesture -> []

                    let fake = make (failing @ admission) bufferFrames reading

                    let calls = { fake.Calls with StreamLatency = fun handle -> match amountOf Covers.Stream plan.Reports with Some _ -> Ok(hundredNanosecondsOf 0L Covers.Stream plan.Reports) | None -> fake.Calls.StreamLatency handle }

                    match WindowsDevice.openTimed fast calls request with
                    | Error fault -> Error(WindowsDevice.faultOfOpening fault)
                    | Ok opened ->
                        let kept = ref []
                        let granted = opened.Device.Granted

                        match plan.Presence with
                        | GoneBeforeStart ->
                            fake.Report(Ok { reading with EndpointId = "{0.0.0.00000000}.{other}" })
                            opened.Poll()
                        | Stays
                        | GoneAfter _ -> ()

                        let device =
                            { new IDevice with
                                /// <summary>What the backend offers.</summary>
                                member _.Offered = opened.Device.Offered
                                /// <summary>The grant.</summary>
                                member _.Granted = granted
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = opened.Device.State()
                                /// <summary>Starts the backend and drives the plan's blocks.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>The backend's answer.</returns>
                                member _.Start source =
                                    match opened.Device.Start source with
                                    | Ok() ->
                                        kept.Value <- kept.Value @ drive plan fake opened bufferFrames
                                        Ok()
                                    | Error fault -> Error fault
                                /// <summary>Stops the backend.</summary>
                                /// <returns>The backend's answer.</returns>
                                member _.Stop() = opened.Device.Stop()
                                /// <summary>The backend's events of the port.</summary>
                                /// <returns>The events, oldest first.</returns>
                                member _.TakeEvents() = opened.Device.TakeEvents()
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = opened.Device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = opened.Device.Urgency frames
                                /// <summary>The backend's latency.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = opened.Device.Latency() }

                        Ok
                            { Device = device
                              Heard =
                                fun () ->
                                    let given = fake.Given() |> Array.ofList
                                    kept.Value |> List.toArray |> Array.collect (fun index -> heardOf granted.GrantedChannels channels given[index])
                              Callback = None
                              Late = ignore
                              Happen = ignore }
    }
