module Fonia.Device.Ios.Tests.ContractTests

open System.Runtime.InteropServices
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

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
/// The device the contract rules are asked of, over a fake of the seam whose hardware is the plan's offer: the fake asks the plan's blocks of the callback on the caller's thread while Start runs, and records what the callback left.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What is asked of the device.</param>
/// <returns>The rig, or the fault the port gives.</returns>
let private openOver plan request =
    let hardware = { Hertz = float plan.Offer.NaturalRate; ChannelCount = plan.Offer.ChannelsOffered }
    let simulator = { simulator with BufferSeconds = secondsOf Covers.Buffer plan.Reports; LatencySeconds = secondsOf Covers.Device plan.Reports }
    let channels = (Request.grant request (Offer.destination (Session.reading simulator hardware))).GrantedChannels

    let refusals =
        match plan.Acceptance with
        | AcceptsFormat -> []
        | RefusesFormat -> [ $"SetFormat {plan.Offer.NaturalRate} {channels}", 1, UnitRefused FormatNotSupported ]

    let admissions =
        match plan.Admission with
        | Admitted
        | AdmittedAfterGesture -> []
        | InterfaceAbsent _ -> [ "ReadSession", 1, LibraryAbsent ]
        | RefusesStart status -> [ "Start", 1, UnitRefused(Status.ofCode status.Code |> Option.defaultValue (Unrecognised status.Code)) ]

    let fake = make (refusals @ admissions) simulator hardware
    let negative = plan.Blocks |> List.tryFind (fun frames -> frames < 0)

    match negative, IosDevice.openWith fake.Calls Ambient request with
    | Some frames, Ok opened ->
        opened.Close() |> ignore
        Error(BlockLengthNegative frames)
    | Some frames, Error _ -> Error(BlockLengthNegative frames)
    | None, Error fault -> Error(IosDevice.faultOfOpening fault)
    | None, Ok opened ->
        let granted = opened.Device.Granted
        let heard = ref [||]
        let width = granted.GrantedChannels
        let room = 3 * 512 + 8

        let list, data, flags =
            let data = Marshal.AllocHGlobal(room * width * 4)
            let list = Marshal.AllocHGlobal 48
            let flags = Marshal.AllocHGlobal 8

            for index in 0..11 do
                Marshal.WriteInt32(list, index * 4, 0)

            Marshal.WriteInt32(list, 0, 1)
            Marshal.WriteInt32(list, 8, width)
            Marshal.WriteInt32(list, 12, room * width * 4)
            Marshal.WriteIntPtr(list, 16, data)
            Marshal.WriteInt32(flags, 0, 0)
            list, data, flags

        let callback = fake.Callback()

        let ask frames =
            callback.Invoke(0n, flags, 0n, 0u, uint32 frames, list) |> ignore

        let hear frames =
            ask frames
            let bytes = Array.zeroCreate<byte> (frames * width * 4)
            Marshal.Copy(data, bytes, 0, bytes.Length)
            heard.Value <- Array.append heard.Value bytes

        let driven =
            match plan.Presence with
            | GoneAfter count -> List.truncate count plan.Blocks
            | Stays
            | GoneBeforeStart -> plan.Blocks

        let drive () =
            driven |> List.iter hear

            match plan.Presence with
            | GoneAfter count when count <= List.length plan.Blocks ->
                fake.Report { Hertz = 96000.0; ChannelCount = hardware.ChannelCount }
                fake.Announce(SessionRouteChanged NewDeviceAvailable)
            | GoneAfter _
            | Stays
            | GoneBeforeStart -> ()

        match plan.Presence with
        | GoneBeforeStart -> fake.Announce MediaServicesLost
        | GoneAfter _
        | Stays -> ()

        let device =
            { new IDevice with
                /// <summary>The device's offer.</summary>
                member _.Offered = opened.Device.Offered
                /// <summary>The device's grant.</summary>
                member _.Granted = opened.Device.Granted
                /// <summary>The device's state.</summary>
                /// <returns>The state.</returns>
                member _.State() = opened.Device.State()
                /// <summary>Starts the device and has the fake ask the plan's blocks.</summary>
                /// <param name="source">The source.</param>
                /// <returns>The device's answer.</returns>
                member _.Start source =
                    let started = opened.Device.Start source

                    match started with
                    | Ok() -> drive ()
                    | Error _ -> ()

                    started
                /// <summary>Stops the device.</summary>
                /// <returns>The device's answer.</returns>
                member _.Stop() = opened.Device.Stop()
                /// <summary>The device's events.</summary>
                /// <returns>The events.</returns>
                member _.TakeEvents() = opened.Device.TakeEvents()
                /// <summary>What the device holds of the sound it was handed.</summary>
                /// <returns>The reading.</returns>
                member _.Ahead() = opened.Device.Ahead()
                /// <summary>The platform's means to run a thread ahead of others.</summary>
                /// <param name="frames">The frames of a turn.</param>
                /// <returns>The means.</returns>
                member _.Urgency frames = opened.Device.Urgency frames
                /// <summary>The device's latency.</summary>
                /// <returns>The answer.</returns>
                member _.Latency() = opened.Device.Latency() }

        let happen happening =
            match happening with
            | CallTaken -> fake.Announce SessionInterruptionBegan
            | CallEnded -> fake.Announce(SessionInterruptionEnded true)
            | GestureMade -> ()

        Ok
            {
                Device = device
                Heard = fun () -> heard.Value
                Callback = Some ask
                Late = fun () -> ask 8
                Happen = happen
            }

let private subject =
    {
        Name = "the iOS backend over its fake seam"
        Period = 512
        Encodings = [ FloatingPoint32 ]
        Shapes = [ RefusesWithStatus; CanBeInterrupted; StopsFaultingSource; ReportsLatencyOf [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]; MayReportNothing ]
        Open = openOver
    }

/// <summary>
/// The rules the backend is asked: the ones every device is asked, the callback's allocation, and the three shapes it declares (a refusal with a status, an interruption, a source that throws). It declares the two figures the session reports, the IO buffer as the buffer and the output latency as the device, both in seconds, and no safety offset. It has no gesture to wait for and no library that can be absent.
/// </summary>
[<Fact>]
let ``the iOS backend is asked every rule of the contract but the shapes it does not have`` () =
    same
        [ Rules.startTwice
          Rules.stopFirst
          Rules.stopTwice
          Rules.statesFollow
          Rules.goneBeforeStart
          Rules.goneMidRun
          Rules.formatRefused
          Rules.negativeBlock
          Rules.offerAndGrant
          Rules.silentAfterStop
          Rules.bytesEqual
          Rules.padded
          Rules.continues
          Rules.lent
          Rules.starved
          Rules.allocation
          Rules.systemRefusal
          Rules.latencyReported
          Rules.interruption
          Rules.faultingSource ]
        (Contract.sentences subject)

/// <summary>
/// The backend declares float32 only (ADR-0004 addition F: through the system's mixer the engine hands over float32 and quantises nothing; the macOS backend offers the same), and meets every rule that applies to it.
/// </summary>
[<Fact>]
let ``the iOS backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures subject)
