module Fonia.Device.CoreAudio.Tests.ContractTests

open System.Runtime.InteropServices
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// The system's failure for the status of a plan's refusal.
/// </summary>
/// <param name="status">The status the plan has the system refuse the start with.</param>
/// <returns>The outcome the fake's start comes to.</returns>
let private outcomeOf status =
    Returned(Status.ofCode status.Code |> Option.defaultValue (Unrecognised status.Code))

/// <summary>
/// The frames a plan's reported latency gives for one part, or zero when the system says nothing of it.
/// </summary>
/// <param name="covers">The part.</param>
/// <param name="reports">The latency the system reports, when it reports one.</param>
/// <returns>The frames.</returns>
let private framesOf covers reports =
    match reports with
    | None -> 0
    | Some latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = covers, figure.Amount with
            | true, InFrames frames -> Some frames
            | true, InSeconds _
            | false, _ -> None)
        |> Option.defaultValue 0

/// <summary>
/// The calls of the fake that fail for a plan: the format the system refuses, the start it refuses, the framework it lacks.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <param name="channels">The channels the grant gives, which the format call names.</param>
/// <returns>The names of the failing calls, each with what it comes to.</returns>
let private failingFor plan channels =
    let format =
        match plan.Acceptance with
        | AcceptsFormat -> []
        | RefusesFormat -> [ $"New {plan.Offer.NaturalRate} {channels}", Returned FormatNotSupported ]

    let admission =
        match plan.Admission with
        | Admitted
        | AdmittedAfterGesture -> []
        | InterfaceAbsent _ -> [ "Read", FrameworkAbsent ]
        | RefusesStart status -> [ "Start", outcomeOf status ]

    format @ admission

/// <summary>
/// The device the contract rules are asked of, over a fake of the seam whose device is the plan's offer: the fake gives back a buffer for each of the plan's blocks on the caller's thread while Start runs, and records what it is handed again.
/// </summary>
/// <param name="plan">What the system does in this run.</param>
/// <param name="request">What is asked of the device.</param>
/// <returns>The rig, or the fault the port gives.</returns>
let private openOver plan request =
    let reading =
        { builtIn with
            NominalRate = float plan.Offer.NaturalRate
            OutputChannels = plan.Offer.ChannelsOffered
            BufferFrames = framesOf Covers.Buffer plan.Reports
            LatencyFrames = framesOf Covers.Device plan.Reports
            SafetyOffsetFrames = framesOf Covers.SafetyOffset plan.Reports }

    let channels = (Request.grant request (Offer.destination reading)).GrantedChannels
    let fake = make (failingFor plan channels) reading

    match List.tryFind (fun frames -> frames < 0) plan.Blocks with
    | Some frames -> Error(BlockLengthNegative frames)
    | None ->
        match openBare fake request with
        | Error fault -> Error(CoreAudioDevice.faultOfOpening fault)
        | Ok opened ->
            let granted = opened.Port.Granted
            let heard = ref [||]
            let width = granted.GrantedChannels
            let room = 3 * 512 + 8
            let data = Marshal.AllocHGlobal(room * width * 4)
            let buffer = Marshal.AllocHGlobal 40

            for index in 0..9 do
                Marshal.WriteInt32(buffer, index * 4, 0)

            Marshal.WriteIntPtr(buffer, 8, data)
            let callback = fake.Callback()

            let ask frames =
                Marshal.WriteInt32(buffer, 0, frames * width * 4)
                Marshal.WriteInt32(buffer, 32, 0)
                callback.Invoke(0n, 7n, buffer)

            let hear frames =
                ask frames
                let bytes = Array.zeroCreate<byte> (frames * width * 4)

                match Marshal.ReadInt32(buffer, 32) with
                | 1 -> Marshal.Copy(data, bytes, 0, bytes.Length)
                | _ -> ()

                heard.Value <- Array.append heard.Value bytes

            let driven =
                match plan.Presence with
                | GoneAfter count -> List.truncate count plan.Blocks
                | Stays
                | GoneBeforeStart -> plan.Blocks

            let move now =
                fake.Report now
                fake.Listener().Invoke(reading.DeviceId, 0u, 0n, 0n) |> ignore

            let drive () =
                driven |> List.iter hear

                match plan.Presence with
                | GoneAfter count when count <= List.length plan.Blocks -> move { reading with Alive = false }
                | GoneAfter _
                | Stays
                | GoneBeforeStart -> ()

            match plan.Presence with
            | GoneBeforeStart -> move { reading with DeviceId = 200u }
            | GoneAfter _
            | Stays -> ()

            let device =
                { new IDevice with
                    /// <summary>The device's offer.</summary>
                    member _.Offered = opened.Port.Offered
                    /// <summary>The device's grant.</summary>
                    member _.Granted = opened.Port.Granted
                    /// <summary>The device's state.</summary>
                    /// <returns>The state.</returns>
                    member _.State() = opened.Port.State()
                    /// <summary>Starts the device and has the fake ask the plan's blocks.</summary>
                    /// <param name="source">The source.</param>
                    /// <returns>The device's answer.</returns>
                    member _.Start source =
                        let started = opened.Port.Start source

                        match started with
                        | Ok() -> drive ()
                        | Error _ -> ()

                        started
                    /// <summary>Stops the device.</summary>
                    /// <returns>The device's answer.</returns>
                    member _.Stop() = opened.Port.Stop()
                    /// <summary>The device's events.</summary>
                    /// <returns>The events.</returns>
                    member _.TakeEvents() = opened.Port.TakeEvents()
                    /// <summary>What the device holds of the sound it was handed.</summary>
                    /// <returns>The reading.</returns>
                    member _.Ahead() = opened.Port.Ahead()
                    /// <summary>The platform's means to run a thread ahead of others.</summary>
                    /// <param name="frames">The frames of a turn.</param>
                    /// <returns>The means.</returns>
                    member _.Urgency frames = opened.Port.Urgency frames
                    /// <summary>The device's latency.</summary>
                    /// <returns>The answer.</returns>
                    member _.Latency() = opened.Port.Latency() }

            Ok
                {
                    Device = device
                    Heard = fun () -> heard.Value
                    Callback = Some ask
                    Late = fun () -> ask 8
                    Happen = ignore
                }

let private subject =
    {
        Name = "the macOS backend over its fake seam"
        Period = 512
        Encodings = [ FloatingPoint32 ]
        Shapes = [ RefusesStartWith { Call = "AudioQueueStart"; Code = -10851 }; StopsFaultingSource; ReportsLatencyInFrames; MayReportNothing ]
        Open = openOver
    }

/// <summary>
/// The rules the backend is asked: the ones every device is asked, the callback's allocation, and the three shapes a Mac has (a refusal with a status, a latency reported in frames, a source that throws). It has no gesture to wait for, no interruption, and no framework that can be absent.
/// </summary>
[<Fact>]
let ``the macOS backend is asked every rule of the contract but the shapes it does not have`` () =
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
          Rules.faultingSource ]
        (Contract.sentences subject)

/// <summary>
/// The backend declares float32 only (ADR-0004 addition F) and meets every rule that is asked of it.
/// </summary>
[<Fact>]
let ``the macOS backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures subject)
