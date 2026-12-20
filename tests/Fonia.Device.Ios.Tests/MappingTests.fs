module Fonia.Device.Ios.Tests.MappingTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem
open Fonia.Output

/// <summary>
/// A reported latency, failing the test when the latency is not reported or not yet known.
/// </summary>
/// <param name="answer">What the session reported of the latency.</param>
/// <returns>The reported latency.</returns>
let private reportedOf answer =
    match answer with
    | LatencyReported latency -> latency
    | LatencyNotReported ->
        Assert.Fail "expected a reported latency, got not reported"
        failwith "unreachable"
    | LatencyNotYetKnown ->
        Assert.Fail "expected a reported latency, got not yet known"
        failwith "unreachable"

/// <summary>
/// The figures of a reported latency, failing the test when the latency is not reported or not yet known.
/// </summary>
/// <param name="answer">What the session reported of the latency.</param>
/// <returns>The figures of the reported latency.</returns>
let private figuresOf answer = Latency.figures (reportedOf answer)

/// <summary>
/// The name of every call is the system function it is made through.
/// </summary>
[<Fact>]
let ``the call name of every call is the system function it is made through`` () =
    same "AVAudioSession.setActive" (IosControl.callName IosCall.ActivateSession)
    same "AVAudioSession.setActive" (IosControl.callName IosCall.DeactivateSession)
    same "AVAudioSession.properties" (IosControl.callName IosCall.ReadSession)
    same "NSNotificationCenter.addObserver" (IosControl.callName IosCall.ObserveSession)
    same "NSNotificationCenter.removeObserver" (IosControl.callName IosCall.UnobserveSession)
    same "AudioComponentInstanceNew" (IosControl.callName IosCall.NewUnit)
    same "AudioUnitInitialize" (IosControl.callName IosCall.InitialiseUnit)
    same "AudioUnitGetProperty(StreamFormat)" (IosControl.callName IosCall.ReadHardware)
    same "AudioUnitUninitialize" (IosControl.callName IosCall.UninitialiseUnit)
    same "AudioUnitSetProperty(StreamFormat)" (IosControl.callName IosCall.SetClientFormat)
    same "AudioUnitSetProperty(SetRenderCallback)" (IosControl.callName IosCall.SetRenderCallback)
    same "AudioOutputUnitStart" (IosControl.callName IosCall.StartUnit)
    same "AudioOutputUnitStop" (IosControl.callName IosCall.StopUnit)
    same "AudioComponentInstanceDispose" (IosControl.callName IosCall.DisposeUnit)

/// <summary>
/// Every session call is made through AVFoundation and every unit call through AudioToolbox.
/// </summary>
[<Fact>]
let ``every session call is made through AVFoundation and every unit call through AudioToolbox`` () =
    same "AVFoundation" (IosControl.framework IosCall.ActivateSession)
    same "AVFoundation" (IosControl.framework IosCall.DeactivateSession)
    same "AVFoundation" (IosControl.framework IosCall.ReadSession)
    same "AVFoundation" (IosControl.framework IosCall.ObserveSession)
    same "AVFoundation" (IosControl.framework IosCall.UnobserveSession)
    same "AudioToolbox" (IosControl.framework IosCall.NewUnit)
    same "AudioToolbox" (IosControl.framework IosCall.InitialiseUnit)
    same "AudioToolbox" (IosControl.framework IosCall.ReadHardware)
    same "AudioToolbox" (IosControl.framework IosCall.UninitialiseUnit)
    same "AudioToolbox" (IosControl.framework IosCall.SetClientFormat)
    same "AudioToolbox" (IosControl.framework IosCall.SetRenderCallback)
    same "AudioToolbox" (IosControl.framework IosCall.StartUnit)
    same "AudioToolbox" (IosControl.framework IosCall.StopUnit)
    same "AudioToolbox" (IosControl.framework IosCall.DisposeUnit)

/// <summary>
/// A failure of the system becomes the port's fault with the framework's name, the device gone or the call name and the system's number.
/// </summary>
[<Fact>]
let ``a failure of the system becomes the port's fault with the framework, the call name and the system's number`` () =
    same
        (SystemAbsent "AudioToolbox")
        (IosControl.systemFault { Call = IosCall.NewUnit; Cause = LibraryAbsent })

    same
        (SystemAbsent "AVFoundation")
        (IosControl.systemFault { Call = IosCall.ActivateSession; Cause = LibraryAbsent })

    for status in [ BadObject; BadDevice; BadStream; HardwareNotRunning; HardwareNotReady ] do
        same
            DeviceGone
            (IosControl.systemFault { Call = IosCall.StartUnit; Cause = UnitRefused status })

    same
        (SystemRefused { Call = "AudioOutputUnitStart"; Code = -10851 })
        (IosControl.systemFault { Call = IosCall.StartUnit; Cause = UnitRefused InvalidPropertyValue })

    same
        (SystemRefused { Call = "AudioOutputUnitStop"; Code = 5 })
        (IosControl.systemFault { Call = IosCall.StopUnit; Cause = UnitRefused(Unrecognised 5) })

    same
        (SystemRefused { Call = "AVAudioSession.setActive"; Code = 561015905 })
        (IosControl.systemFault { Call = IosCall.ActivateSession; Cause = SessionRefused 561015905 })

    same
        (SystemRefused { Call = "AudioUnitSetProperty(StreamFormat)"; Code = -10868 })
        (IosControl.systemFault { Call = IosCall.SetClientFormat; Cause = UnitRefused FormatNotSupported })

/// <summary>
/// A failed call with a format to grant refuses the format only for a format status and otherwise becomes the system's fault.
/// </summary>
[<Fact>]
let ``a failed call with a format to grant refuses the format only for a format status and otherwise becomes the system's fault`` () =
    let granted =
        Fonia.Output.Request.grant automatic (Offer.destination (Session.reading simulator hardware44100))

    for call in [ IosCall.SetClientFormat; IosCall.StartUnit ] do
        for status in [ FormatNotSupported; UnsupportedDeviceFormat ] do
            same
                (FormatRefused granted)
                (IosControl.faultOf granted { Call = call; Cause = UnitRefused status })

    same
        DeviceGone
        (IosControl.faultOf granted { Call = IosCall.StartUnit; Cause = UnitRefused BadDevice })

    same
        (SystemRefused { Call = "AudioOutputUnitStart"; Code = -10851 })
        (IosControl.faultOf granted { Call = IosCall.StartUnit; Cause = UnitRefused InvalidPropertyValue })

    same
        (SystemRefused { Call = "AVAudioSession.setActive"; Code = 561015905 })
        (IosControl.faultOf granted { Call = IosCall.ActivateSession; Cause = SessionRefused 561015905 })

    same
        (SystemAbsent "AudioToolbox")
        (IosControl.faultOf granted { Call = IosCall.NewUnit; Cause = LibraryAbsent })

    same
        (SystemAbsent "AVFoundation")
        (IosControl.faultOf granted { Call = IosCall.ActivateSession; Cause = LibraryAbsent })

/// <summary>
/// A failure of opening becomes the port's fault with the grant, the system's fault or the device gone.
/// </summary>
[<Fact>]
let ``a failure of opening becomes the port's fault with the grant, the system's fault or the device gone`` () =
    let granted =
        Fonia.Output.Request.grant automatic (Offer.destination (Session.reading simulator hardware44100))

    same (FormatRefused granted) (IosDevice.faultOfOpening(ClientFormatRefused granted))

    same
        DeviceGone
        (IosDevice.faultOfOpening(SystemFailed { Call = IosCall.StartUnit; Cause = UnitRefused BadDevice }))

    same
        (SystemRefused { Call = "AudioComponentInstanceNew"; Code = -10851 })
        (IosDevice.faultOfOpening(
            SystemFailed { Call = IosCall.NewUnit; Cause = UnitRefused InvalidPropertyValue }
        ))

    same DeviceGone (IosDevice.faultOfOpening DeviceWithoutOutput)

/// <summary>
/// Each event of the backend becomes the port's event or nothing.
/// </summary>
[<Fact>]
let ``each event of the backend becomes the port's event or nothing`` () =
    same
        (Some DeviceEvent.InterruptionBegan)
        (Session.portEvent simulator SessionWasInterrupted)

    same
        (Some DeviceEvent.InterruptionEnded)
        (Session.portEvent simulator (InterruptionHasEnded true))

    same
        (Some DeviceEvent.InterruptionEnded)
        (Session.portEvent simulator (InterruptionHasEnded false))

    same
        (Some DeviceEvent.RouteChanged)
        (Session.portEvent simulator (RouteChangedKeepingFormat NewDeviceAvailable))

    let twoChannels =
        { RatesOffered = OnlyRate 48000
          NaturalRate = 48000
          ChannelsOffered = 2
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    same
        (Some(DeviceEvent.FormatChanged twoChannels))
        (Session.portEvent
            simulator
            (RouteChangedLeavingFormat(NewDeviceAvailable, { Hertz = 48000.0; ChannelCount = 2 })))

    let sixChannels =
        { RatesOffered = OnlyRate 44100
          NaturalRate = 44100
          ChannelsOffered = 6
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    same
        (Some(DeviceEvent.FormatChanged sixChannels))
        (Session.portEvent
            simulator
            (RouteChangedLeavingFormat(NewDeviceAvailable, { Hertz = 44100.0; ChannelCount = 6 })))

    let unreadable = { Call = IosCall.ReadHardware; Cause = UnitRefused BadDevice }

    same
        (Some DeviceEvent.DeviceRemoved)
        (Session.portEvent simulator (RouteUnreadable(NewDeviceAvailable, unreadable)))

    same
        (Some DeviceEvent.DeviceRemoved)
        (Session.portEvent simulator MediaServicesWereLost)

    same
        (Some DeviceEvent.DeviceRemoved)
        (Session.portEvent simulator MediaServicesWereReset)

    same
        (Some(DeviceEvent.CallbackFaulted("InvalidOperationException", "broke")))
        (Session.portEvent simulator (CallbackThrew("InvalidOperationException", "broke")))

    same
        None
        (Session.portEvent
            simulator
            (StartWasRefused { Call = IosCall.StartUnit; Cause = UnitRefused InvalidPropertyValue }))

    same
        None
        (Session.portEvent
            simulator
            (StopWasRefused { Call = IosCall.StopUnit; Cause = UnitRefused BadDevice }))

    same None (Session.portEvent simulator CallbackWasStillInside)

/// <summary>
/// The latency the session reports keeps its positive finite figures and leaves out the rest.
/// </summary>
[<Fact>]
let ``the latency the session reports keeps its positive finite figures and leaves out the rest`` () =
    let reported = Session.latency simulator

    same
        [ { Covers = Buffer; Amount = InSeconds 0.01 }
          { Covers = Device; Amount = InSeconds 0.0001 } ]
        (figuresOf reported)

    same 446 (Latency.frames 44100 (reportedOf reported))

    same
        [ { Covers = Device; Amount = InSeconds 0.0001 } ]
        (figuresOf (Session.latency { simulator with BufferSeconds = 0.0 }))

    same
        [ { Covers = Buffer; Amount = InSeconds 0.01 } ]
        (figuresOf (Session.latency { simulator with LatencySeconds = 0.0 }))

    same
        [ { Covers = Device; Amount = InSeconds 0.0001 } ]
        (figuresOf (Session.latency { simulator with BufferSeconds = System.Double.NaN }))

    same
        LatencyNotReported
        (Session.latency { simulator with BufferSeconds = 0.0; LatencySeconds = 0.0 })

    same
        LatencyNotReported
        (Session.latency { simulator with BufferSeconds = -0.01; LatencySeconds = -0.0001 })

    same
        LatencyNotReported
        (Session.latency { simulator with BufferSeconds = System.Double.NaN; LatencySeconds = System.Double.NaN })

    same
        LatencyNotReported
        (Session.latency
            { simulator with
                BufferSeconds = System.Double.PositiveInfinity
                LatencySeconds = System.Double.PositiveInfinity })
