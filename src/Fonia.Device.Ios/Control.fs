namespace Fonia.Device.Ios

open Fonia.Device
open Fonia.Device.CoreAudio

module IosControl =

    /// <summary>
    /// The name of the system function a call is made through.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name; the two property settings of the unit say which property; the session's activation names the call that activates it, which a refusal of the category also comes through.</returns>
    let callName call =
        match call with
        | IosCall.ActivateSession
        | IosCall.DeactivateSession -> "AVAudioSession.setActive"
        | IosCall.ReadSession -> "AVAudioSession.properties"
        | IosCall.ObserveSession -> "NSNotificationCenter.addObserver"
        | IosCall.UnobserveSession -> "NSNotificationCenter.removeObserver"
        | IosCall.NewUnit -> "AudioComponentInstanceNew"
        | IosCall.InitialiseUnit -> "AudioUnitInitialize"
        | IosCall.ReadHardware -> "AudioUnitGetProperty(StreamFormat)"
        | IosCall.UninitialiseUnit -> "AudioUnitUninitialize"
        | IosCall.SetClientFormat -> "AudioUnitSetProperty(StreamFormat)"
        | IosCall.SetRenderCallback -> "AudioUnitSetProperty(SetRenderCallback)"
        | IosCall.StartUnit -> "AudioOutputUnitStart"
        | IosCall.StopUnit -> "AudioOutputUnitStop"
        | IosCall.DisposeUnit -> "AudioComponentInstanceDispose"

    /// <summary>
    /// The framework a call is made through.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The name of the framework.</returns>
    let framework call =
        match call with
        | IosCall.ActivateSession
        | IosCall.DeactivateSession
        | IosCall.ReadSession
        | IosCall.ObserveSession
        | IosCall.UnobserveSession -> "AVFoundation"
        | IosCall.NewUnit
        | IosCall.InitialiseUnit
        | IosCall.ReadHardware
        | IosCall.UninitialiseUnit
        | IosCall.SetClientFormat
        | IosCall.SetRenderCallback
        | IosCall.StartUnit
        | IosCall.StopUnit
        | IosCall.DisposeUnit -> "AudioToolbox"

    /// <summary>
    /// Whether a failure says that the unit refused the format.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>True for a format status of the system.</returns>
    let refusesFormat failure =
        match failure.Cause with
        | UnitRefused status -> Status.meansFormatRefused status
        | LibraryAbsent
        | SessionRefused _ -> false

    /// <summary>
    /// The fault of the port that a failure of the system comes to, for a call that has no format to grant.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>SystemAbsent with the framework's name when the framework is absent; DeviceGone when the unit's status says the device is lost; otherwise SystemRefused with the name of the call and the number the system returned, the unit's status or the session's error code.</returns>
    let systemFault failure =
        match failure.Cause with
        | LibraryAbsent -> SystemAbsent(framework failure.Call)
        | UnitRefused status when Status.meansDeviceLost status -> DeviceGone
        | UnitRefused status -> SystemRefused { Call = callName failure.Call; Code = Status.code status }
        | SessionRefused code -> SystemRefused { Call = callName failure.Call; Code = code }

    /// <summary>
    /// The fault of the port that a failed call comes to.
    /// </summary>
    /// <param name="granted">The format granted.</param>
    /// <param name="failure">The failure.</param>
    /// <returns>The format refused when the unit's status says so; for every other failure what `systemFault` says.</returns>
    let faultOf granted failure =
        match refusesFormat failure with
        | true -> FormatRefused granted
        | false -> systemFault failure

    /// <summary>
    /// What the shared lifecycle needs of an iOS system, from the functions that do the work.
    /// </summary>
    /// <param name="offered">What the device offers.</param>
    /// <param name="granted">The format granted.</param>
    /// <param name="startUnit">Starts the unit, after the session is active.</param>
    /// <param name="stopUnit">Stops the unit.</param>
    /// <param name="release">Undoes the opening and answers the failures met.</param>
    /// <param name="post">Tells the host.</param>
    /// <param name="takeEvents">Takes the port's events.</param>
    /// <param name="latency">What the system says of the latency.</param>
    /// <returns>The control.</returns>
    let make offered granted startUnit stopUnit release post takeEvents latency =
        {
            Offered = offered
            Granted = granted
            StartUnit = startUnit
            StopUnit = stopUnit
            Release = release
            FaultOf = faultOf granted
            OnStartRefused = fun failure -> post (StartWasRefused failure)
            OnStopRefused = fun failure -> post (StopWasRefused failure)
            OnStillInside = fun () -> post CallbackWasStillInside
            TakeEvents = takeEvents
            Latency = latency
        }
