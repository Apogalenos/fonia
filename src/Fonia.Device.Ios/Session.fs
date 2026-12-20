namespace Fonia.Device.Ios

open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Output

/// <summary>
/// What a device that was opened tells its host of what happened to it and to its calls, with the reasons and the failures: the backend's account, of which the port's events are the part the port has a case for.
/// </summary>
type IosEvent =
    | SessionWasInterrupted
    | InterruptionHasEnded of mayResume: bool
    | RouteChangedKeepingFormat of reason: RouteChangeReason
    | RouteChangedLeavingFormat of reason: RouteChangeReason * now: HardwareReading
    | RouteUnreadable of reason: RouteChangeReason * failure: IosFailure
    | MediaServicesWereLost
    | MediaServicesWereReset
    | StartWasRefused of failure: IosFailure
    | StopWasRefused of failure: IosFailure
    | CallbackWasStillInside
    | CallbackThrew of exceptionType: string * message: string

module Session =

    /// <summary>
    /// The reason the session gives for a change of route, from the number of its header.
    /// </summary>
    /// <param name="code">The number: zero is unknown, one a new device, two an old device unavailable, three a category change, four an override, six a wake from sleep, seven no suitable route, eight a change of the route's configuration.</param>
    /// <returns>The case; a number the header does not name is kept as a value.</returns>
    let reasonOfCode code =
        match code with
        | 0 -> UnknownReason
        | 1 -> NewDeviceAvailable
        | 2 -> OldDeviceUnavailable
        | 3 -> CategoryChange
        | 4 -> Override
        | 6 -> WakeFromSleep
        | 7 -> NoSuitableRouteForCategory
        | 8 -> RouteConfigurationChange
        | other -> OtherReason other

    /// <summary>
    /// What the unit's hardware side reports and the session claims, as the reading the shared offer is made from.
    /// </summary>
    /// <param name="session">What the session claims.</param>
    /// <param name="hardware">What the unit reports on its hardware side.</param>
    /// <returns>The reading: the hardware's rate and channels; the buffer and the latency in frames at that rate; no device number and no safety offset, which iOS has not.</returns>
    /// <remarks>
    /// The session's own rate is not used: in the simulator it says 48 000 Hz while the hardware runs at 44 100 Hz (docs/spikes/ios-audio-probe.md), and a client format at the session's rate makes the system convert, which ADR-0004 rule C forbids.
    /// </remarks>
    let reading session hardware =
        {
            DeviceId = 0u
            NominalRate = hardware.Hertz
            OutputChannels = hardware.ChannelCount
            BufferFrames = int (round (session.BufferSeconds * hardware.Hertz))
            LatencyFrames = int (round (session.LatencySeconds * hardware.Hertz))
            SafetyOffsetFrames = 0
            Alive = true
        }

    /// <summary>
    /// Whether what the hardware reports now is what the device was granted.
    /// </summary>
    /// <param name="granted">The format granted.</param>
    /// <param name="hardware">What the unit reports now.</param>
    /// <returns>True when the rate is the granted rate and the hardware has at least the granted channels.</returns>
    let suits granted hardware =
        int (round hardware.Hertz) = granted.GrantedRate && hardware.ChannelCount >= granted.GrantedChannels

    /// <summary>
    /// What the port's host is told of an event of the backend's account.
    /// </summary>
    /// <param name="session">What the session claimed when the device was opened.</param>
    /// <param name="event">The event.</param>
    /// <returns>The port's event, or nothing for an event that is the account of a refused call or of a callback still inside the source and has no case in the port.</returns>
    /// <remarks>
    /// An interruption and its end are the port's two events; a route change that keeps the format is RouteChanged; one that leaves it is FormatChanged with what the device would offer now, for the host to rebuild its boundary; a route that cannot be read and a loss or reset of the media services are DeviceRemoved, since the system has undone or lost the device; a source that threw is CallbackFaulted. A refused start or stop is told by the fault of the call and by the state.
    /// </remarks>
    let portEvent session event =
        match event with
        | SessionWasInterrupted -> Some DeviceEvent.InterruptionBegan
        | InterruptionHasEnded _ -> Some DeviceEvent.InterruptionEnded
        | RouteChangedKeepingFormat _ -> Some DeviceEvent.RouteChanged
        | RouteChangedLeavingFormat(_, now) -> Some(DeviceEvent.FormatChanged(Offer.destination (reading session now)))
        | RouteUnreadable _
        | MediaServicesWereLost
        | MediaServicesWereReset -> Some DeviceEvent.DeviceRemoved
        | CallbackThrew(exceptionType, message) -> Some(DeviceEvent.CallbackFaulted(exceptionType, message))
        | StartWasRefused _
        | StopWasRefused _
        | CallbackWasStillInside -> None

    /// <summary>
    /// What the session reports of the latency of the output.
    /// </summary>
    /// <param name="session">What the session claimed when the device was opened.</param>
    /// <returns>The figures the session gives, in seconds, each with what it covers: the IO buffer duration is the buffer, the output latency is the device's; a figure that is zero or not a finite number is left out, since the session then says nothing; nothing reported when no figure is left.</returns>
    /// <remarks>
    /// A reading made once, at opening. The session reports no safety offset, and the seam reads no figure of the unit's own, so there is none to add.
    /// </remarks>
    let latency session =
        let figures =
            [ Covers.Buffer, session.BufferSeconds; Covers.Device, session.LatencySeconds ]
            |> List.filter (fun (_, seconds) -> System.Double.IsFinite seconds && seconds > 0.0)
            |> List.map (fun (covers, seconds) -> { Covers = covers; Amount = InSeconds seconds })

        match Latency.create figures with
        | Ok latency -> LatencyReported latency
        | Error _ -> LatencyNotReported
