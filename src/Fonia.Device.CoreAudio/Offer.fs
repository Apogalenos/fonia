namespace Fonia.Device.CoreAudio

open Fonia.Output
open Fonia.Device

/// <summary>
/// What happened to a device or to a call of the system, as the backend tells it with the failure itself: the account the tools read, of which the port's events are a part.
/// </summary>
type SystemEvent =
    | DefaultOutputChanged of now: uint32
    | RateChanged of hertz: float
    | DeviceNotAlive
    | DeviceUnreadable of failure: Failure
    | StartRefused of failure: Failure
    | StopRefused of failure: Failure
    | CallbackStillInside
    | HandingRefused of failure: Failure
    | CallbackFaulted of exceptionType: string * message: string

module Offer =

    /// <summary>
    /// What a device offers, from what the system reports of it.
    /// </summary>
    /// <param name="reading">What the system reports.</param>
    /// <returns>One rate, the device's nominal rate; up to its output channels, two when it has at least two; float32 only.</returns>
    /// <remarks>
    /// The system's own converters would take any rate and format of the client (the probe, docs/spikes/core-audio-probe.md); Fonia does not use them (ADR-0004 rules C, E and F): the engine is made for the device's rate and the unit is handed float32.
    /// </remarks>
    let destination reading =
        let rate = int (round reading.NominalRate)

        {
            RatesOffered = OnlyRate rate
            NaturalRate = rate
            ChannelsOffered = reading.OutputChannels
            NaturalChannels = min 2 reading.OutputChannels
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }

    /// <summary>
    /// What a later reading of the default output device means to a device opened on an earlier one.
    /// </summary>
    /// <param name="opened">What the device was opened on.</param>
    /// <param name="now">What the system reports now.</param>
    /// <returns>The event, or nothing when the device is the same, alive and at the same rate.</returns>
    let change opened now =
        match now with
        | Error failure -> Some(DeviceUnreadable failure)
        | Ok reading when reading.DeviceId <> opened.DeviceId -> Some(DefaultOutputChanged reading.DeviceId)
        | Ok reading when not reading.Alive -> Some DeviceNotAlive
        | Ok reading when int (round reading.NominalRate) <> int (round opened.NominalRate) -> Some(RateChanged reading.NominalRate)
        | Ok _ -> None

    /// <summary>
    /// What the port's host is told of an event of the system.
    /// </summary>
    /// <param name="now">What the system reported when the event was found.</param>
    /// <param name="event">The event.</param>
    /// <returns>The port's event, or nothing for an event that is the backend's own account of a refused call and has no place in the port.</returns>
    /// <remarks>
    /// A change of the default device is DefaultOutputChanged; a change of the rate is FormatChanged with the destination the device reports now; a device that is no longer alive or cannot be read, or whose queue takes no more buffers, is DeviceRemoved; a source that threw is CallbackFaulted. A refused start or stop and a callback still inside the source are told by the failure to the tools, and the port gives the host their effect in its state and its faults.
    /// </remarks>
    let portEvent now event =
        match event with
        | DefaultOutputChanged _ -> Some Fonia.Device.DeviceEvent.DefaultOutputChanged
        | RateChanged _ ->
            match now with
            | Ok reading -> Some(Fonia.Device.DeviceEvent.FormatChanged(destination reading))
            | Error _ -> None
        | DeviceNotAlive
        | DeviceUnreadable _
        | HandingRefused _ -> Some Fonia.Device.DeviceEvent.DeviceRemoved
        | CallbackFaulted(exceptionType, message) -> Some(Fonia.Device.DeviceEvent.CallbackFaulted(exceptionType, message))
        | StartRefused _
        | StopRefused _
        | CallbackStillInside -> None

    /// <summary>
    /// What the system reports of the latency of the device it opened.
    /// </summary>
    /// <param name="queued">The frames handed over and not yet heard, or zero before the device plays.</param>
    /// <param name="reading">What the system reported when the device was opened.</param>
    /// <returns>The figures the system gives, each with what it covers: the device's buffer, its latency and its safety offset in frames, then what waits in the queue before those, so that the whole is what is handed over and not yet heard; a figure of zero is left out, since the system then says nothing; nothing reported when no figure is left.</returns>
    /// <remarks>
    /// The first three are properties of the device (kAudioDevicePropertyBufferFrameSize, kAudioDevicePropertyLatency and kAudioDevicePropertySafetyOffset, output scope). They are a reading made once, at opening: the device is opened on its own buffer size and does not change it. The device is always opened with these read, so the answer is never "not yet known".
    /// </remarks>
    let latency queued reading =
        let waiting = queued - reading.BufferFrames - reading.LatencyFrames - reading.SafetyOffsetFrames

        let figures =
            [ Covers.Buffer, reading.BufferFrames
              Covers.Device, reading.LatencyFrames
              Covers.SafetyOffset, reading.SafetyOffsetFrames
              Covers.Queue, waiting ]
            |> List.filter (fun (_, frames) -> frames > 0)
            |> List.map (fun (covers, frames) -> { Covers = covers; Amount = InFrames frames })

        match Latency.create figures with
        | Ok latency -> LatencyReported latency
        | Error _ -> LatencyNotReported
