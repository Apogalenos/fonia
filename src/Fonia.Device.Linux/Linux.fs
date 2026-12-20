namespace Fonia.Device.Linux

open Fonia.Device

/// <summary>
/// An open device on whichever interface answered.
/// </summary>
[<NoEquality; NoComparison>]
type Backend =
    | OnPulse of device: PulseDevice
    | OnAlsa of device: AlsaDevice

/// <summary>
/// Why no interface of Linux answered, and what each one said.
/// </summary>
type NothingAnswered =
    {
        /// Why the PulseAudio client interface did not open.
        PulseFault: OpenFault
        /// Why ALSA did not open.
        AlsaFault: AlsaOpenFault
    }

module Linux =

    /// <summary>
    /// Opens a device on the first interface that answers: the PulseAudio client interface, served by PulseAudio and by PipeWire, and when no server answers, ALSA.
    /// </summary>
    /// <param name="pulse">The PulseAudio client library's calls.</param>
    /// <param name="alsa">ALSA's calls.</param>
    /// <param name="alsaName">The ALSA PCM to open when the server does not answer.</param>
    /// <param name="preferred">The rate the host's render specification names, for an ALSA device that has a range of rates.</param>
    /// <param name="buffering">How much to buffer.</param>
    /// <param name="request">The request for the format.</param>
    /// <returns>The device and the interface it is on, or what each interface said.</returns>
    /// <remarks>
    /// Wiring belongs to the host (Golden Point 3): the selector takes the two sets of calls, which the host gives it as `PulseSystem.calls` and `AlsaSystem.calls`, and a test gives it fakes.
    /// </remarks>
    let openDevice pulse alsa alsaName preferred buffering request =
        match Pulse.openDevice pulse buffering request with
        | Ok device -> Ok(OnPulse device)
        | Error pulseFault ->
            match Alsa.openDevice alsa alsaName preferred buffering request with
            | Ok device -> Ok(OnAlsa device)
            | Error alsaFault -> Error { PulseFault = pulseFault; AlsaFault = alsaFault }

    /// <summary>
    /// The fault of the port that stands for what no interface answered.
    /// </summary>
    /// <param name="alsaName">The ALSA PCM that was tried.</param>
    /// <param name="nothing">What each interface said.</param>
    /// <returns>That both are absent, naming what was looked for; otherwise the refusal of the first interface that was present, the PulseAudio client interface before ALSA.</returns>
    let faultOf alsaName nothing =
        let alsa = Alsa.faultOf alsaName nothing.AlsaFault

        match Pulse.faultOf nothing.PulseFault with
        | SystemAbsent lookedFor ->
            match alsa with
            | SystemAbsent alsoLookedFor -> SystemAbsent $"{lookedFor}; {alsoLookedFor}"
            | other -> other
        | other -> other

    /// <summary>
    /// The port of a device, whichever interface it is on.
    /// </summary>
    /// <param name="backend">The device.</param>
    /// <returns>The port.</returns>
    let port backend =
        match backend with
        | OnPulse device -> device.Port
        | OnAlsa device -> device.AlsaPort

    /// <summary>
    /// Stops what plays and releases the device, whichever interface it is on.
    /// </summary>
    /// <param name="backend">The device.</param>
    /// <returns>Unit, or the failure of the interface's own release, as text.</returns>
    let close backend =
        match backend with
        | OnPulse device -> device.Close() |> Result.mapError (fun failure -> $"%A{failure}")
        | OnAlsa device -> device.AlsaClose() |> Result.mapError (fun failure -> $"%A{failure}")
