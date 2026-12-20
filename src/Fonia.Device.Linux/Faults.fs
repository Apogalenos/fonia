namespace Fonia.Device.Linux

open Fonia.Device

/// <summary>
/// What a failed call on an open device means for the device.
/// </summary>
type CallVerdict =
    | LosesDevice
    | RefusesCall of fault: DeviceFault

module Faults =

    /// <summary>
    /// The library function a PulseAudio call names.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name as libpulse exports it.</returns>
    let pulseCall call =
        match call with
        | Connect -> "pa_context_connect"
        | ReadServer -> "pa_context_get_server_info"
        | ReadSink -> "pa_context_get_sink_info_by_name"
        | OpenStream -> "pa_stream_connect_playback"
        | CloseStream -> "pa_stream_disconnect"
        | Disconnect -> "pa_context_disconnect"
        | ReadLatency -> "pa_stream_get_latency"

    /// <summary>
    /// The library function an ALSA call names.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name as libasound exports it.</returns>
    let alsaCall call =
        match call with
        | ProbeDevice -> "snd_pcm_open"
        | OpenPcm -> "snd_pcm_open"
        | SetParameters -> "snd_pcm_hw_params"
        | DropPcm -> "snd_pcm_drop"
        | ClosePcm -> "snd_pcm_close"

    /// <summary>
    /// Says a failed PulseAudio call in words.
    /// </summary>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>The call's function and the outcome's case with its status.</returns>
    let pulseText failure =
        match failure.Outcome with
        | LibraryAbsent name -> $"{pulseCall failure.FailedCall}: LibraryAbsent {name}"
        | Returned status -> $"{pulseCall failure.FailedCall}: Returned {PulseStatus.name status}"
        | NoAnswer -> $"{pulseCall failure.FailedCall}: NoAnswer"
        | Unreadable what -> $"{pulseCall failure.FailedCall}: Unreadable {what}"

    /// <summary>
    /// Says a failed ALSA call in words.
    /// </summary>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>The call's function and the outcome's case with its status.</returns>
    let alsaText failure =
        match failure.AlsaOutcome with
        | AlsaLibraryAbsent name -> $"{alsaCall failure.FailedAlsaCall}: AlsaLibraryAbsent {name}"
        | AlsaReturned status -> $"{alsaCall failure.FailedAlsaCall}: AlsaReturned {AlsaStatus.name status}"

    let serverName = "PulseAudio or PipeWire server"

    /// <summary>
    /// The fault a failed call gives while a PulseAudio device is being opened.
    /// </summary>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>An absent library or server, or a refused call with its name and code.</returns>
    let atPulseOpening failure =
        match failure.Outcome with
        | LibraryAbsent name -> SystemAbsent name
        | Returned status when PulseStatus.meansServerAbsent status -> SystemAbsent serverName
        | Returned status ->
            SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = PulseStatus.code status }
        | NoAnswer when failure.FailedCall = Connect -> SystemAbsent serverName
        | NoAnswer ->
            SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = PulseStatus.code Timeout }
        | Unreadable _ ->
            SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = -1 }

    /// <summary>
    /// What a failed call on an open PulseAudio device means for the device.
    /// </summary>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>That the device is lost when the server is absent, or that the call is refused with its fault.</returns>
    let onPulseCall failure =
        match failure.Outcome with
        | LibraryAbsent name -> RefusesCall(SystemAbsent name)
        | Returned status when PulseStatus.meansServerAbsent status -> LosesDevice
        | Returned status ->
            RefusesCall(SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = PulseStatus.code status })
        | NoAnswer ->
            RefusesCall(SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = PulseStatus.code Timeout })
        | Unreadable _ ->
            RefusesCall(SystemRefused { SystemStatus.Call = pulseCall failure.FailedCall; Code = -1 })

    /// <summary>
    /// The fault a failed call gives while an ALSA PCM is being opened.
    /// </summary>
    /// <param name="name">The PCM's name.</param>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>An absent library or PCM, or a refused call with its name and code.</returns>
    let atAlsaOpening name failure =
        match failure.AlsaOutcome with
        | AlsaLibraryAbsent library -> SystemAbsent library
        | AlsaReturned status when AlsaStatus.meansDeviceAbsent status -> SystemAbsent $"ALSA PCM {name}"
        | AlsaReturned status ->
            SystemRefused { SystemStatus.Call = alsaCall failure.FailedAlsaCall; Code = AlsaStatus.code status }

    /// <summary>
    /// What a failed call on an open ALSA PCM means for the device.
    /// </summary>
    /// <param name="failure">The failed call and what it came to.</param>
    /// <returns>That the device is lost when the PCM is absent, or that the call is refused with its fault.</returns>
    let onAlsaCall failure =
        match failure.AlsaOutcome with
        | AlsaLibraryAbsent library -> RefusesCall(SystemAbsent library)
        | AlsaReturned status when AlsaStatus.meansDeviceAbsent status -> LosesDevice
        | AlsaReturned status ->
            RefusesCall(SystemRefused { SystemStatus.Call = alsaCall failure.FailedAlsaCall; Code = AlsaStatus.code status })

    /// <summary>
    /// The device fault a verdict gives.
    /// </summary>
    /// <param name="verdict">The verdict.</param>
    /// <returns>Device gone when the device is lost, otherwise the refusal's own fault.</returns>
    let faultOf verdict =
        match verdict with
        | LosesDevice -> DeviceGone
        | RefusesCall fault -> fault
