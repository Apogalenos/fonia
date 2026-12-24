namespace Fonia

open System
open System.Runtime.InteropServices
open Fonia.Output
open Fonia.Place
open Fonia.Device
open Fonia.Device.CoreAudio

/// <summary>
/// Why no device of the running system was opened.
/// </summary>
type BackendFault =
    | NoBackendForThisSystem of system: string
    | CoreAudioRefused of refused: OpenFault
    | LinuxRefused of nothingAnswered: Fonia.Device.Linux.NothingAnswered
    | WindowsRefused of refused: Fonia.Device.Windows.OpenFault
    | PlatformRefused of platform: string * reason: string

/// <summary>
/// A device opened for playing: the port, the frames the sound has been played so far, and the call that releases it.
/// </summary>
[<NoEquality; NoComparison>]
type OpenedDevice =
    {
        /// The port, of the channels the engine renders: the one channel is spread by the backend.
        Playing: IDevice
        /// The frames of sound the device has taken so far.
        FramesPlayed: unit -> int64
        /// Reads the level of every channel of the device itself, from any thread.
        Levels: unit -> OutputLevels
        /// The host's check for a change the system does not tell, called about once a second while a sound plays; nothing for a backend whose system tells itself.
        Poll: unit -> unit
        /// Releases the device; total and idempotent.
        Release: unit -> unit
    }

/// <summary>
/// How a system's default output device is opened: one function, so that a platform is one more value.
/// </summary>
[<NoEquality; NoComparison>]
type Backend =
    {
        /// Opens the default output device for a request.
        Open: Request -> Result<OpenedDevice, BackendFault>
    }

/// <summary>
/// A device opened for placed sound: the device's own channels, not one spread channel, and the call that releases it.
/// </summary>
[<NoEquality; NoComparison>]
type OpenedChannels =
    {
        /// The port, of every channel the device was granted.
        Channels: IDevice
        /// The layout the system states for the channels, or nothing for the standard layout of their count.
        Stated: Layout option
        /// Releases the device; total and idempotent.
        Free: unit -> unit
    }

/// <summary>
/// How a system's default output device is opened for placed sound.
/// </summary>
[<NoEquality; NoComparison>]
type PlacedBackend =
    {
        /// Opens the default output device, with its natural channels, for a request.
        OpenPlaced: Request -> Result<OpenedChannels, BackendFault>
    }

module Backends =
    /// <summary>
    /// The backend of macOS: an audio queue on the default output, with one channel spread to every channel of the device.
    /// </summary>
    /// <param name="level">The factor every sample is multiplied by; one for a user's own play.</param>
    /// <returns>The backend.</returns>
    let coreAudio level =
        { Open =
            fun request ->
                CoreAudioDevice.openDefault request
                |> Result.mapError CoreAudioRefused
                |> Result.map (fun opened ->
                    let observed, levels = Metering.observed opened.Port
                    let spread = Spread.oneChannel level { opened with Port = observed }

                    { Playing = spread.Port
                      FramesPlayed = fun () -> (spread.Counts()).FramesGiven
                      Levels = levels
                      Poll = ignore
                      Release = fun () -> spread.Close() |> ignore }) }

    let coreAudioPlaced =
        { OpenPlaced =
            fun request ->
                CoreAudioDevice.openDefault request
                |> Result.mapError CoreAudioRefused
                |> Result.map (fun opened ->
                    { Channels = opened.Port
                      Stated = None
                      Free = fun () -> opened.Close() |> ignore }) }

    /// <summary>
    /// The backend of Linux over a set of system calls: the PulseAudio client interface, served by PulseAudio and by PipeWire, and ALSA when no server answers, with one channel spread to every channel of the device.
    /// </summary>
    /// <param name="pulse">The PulseAudio client library's calls: the real ones, or a fake.</param>
    /// <param name="alsa">ALSA's calls: the real ones, or a fake.</param>
    /// <param name="preferred">The rate in hertz an ALSA device with a range of rates is offered at; a rate above its highest is its highest.</param>
    /// <param name="level">The factor every sample is multiplied by; one for a user's own play.</param>
    /// <returns>The backend.</returns>
    /// <remarks>
    /// ALSA is asked for its `default` device; either is asked to hold as much sound ahead as the request says, and its own buffering when it says nothing. The device keeps no count of the frames it took, so the spread counts the frames the source gave. Releasing closes whichever interface answered.
    /// </remarks>
    let linuxOver pulse alsa preferred level =
        { Open =
            fun request ->
                Fonia.Device.Linux.Linux.openDevice pulse alsa "default" preferred (Fonia.Device.Linux.Buffering.ofRequest request.AskedAhead) request
                |> Result.mapError LinuxRefused
                |> Result.map (fun opened ->
                    let observed, levels = Metering.observed (Fonia.Device.Linux.Linux.port opened)
                    let spread, played = Spread.oneChannelCounted level observed

                    { Playing = spread
                      FramesPlayed = played
                      Levels = levels
                      Poll = ignore
                      Release = fun () -> Fonia.Device.Linux.Linux.close opened |> ignore }) }

    /// <summary>
    /// The backend of Linux: the system's own PulseAudio and ALSA libraries, called through the interface that answers.
    /// </summary>
    /// <param name="level">The factor every sample is multiplied by; one for a user's own play.</param>
    /// <returns>The backend.</returns>
    /// <remarks>
    /// The library prefers no rate (it supports any, and a verified rate is never written as a literal): a server gives its own, and an ALSA device with a range of rates is offered at its highest, since the engine is made for the rate the device grants.
    /// </remarks>
    let linux level =
        linuxOver Fonia.Device.Linux.PulseSystem.calls Fonia.Device.Linux.AlsaSystem.calls Int32.MaxValue level

    /// <summary>
    /// The placed backend of Linux over a set of system calls: the device's own channels, not one spread channel.
    /// </summary>
    /// <param name="pulse">The PulseAudio client library's calls: the real ones, or a fake.</param>
    /// <param name="alsa">ALSA's calls: the real ones, or a fake.</param>
    /// <param name="preferred">The rate in hertz an ALSA device with a range of rates is offered at; a rate above its highest is its highest.</param>
    /// <returns>The placed backend.</returns>
    let linuxPlacedOver pulse alsa preferred =
        { OpenPlaced =
            fun request ->
                Fonia.Device.Linux.Linux.openDevice pulse alsa "default" preferred (Fonia.Device.Linux.Buffering.ofRequest request.AskedAhead) request
                |> Result.mapError LinuxRefused
                |> Result.map (fun opened ->
                    { Channels = Fonia.Device.Linux.Linux.port opened
                      Stated = None
                      Free = fun () -> Fonia.Device.Linux.Linux.close opened |> ignore }) }

    let linuxPlaced =
        linuxPlacedOver Fonia.Device.Linux.PulseSystem.calls Fonia.Device.Linux.AlsaSystem.calls Int32.MaxValue

    /// <summary>
    /// The backend of Windows over a set of system calls: the default render endpoint in shared mode, with one channel spread to every channel of the endpoint.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="level">The factor every sample is multiplied by; one for a user's own play.</param>
    /// <returns>The backend.</returns>
    /// <remarks>
    /// The spread counts the frames the source gave, which is what is read. WASAPI tells a stream that its endpoint was invalidated but not that the default endpoint or its format changed: the backend's own poll reads the endpoint again, and `Poll` hands it to the host, which calls it about once a second while a sound plays (`Playing.run`), so a change ends the playing with the device's state.
    /// </remarks>
    let windowsOver calls level =
        { Open =
            fun request ->
                Fonia.Device.Windows.WindowsDevice.openWith calls request
                |> Result.mapError WindowsRefused
                |> Result.map (fun opened ->
                    let observed, levels = Metering.observed opened.Device
                    let spread, played = Spread.oneChannelCounted level observed

                    { Playing = spread
                      FramesPlayed = played
                      Levels = levels
                      Poll = opened.Poll
                      Release = fun () -> opened.Close() |> ignore }) }

    /// <summary>
    /// The backend of Windows: WASAPI through the system's own libraries.
    /// </summary>
    /// <param name="level">The factor every sample is multiplied by; one for a user's own play.</param>
    /// <returns>The backend.</returns>
    let windows level =
        windowsOver Fonia.Device.Windows.System.real level

    /// <summary>
    /// The placed backend of Windows over a set of system calls: the endpoint's own channels, not one spread channel.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <returns>The placed backend.</returns>
    /// <remarks>
    /// An endpoint of eight channels is stated as the standard 7.1 layout of the Windows channel mask; any other count takes its standard layout from the channels.
    /// </remarks>
    let windowsPlacedOver calls =
        { OpenPlaced =
            fun request ->
                Fonia.Device.Windows.WindowsDevice.openWith calls request
                |> Result.mapError WindowsRefused
                |> Result.map (fun opened ->
                    let stated =
                        match opened.Device.Granted.GrantedChannels with
                        | 8 -> StandardLayout.sevenPointOneWindows |> Result.toOption
                        | _ -> None

                    { Channels = opened.Device
                      Stated = stated
                      Free = fun () -> opened.Close() |> ignore }) }

    let windowsPlaced =
        windowsPlacedOver Fonia.Device.Windows.System.real

    /// <summary>
    /// A backend of a simulated device that makes no sound: it takes every block asked at once and counts them as played.
    /// </summary>
    /// <param name="rate">The rate it offers and grants, in hertz.</param>
    /// <returns>The backend, offering one channel.</returns>
    /// <remarks>
    /// For the examples and the tests that must not make sound or need an audio device: it is chosen by the environment variable FONIA_DEVICE set to simulated: and a rate.
    /// </remarks>
    let simulatedAt rate =
        { Open =
            fun request ->
                let script =
                    { Offer =
                        { RatesOffered = OnlyRate rate
                          NaturalRate = rate
                          ChannelsOffered = 1
                          NaturalChannels = 1
                          EncodingsOffered = [ FloatingPoint32 ]
                          NaturalEncoding = FloatingPoint32 }
                      Blocks = List.replicate 4000 512
                      Driving = OnOwnThread
                      Presence = Stays
                      Acceptance = AcceptsFormat }

                match SimulatedDevice.create script request with
                | Ok simulation ->
                    let observed, levels = Metering.observed simulation.Device

                    Ok
                        { Playing = observed
                          FramesPlayed = fun () -> (simulation.Heard()).BlocksAsked |> List.sumBy int64
                          Levels = levels
                          Poll = ignore
                          Release = ignore }
                | Error fault -> Error(PlatformRefused("simulated", DeviceFault.describe fault)) }

    /// <summary>
    /// The rate of a simulated device named by the environment variable: the word simulated, a colon and the rate in hertz.
    /// </summary>
    /// <param name="text">The value of FONIA_DEVICE, or nothing.</param>
    /// <returns>The rate, or nothing when the text names no simulated device.</returns>
    let (|Simulated|_|) text =
        let found = System.Text.RegularExpressions.Regex.Match(string text, "^simulated:([1-9][0-9]{0,6})$")

        match found.Success with
        | true -> Some(Int32.Parse found.Groups[1].Value)
        | false -> None

    /// <summary>
    /// The rate and the channels of a simulated device named by the environment variable: the word simulated, a colon, the rate in hertz and optionally a colon and the channels.
    /// </summary>
    /// <param name="text">The value of FONIA_DEVICE, or nothing.</param>
    /// <returns>The rate and the channels, one when none is named; nothing when the text names no simulated device.</returns>
    let (|SimulatedWith|_|) text =
        let found = System.Text.RegularExpressions.Regex.Match(string text, "^simulated:([1-9][0-9]{0,6})(?::([1-9][0-9]{0,2}))?$")

        match found.Success with
        | true ->
            let rate = Int32.Parse found.Groups[1].Value

            let channels =
                match found.Groups[2].Value with
                | "" -> 1
                | digits -> Int32.Parse digits

            Some(rate, channels)
        | false -> None

    /// <summary>
    /// A placed backend of a simulated device that makes no sound: it takes every block asked at once.
    /// </summary>
    /// <param name="rate">The rate it offers and grants, in hertz.</param>
    /// <param name="channels">The channels it offers.</param>
    /// <returns>The placed backend.</returns>
    let placedSimulatedAt rate channels =
        { OpenPlaced =
            fun request ->
                let script =
                    { Offer =
                        { RatesOffered = OnlyRate rate
                          NaturalRate = rate
                          ChannelsOffered = channels
                          NaturalChannels = channels
                          EncodingsOffered = [ FloatingPoint32 ]
                          NaturalEncoding = FloatingPoint32 }
                      Blocks = List.replicate 4000 512
                      Driving = OnOwnThread
                      Presence = Stays
                      Acceptance = AcceptsFormat }

                match SimulatedDevice.create script request with
                | Ok simulation ->
                    Ok
                        { Channels = simulation.Device
                          Stated = None
                          Free = ignore }
                | Error fault -> Error(PlatformRefused("simulated", DeviceFault.describe fault)) }

    /// <summary>
    /// The backend of the running system.
    /// </summary>
    /// <param name="level">The factor every sample is multiplied by.</param>
    /// <returns>The simulated backend at the rate named when FONIA_DEVICE is simulated: followed by the rate in hertz; the backend of macOS on macOS, of Linux on Linux, of Windows on Windows; on any other system a backend whose opening is the typed fault NoBackendForThisSystem, until that platform's case is added here.</returns>
    /// <remarks>
    /// Adding a platform is one case of `BackendFault` (or the general `PlatformRefused`), one project reference and one line in this match. The browser and the phones cannot be referenced from a desktop build: their heads are projects of their own that reference `Fonia.Play`, make their `Backend` value and call `Playing.score` and `Playing.sound` with it.
    /// </remarks>
    let forThisSystem level =
        match Environment.GetEnvironmentVariable "FONIA_DEVICE" with
        | Simulated rate -> simulatedAt rate
        | _ ->
            match OperatingSystem.IsMacOS(), OperatingSystem.IsLinux(), OperatingSystem.IsWindows() with
            | true, _, _ -> coreAudio level
            | _, true, _ -> linux level
            | _, _, true -> windows level
            | false, false, false -> { Open = fun _ -> Error(NoBackendForThisSystem RuntimeInformation.OSDescription) }

    /// <summary>
    /// The placed backend of the running system.
    /// </summary>
    /// <returns>The simulated one when FONIA_DEVICE names one; the system's device with its own channels otherwise.</returns>
    let placedForThisSystem () =
        match Environment.GetEnvironmentVariable "FONIA_DEVICE" with
        | SimulatedWith(rate, channels) -> placedSimulatedAt rate channels
        | _ ->
            match OperatingSystem.IsMacOS(), OperatingSystem.IsLinux(), OperatingSystem.IsWindows() with
            | true, _, _ -> coreAudioPlaced
            | _, true, _ -> linuxPlaced
            | _, _, true -> windowsPlaced
            | false, false, false -> { OpenPlaced = fun _ -> Error(NoBackendForThisSystem RuntimeInformation.OSDescription) }
