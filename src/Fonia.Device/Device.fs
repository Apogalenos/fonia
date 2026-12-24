namespace Fonia.Device

open System
open Fonia.Output

/// <summary>
/// Where a device gets its samples: a function it calls, whenever it needs the next frames, with a span it lends.
/// </summary>
/// <remarks>
/// The one shape that serves both kinds of device. A pull device calls it from the callback its platform runs on a
/// thread of its own; a push device calls it from the write loop the backend runs inside its start. The source fills
/// the span from index zero and says how many frames it wrote; a device pads the rest with silence, so a source that
/// has less than was asked for needs no special case. A source allocates nothing, takes no lock and blocks on
/// nothing (ADR-0004 rule 2), but that a device that plays ahead may be made to wait while it has sound to spare (ADR-0023 rule 4). The span it lends holds the granted channels of each frame, interleaved, and the source says how many
/// whole frames it wrote; the format function runs after it (ADR-0016 rule 3).
/// </remarks>
type IFrameSource =
    /// <summary>Fills the span with the next frames of the stream, the granted channels of each frame in turn.</summary>
    /// <param name="target">The span lent for this call only; the source never keeps it.</param>
    /// <returns>The whole frames written from index zero, interleaved by channel, from zero to the span's length divided by the granted channels.</returns>
    abstract Fill: target: Span<float32> -> int

/// <summary>
/// What the system answered to a call that it refused: the name of the call and the number it returned.
/// </summary>
type SystemStatus =
    {
        /// The name of the system's call.
        Call: string
        /// The number the call returned: an OSStatus, an HRESULT, an errno or the like.
        Code: int
    }

/// <summary>
/// What a device is doing.
/// </summary>
/// <remarks>
/// WaitingForGesture: started, but the system does not yet allow sound; the source is not called. Interrupted: started, and the system holds the device for a while. Faulted: the source threw on the system's thread; the device is silent for good.
/// </remarks>
type DeviceState =
    | Stopped
    | Started
    | Gone
    | WaitingForGesture
    | Interrupted
    | Faulted of exceptionType: string * message: string

/// <summary>
/// Why a call on a device did not do what it was asked.
/// </summary>
type DeviceFault =
    | DeviceGone
    | FormatRefused of refused: Grant
    | AlreadyStarted
    | NotStarted
    | BlockLengthNegative of frames: int
    | SystemRefused of status: SystemStatus
    | SystemAbsent of name: string
    | DeviceFaulted of exceptionType: string * message: string

module DeviceFault =

    /// <summary>
    /// Says a fault in words, with the names of its case and of what it carries, without reflection.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The case's name and its payload where it has one.</returns>
    let describe fault =
        match fault with
        | DeviceGone -> "DeviceGone"
        | FormatRefused _ -> "FormatRefused"
        | AlreadyStarted -> "AlreadyStarted"
        | NotStarted -> "NotStarted"
        | BlockLengthNegative frames -> $"BlockLengthNegative {frames}"
        | SystemRefused status -> $"SystemRefused {status.Call} {status.Code}"
        | SystemAbsent name -> $"SystemAbsent {name}"
        | DeviceFaulted(exceptionType, message) -> $"DeviceFaulted {exceptionType}: {message}"

/// <summary>
/// What happened to a device that the host should know, taken in order through the port.
/// </summary>
/// <remarks>
/// A backend raises only those its system has. Each is delivered once.
/// </remarks>
type DeviceEvent =
    | DefaultOutputChanged
    | RouteChanged
    | FormatChanged of now: Destination
    | InterruptionBegan
    | InterruptionEnded
    | GestureGiven
    | DeviceRemoved
    | CallbackFaulted of exceptionType: string * message: string

/// <summary>
/// The device as a port (ADR-0004 rules 1 and J): the functions the core needs of whatever plays its samples.
/// </summary>
/// <remarks>
/// A backend returns one from a function, by an object expression, and the caller passes it as a value. Every
/// failure is a typed value; no call throws across the port.
/// </remarks>
type IDevice =
    /// <summary>What the device offers: the rates, the channels and the encodings it takes.</summary>
    abstract Offered: Destination
    /// <summary>The format the device was granted for the request it was opened with.</summary>
    abstract Granted: Grant
    /// <summary>What the device is doing now.</summary>
    /// <returns>The state.</returns>
    abstract State: unit -> DeviceState
    /// <summary>Starts the device, which then asks the source for frames in the granted format.</summary>
    /// <param name="source">Where the frames come from.</param>
    /// <returns>Unit, or the fault: already started, or the device is gone.</returns>
    abstract Start: source: IFrameSource -> Result<unit, DeviceFault>
    /// <summary>Stops the device; the source is not called again once this has returned.</summary>
    /// <returns>Unit, or the fault: not started, or the device is gone.</returns>
    abstract Stop: unit -> Result<unit, DeviceFault>
    /// <summary>Takes the events since the last call, oldest first.</summary>
    /// <returns>The events; each is delivered once.</returns>
    /// <remarks>The one stateful read of the port: what it returns it forgets. The cell behind it is the backend's, at the effect boundary.</remarks>
    abstract TakeEvents: unit -> DeviceEvent list
    /// <summary>What the device holds of the sound it was handed, now.</summary>
    /// <returns>That it plays as it asks, or what has been heard, what waits, how long it lasts and how often it ran out.</returns>
    /// <remarks>Read from any thread; it allocates nothing and waits for nothing.</remarks>
    abstract Ahead: unit -> Ahead
    /// <summary>The means of the device's platform to run a thread that makes sound for it ahead of ordinary threads.</summary>
    /// <param name="frames">The frames the thread makes in a turn, at the granted rate.</param>
    /// <returns>The means, for one thread; one that does nothing where the platform has none.</returns>
    abstract Urgency: frames: int -> Urgency
    /// <summary>What the system reports of the latency of this device now.</summary>
    /// <returns>The latency; never reported while the device waits for a gesture.</returns>
    abstract Latency: unit -> LatencyAnswer
