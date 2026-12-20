namespace Fonia.Device.CoreAudio

/// <summary>
/// The shape of the render callback of an output unit: the context, the action flags, the time stamp, the bus, the frames asked for and the list of buffers to fill; it answers a status, zero for success.
/// </summary>
type RenderCallback = delegate of nativeint * nativeint * nativeint * uint32 * uint32 * nativeint -> int

/// <summary>
/// The shape of the listener of a property of an audio object: the object, the number of addresses, the addresses and the context; it answers a status.
/// </summary>
type PropertyListener = delegate of uint32 * uint32 * nativeint * nativeint -> int

/// <summary>
/// The calls the backend makes of the system, named for the failure that reports them.
/// </summary>
type Call =
    | ReadDefaultOutput
    | NewUnit
    | SetClientFormat
    | SetRenderCallback
    | InitialiseUnit
    | StartUnit
    | StopUnit
    | UninitialiseUnit
    | DisposeUnit
    | AddListener
    | RemoveListener

module Call =

    /// <summary>
    /// The name of the system function a call is made through, as the headers write it.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name; the two property settings of the unit say which property.</returns>
    let name call =
        match call with
        | ReadDefaultOutput -> "AudioObjectGetPropertyData"
        | NewUnit -> "AudioComponentInstanceNew"
        | SetClientFormat -> "AudioUnitSetProperty(StreamFormat)"
        | SetRenderCallback -> "AudioUnitSetProperty(SetRenderCallback)"
        | InitialiseUnit -> "AudioUnitInitialize"
        | StartUnit -> "AudioOutputUnitStart"
        | StopUnit -> "AudioOutputUnitStop"
        | UninitialiseUnit -> "AudioUnitUninitialize"
        | DisposeUnit -> "AudioComponentInstanceDispose"
        | AddListener -> "AudioObjectAddPropertyListener"
        | RemoveListener -> "AudioObjectRemovePropertyListener"

    /// <summary>
    /// The framework a call is made through.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The name of the framework.</returns>
    /// <remarks>
    /// Both frameworks are part of macOS and are always present: an outcome of FrameworkAbsent cannot occur on a Mac that runs this code, and is told as the port's SystemAbsent only because the seam can say it.
    /// </remarks>
    let framework call =
        match call with
        | ReadDefaultOutput
        | AddListener
        | RemoveListener -> "CoreAudio"
        | NewUnit
        | SetClientFormat
        | SetRenderCallback
        | InitialiseUnit
        | StartUnit
        | StopUnit
        | UninitialiseUnit
        | DisposeUnit -> "AudioToolbox"

/// <summary>
/// What a call of the system came to when it did not succeed.
/// </summary>
type Outcome =
    | FrameworkAbsent
    | Returned of status: Status

/// <summary>
/// A failed call of the system and what it came to.
/// </summary>
type Failure =
    {
        /// The call that failed.
        FailedCall: Call
        /// What it came to.
        Outcome: Outcome
    }

/// <summary>
/// What the system reports of the default output device: the properties the backend reads.
/// </summary>
type DeviceReading =
    {
        /// The device's identifier.
        DeviceId: uint32
        /// The nominal rate in hertz.
        NominalRate: float
        /// The channels of the device's output streams, summed.
        OutputChannels: int
        /// The size of the device's buffer in frames.
        BufferFrames: int
        /// The device's latency in frames, output scope.
        LatencyFrames: int
        /// The device's safety offset in frames, output scope.
        SafetyOffsetFrames: int
        /// Whether the device is alive.
        Alive: bool
    }

/// <summary>
/// What a listener is placed on.
/// </summary>
type Watch =
    | WatchDefaultOutput
    | WatchAlive of device: uint32
    | WatchRate of device: uint32

/// <summary>
/// The system's calls as a record of functions: the seam at which the real frameworks, or a fake, are put.
/// </summary>
/// <remarks>
/// The real record is made by `System.real` over `DllImport`; a test makes another that answers what it is told and
/// calls the delegates itself, from a thread of its own. A handle is the system's instance of the output unit, a plain number here.
/// </remarks>
[<NoEquality; NoComparison>]
type SystemCalls =
    {
        /// Reads the default output device's properties.
        Read: unit -> Result<DeviceReading, Failure>
        /// Makes an instance of the default output unit.
        New: unit -> Result<nativeint, Failure>
        /// Sets the client format of the unit: float32, interleaved, at the rate in hertz and with the channels.
        SetFormat: nativeint -> float -> int -> Result<unit, Failure>
        /// Sets the render callback of the unit.
        SetCallback: nativeint -> RenderCallback -> Result<unit, Failure>
        /// Initialises the unit.
        Initialise: nativeint -> Result<unit, Failure>
        /// Starts the unit: the callback is called from then on, on a thread of the system's.
        Start: nativeint -> Result<unit, Failure>
        /// Stops the unit.
        Stop: nativeint -> Result<unit, Failure>
        /// Uninitialises the unit.
        Uninitialise: nativeint -> Result<unit, Failure>
        /// Disposes the instance.
        Dispose: nativeint -> Result<unit, Failure>
        /// Adds a listener on a property.
        Listen: Watch -> PropertyListener -> Result<unit, Failure>
        /// Removes a listener from a property.
        Unlisten: Watch -> PropertyListener -> Result<unit, Failure>
    }
