namespace Fonia.Device.Ios

open Fonia.Device.CoreAudio

/// <summary>
/// The calls the backend makes of the system, named for the failure that reports them.
/// </summary>
type IosCall =
    | ActivateSession
    | DeactivateSession
    | ReadSession
    | ObserveSession
    | UnobserveSession
    | NewUnit
    | InitialiseUnit
    | ReadHardware
    | UninitialiseUnit
    | SetClientFormat
    | SetRenderCallback
    | StartUnit
    | StopUnit
    | DisposeUnit

/// <summary>
/// What a call of the system came to when it did not succeed.
/// </summary>
type IosOutcome =
    | LibraryAbsent
    | UnitRefused of status: Status
    | SessionRefused of code: int

/// <summary>
/// A failed call of the system and what it came to.
/// </summary>
type IosFailure =
    {
        /// The call that failed.
        Call: IosCall
        /// What it came to.
        Cause: IosOutcome
    }

/// <summary>
/// The category the audio session is put in before it is activated.
/// </summary>
/// <remarks>
/// To be chosen (ADR-0004, open: mixing with other applications' audio, the silent switch, background playback). The backend's default is the conservative one, Ambient: it is recalled, not verified, that it mixes with other audio and follows the silent switch.
/// </remarks>
type SessionCategory =
    | Ambient
    | SoloAmbient
    | Playback

/// <summary>
/// What the audio session claims of the output.
/// </summary>
type SessionReading =
    {
        /// The sample rate the session claims, in hertz; in the simulator it is not the hardware's.
        ClaimedRate: float
        /// The session's buffer duration in seconds.
        BufferSeconds: float
        /// The output latency the session reports, in seconds.
        LatencySeconds: float
        /// The output channels the session reports.
        OutputChannels: int
        /// The name of the output of the current route.
        Route: string
    }

/// <summary>
/// What the output unit reports on its hardware side once it is initialised: the rate and the channels the hardware runs at.
/// </summary>
type HardwareReading =
    {
        /// The rate in hertz.
        Hertz: float
        /// The channels.
        ChannelCount: int
    }

/// <summary>
/// Why the route of the audio changed, as the session says.
/// </summary>
type RouteChangeReason =
    | UnknownReason
    | NewDeviceAvailable
    | OldDeviceUnavailable
    | CategoryChange
    | Override
    | WakeFromSleep
    | NoSuitableRouteForCategory
    | RouteConfigurationChange
    | OtherReason of code: int

/// <summary>
/// What the session tells the application, as a value.
/// </summary>
type SessionNotification =
    | SessionInterruptionBegan
    | SessionInterruptionEnded of mayResume: bool
    | SessionRouteChanged of reason: RouteChangeReason
    | MediaServicesLost
    | MediaServicesReset

/// <summary>
/// The system's calls as a record of functions: the seam at which the real session and unit, or a fake, are put.
/// </summary>
/// <remarks>
/// The real record is made over AudioToolbox and the audio session; a test makes another that answers what it is told and calls the callback and the observer itself. A handle is the system's instance of the output unit, a plain number here.
/// </remarks>
[<NoEquality; NoComparison>]
type IosCalls =
    {
        /// Puts the session in the category and activates it.
        Activate: SessionCategory -> Result<unit, IosFailure>
        /// Deactivates the session.
        Deactivate: unit -> Result<unit, IosFailure>
        /// Reads what the session claims.
        ReadSession: unit -> Result<SessionReading, IosFailure>
        /// Asks the session to tell the function what it announces from now on, on a thread of the system's.
        Observe: (SessionNotification -> unit) -> Result<unit, IosFailure>
        /// Takes the observation away.
        Unobserve: unit -> Result<unit, IosFailure>
        /// Makes an instance of the RemoteIO output unit.
        New: unit -> Result<nativeint, IosFailure>
        /// Initialises the unit.
        Initialise: nativeint -> Result<unit, IosFailure>
        /// Reads the rate and channels of the unit's hardware side; the unit must be initialised.
        ReadHardware: nativeint -> Result<HardwareReading, IosFailure>
        /// Uninitialises the unit.
        Uninitialise: nativeint -> Result<unit, IosFailure>
        /// Sets the client format of the unit: float32, interleaved, at the rate in hertz and with the channels.
        SetFormat: nativeint -> float -> int -> Result<unit, IosFailure>
        /// Sets the render callback of the unit.
        SetCallback: nativeint -> RenderCallback -> Result<unit, IosFailure>
        /// Starts the unit: the callback is called from then on, on a thread of the system's.
        Start: nativeint -> Result<unit, IosFailure>
        /// Stops the unit.
        Stop: nativeint -> Result<unit, IosFailure>
        /// Disposes the instance.
        Dispose: nativeint -> Result<unit, IosFailure>
    }
