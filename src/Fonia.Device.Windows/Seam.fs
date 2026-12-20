namespace Fonia.Device.Windows

/// <summary>
/// The calls the backend makes of the system, named for the failure that reports them.
/// </summary>
type Call =
    | ReadEndpoint
    | ActivateClient
    | CheckFormat
    | InitialiseClient
    | MakeEvent
    | BindEvent
    | ReadBufferSize
    | ReadStreamLatency
    | OpenRenderClient
    | StartClient
    | StopClient
    | ResetClient
    | CloseEvent
    | EnterThread
    | WaitForEvent
    | ReadPadding
    | TakeBuffer
    | GiveBuffer

module Call =

    /// <summary>
    /// The name the system gives the call, as the port reports it in a refusal.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The interface and method, or the function, of the system that the call makes.</returns>
    let name call =
        match call with
        | ReadEndpoint -> "IMMDeviceEnumerator::GetDefaultAudioEndpoint"
        | ActivateClient -> "IMMDevice::Activate"
        | CheckFormat -> "IAudioClient::IsFormatSupported"
        | InitialiseClient -> "IAudioClient::Initialize"
        | MakeEvent -> "CreateEventW"
        | BindEvent -> "IAudioClient::SetEventHandle"
        | ReadBufferSize -> "IAudioClient::GetBufferSize"
        | ReadStreamLatency -> "IAudioClient::GetStreamLatency"
        | OpenRenderClient -> "IAudioClient::GetService"
        | StartClient -> "IAudioClient::Start"
        | StopClient -> "IAudioClient::Stop"
        | ResetClient -> "IAudioClient::Reset"
        | CloseEvent -> "CloseHandle"
        | EnterThread -> "AvSetMmThreadCharacteristicsW"
        | WaitForEvent -> "WaitForSingleObject"
        | ReadPadding -> "IAudioClient::GetCurrentPadding"
        | TakeBuffer -> "IAudioRenderClient::GetBuffer"
        | GiveBuffer -> "IAudioRenderClient::ReleaseBuffer"

    /// <summary>
    /// The library the call goes through, which is the one that is missing when the system says the library is absent.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The file name of the library: the COM library for every call made through an interface, the kernel library for events and waiting, the multimedia scheduler's library for entering the thread.</returns>
    let library call =
        match call with
        | ReadEndpoint
        | ActivateClient
        | CheckFormat
        | InitialiseClient
        | BindEvent
        | ReadBufferSize
        | ReadStreamLatency
        | OpenRenderClient
        | StartClient
        | StopClient
        | ResetClient
        | ReadPadding
        | TakeBuffer
        | GiveBuffer -> "ole32.dll"
        | MakeEvent
        | CloseEvent
        | WaitForEvent -> "kernel32.dll"
        | EnterThread -> "avrt.dll"

/// <summary>
/// What a call of the system came to when it did not succeed.
/// </summary>
type Outcome =
    | LibraryAbsent
    | Returned of code: Hresult
    | Win32Error of code: int
    | FormatDamaged of fault: FormatFault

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
/// What the system reports of the default render endpoint: the properties the backend reads.
/// </summary>
type EndpointReading =
    {
        /// The endpoint's identifier string.
        EndpointId: string
        /// The shared-mode mix format of the endpoint.
        Mix: MixFormat
        /// The default device period in units of a hundred nanoseconds.
        DefaultPeriod: int64
        /// The minimum device period in units of a hundred nanoseconds.
        MinimumPeriod: int64
    }

/// <summary>
/// The system's calls that a turn of the render loop makes, closed over the interface pointers and the event of one stream, so that nothing is looked up and nothing allocated in a turn.
/// </summary>
/// <remarks>
/// A code is the raw number the system returned, zero or positive for success and negative for failure; the data a call returns goes with it as a struct pair, which allocates nothing.
/// </remarks>
[<NoEquality; NoComparison>]
type Stream =
    {
        /// Waits for the stream's event for at most the milliseconds given; the system's own answer: 0 signalled, 128 abandoned, 258 timed out, minus one failed.
        Wait: int -> int
        /// Reads the frames queued in the buffer and not yet played: the code and the count.
        Padding: unit -> struct (int * int)
        /// Takes the part of the buffer to fill, for a count of frames: the code and the address of the first sample.
        Take: int -> struct (int * nativeint)
        /// Gives the buffer back with the frames written and the flags (2 for silent): the code.
        Give: int -> int -> int
        /// Signals the event, so that a waiting loop wakes.
        Wake: unit -> unit
        /// Lets go of the render client.
        Release: unit -> unit
    }

/// <summary>
/// What entering the render thread gave: how to leave, and whether the multimedia scheduler refused it.
/// </summary>
type ThreadScope =
    {
        /// Reverts the scheduler's characteristics and uninitialises COM on the thread.
        Leave: unit -> unit
        /// The Win32 error when the thread could not be given the scheduler's characteristics; the thread plays all the same.
        Refused: int option
    }

/// <summary>
/// A thread the system made for the loop.
/// </summary>
type Worker =
    {
        /// Waits at most the milliseconds given for the thread to end: whether it did.
        Join: int -> bool
    }

/// <summary>
/// The system's calls as a record of functions: the seam at which the real libraries, or a fake, are put.
/// </summary>
/// <remarks>
/// The real record is made by `System.real` over `DllImport` and the interface tables of COM; a test makes another that answers what it is told. A handle is the system's pointer or handle as a plain number. Every call that is not in a turn of the loop answers a `Result`; the calls of a turn are in `Stream`.
/// </remarks>
[<NoEquality; NoComparison>]
type SystemCalls =
    {
        /// Reads the default render endpoint: its id, its mix format and its periods.
        Read: unit -> Result<EndpointReading, Failure>
        /// Activates an audio client on the default render endpoint.
        Activate: unit -> Result<nativeint, Failure>
        /// Asks whether the client takes the format in shared mode exactly as it stands.
        Supports: nativeint -> MixFormat -> Result<unit, Failure>
        /// Initialises the client in shared mode, event driven, with the format and a buffer duration in units of a hundred nanoseconds.
        Initialise: nativeint -> MixFormat -> int64 -> Result<unit, Failure>
        /// Makes an auto-reset event, not signalled.
        MakeEvent: unit -> Result<nativeint, Failure>
        /// Gives the client the event it signals when the buffer needs data.
        BindEvent: nativeint -> nativeint -> Result<unit, Failure>
        /// Reads the size of the client's buffer in frames.
        BufferFrames: nativeint -> Result<int, Failure>
        /// Reads the stream's latency in units of a hundred nanoseconds.
        StreamLatency: nativeint -> Result<int64, Failure>
        /// Gets the render client of an initialised client with the event, and makes the calls of a turn.
        OpenStream: nativeint -> nativeint -> Result<Stream, Failure>
        /// Starts the client.
        Start: nativeint -> Result<unit, Failure>
        /// Stops the client.
        Stop: nativeint -> Result<unit, Failure>
        /// Resets a stopped client, which flushes the buffer.
        Reset: nativeint -> Result<unit, Failure>
        /// Lets go of the client.
        ReleaseClient: nativeint -> unit
        /// Closes the event.
        CloseEvent: nativeint -> Result<unit, Failure>
        /// Prepares the calling thread to play: COM, and the multimedia scheduler's characteristics for it.
        Enter: unit -> Result<ThreadScope, Failure>
        /// Runs a function on a thread of its own.
        Spawn: (unit -> unit) -> Worker
    }
