namespace Fonia.Device.Android

open Fonia.Output

/// <summary>
/// The calls the backend makes of the system, named for the failure that reports them.
/// </summary>
/// <remarks>
/// The first four are the calls of AAudio's library. The last five are the calls the AudioTrack route makes: the minimum buffer it asks the class for, the builder's build, the track's play, its pause (a stop pauses and then flushes, and only the pause can be refused) and its release. A route reports the names of the calls it makes.
/// </remarks>
type Call =
    | OpenStream
    | StartStream
    | StopStream
    | CloseStream
    | MinimumBuffer
    | BuildTrack
    | PlayTrack
    | PauseTrack
    | ReleaseTrack

module Call =

    /// <summary>
    /// The name of the library's function a call stands for.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name in the NDK's header, or the member's name in the class android.media.AudioTrack.</returns>
    let name call =
        match call with
        | OpenStream -> "AAudioStreamBuilder_openStream"
        | StartStream -> "AAudioStream_requestStart"
        | StopStream -> "AAudioStream_requestStop"
        | CloseStream -> "AAudioStream_close"
        | MinimumBuffer -> "AudioTrack.getMinBufferSize"
        | BuildTrack -> "AudioTrack.Builder.build"
        | PlayTrack -> "AudioTrack.play"
        | PauseTrack -> "AudioTrack.pause"
        | ReleaseTrack -> "AudioTrack.release"


/// <summary>
/// What a call of the system came to when it did not succeed.
/// </summary>
type Outcome =
    | LibraryAbsent of library: string
    | ExportAbsent of export: string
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
/// The performance mode of a stream, asked for and granted.
/// </summary>
type Performance =
    | PerformanceNone
    | PowerSaving
    | LowLatency

/// <summary>
/// Whether a stream shares the device with the system's mixer or has it alone.
/// </summary>
type Sharing =
    | Shared
    | Exclusive

/// <summary>
/// What the backend asks of a stream: the three requests of the caller, which the system may meet or not, and the performance mode.
/// </summary>
type StreamAsk =
    {
        /// The rate, or the system's own.
        AskRate: RateRequest
        /// The channels, or the system's own.
        AskChannels: ChannelRequest
        /// The encoding, or the system's own.
        AskEncoding: EncodingRequest
        /// The performance mode the backend asks for.
        AskPerformance: Performance
    }

/// <summary>
/// What a stream reports once it is open: the grant of the system, not of the library.
/// </summary>
type StreamFacts =
    {
        /// The rate in hertz.
        StreamRate: int
        /// The channels.
        StreamChannels: int
        /// The encoding, or nothing when the system granted a format the library has no encoding for.
        StreamEncoding: SampleEncoding option
        /// The frames the device takes at a time.
        FramesPerBurst: int
        /// The size of the buffer now in use, in frames.
        BufferSize: int
        /// The most the buffer may grow to, in frames.
        BufferCapacity: int
        /// The performance mode granted.
        StreamPerformance: Performance
        /// The sharing mode granted.
        StreamSharing: Sharing
    }

/// <summary>
/// The system's calls as a record of functions: the seam at which the real library, or a fake, is put.
/// </summary>
/// <remarks>
/// The real record is made by `Interop.real` over `DllImport`; a test makes another that answers what it is told. A handle is the system's stream, a plain number here. The stream is written to by the backend's own thread: the system calls nothing back, so no function pointer crosses the seam (docs/spikes/android-audio-probe.md). Write answers the frames accepted, or a negative result code of the library; it is the one call of the loop and the one that allocates nothing.
/// </remarks>
[<NoEquality; NoComparison>]
type SystemCalls =
    {
        /// Builds and opens an output stream from what is asked.
        Open: StreamAsk -> Result<nativeint, Failure>
        /// Reads what an open stream was granted.
        Read: nativeint -> StreamFacts
        /// Starts the stream.
        Start: nativeint -> Result<unit, Failure>
        /// Writes frames from a buffer: the stream, the buffer, the byte at which the frames begin, the frames to write, the longest wait in nanoseconds.
        Write: nativeint -> byte[] -> int -> int -> int64 -> int
        /// Asks the stream to stop and waits until it has.
        Stop: nativeint -> Result<unit, Failure>
        /// Reads the count of the underruns the stream has had.
        UnderrunCount: nativeint -> int
        /// Sets the size of the buffer in frames; answers the size granted, or a negative result code.
        Resize: nativeint -> int -> int
        /// Closes the stream.
        Close: nativeint -> Result<unit, Failure>
        /// Raises the priority of the calling thread to the system's audio priority.
        Prioritise: unit -> unit
    }
