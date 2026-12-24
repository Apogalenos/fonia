namespace Fonia.Device.Linux

open Fonia.Device

/// <summary>
/// The calls the backend makes of the library, named for the failure that reports them.
/// </summary>
type Call =
    | Connect
    | ReadServer
    | ReadSink
    | OpenStream
    | CloseStream
    | Disconnect
    | ReadLatency

/// <summary>
/// What a call of the system came to when it did not succeed.
/// </summary>
type Outcome =
    | LibraryAbsent of name: string
    | Returned of status: PulseStatus
    | NoAnswer
    | Unreadable of what: string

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
/// What happened to the connection or the stream that the backend did not ask for, or what a call of it could not do.
/// </summary>
/// <remarks>
/// The first nine come from the library's notification callbacks, on the library's own thread, and may be raised at any time while a device is open; the last two are the backend's own findings.
/// </remarks>
type DeviceEvent =
    | ContextFailed of status: PulseStatus
    | ContextTerminated
    | StreamFailed of status: PulseStatus
    | StreamTerminated
    | StreamKilled
    | StreamMoved of device: string
    | StreamSuspended
    | StreamResumed
    | StreamUnderflow
    | StartRefused of failure: Failure
    | StopRefused of failure: Failure

/// <summary>
/// A connection to a server: the threaded main loop and the context made on it, two handles the system lent.
/// </summary>
type Connection =
    {
        /// The threaded main loop.
        Loop: nativeint
        /// The context.
        Context: nativeint
        /// What the system's callbacks need to stay alive for as long as the connection is open.
        ConnectionHolds: obj
        /// What is told of the connection and of its streams: the function the connection was made with.
        Notify: DeviceEvent -> unit
    }

/// <summary>
/// What a server says of itself.
/// </summary>
type ServerReading =
    {
        /// The server's name, for example `pulseaudio` or `PulseAudio (on PipeWire 1.0.5)`.
        ServerName: string
        /// The server's version.
        ServerVersion: string
        /// The protocol version the server speaks.
        ProtocolVersion: int
        /// The name of its default sink, which a server with none set leaves empty.
        DefaultSinkName: string
    }

/// <summary>
/// What a server says of a sink: the sample specification the backend asks a stream to take.
/// </summary>
type SinkReading =
    {
        /// The sink's name.
        SinkName: string
        /// The sink's rate in hertz.
        SinkRate: int
        /// The sink's channels.
        SinkChannels: int
    }

/// <summary>
/// What a sound server says of its default sink for describing the output.
/// </summary>
type DescribedSink =
    {
        /// The sink's name.
        DescribedName: string option
        /// The sink's own description.
        DescribedDescription: string option
        /// The format of the sink's samples, as the library numbers it.
        DescribedFormat: int
        /// The sink's rate in hertz.
        DescribedRate: int
        /// The sink's channels.
        DescribedChannels: int
        /// The device.description property of the sink.
        DescribedDeviceDescription: string option
        /// The device.vendor.name property of the sink.
        DescribedDeviceVendor: string option
        /// The device.bus property of the sink.
        DescribedDeviceBus: string option
        /// The device.form_factor property of the sink.
        DescribedDeviceFormFactor: string option
        /// The alsa.card property of the sink.
        DescribedAlsaCard: string option
    }

/// <summary>
/// The buffer attributes asked for a playback stream, in bytes; nothing asked leaves the server's default.
/// </summary>
type BufferAsk =
    {
        /// The target length of the buffer.
        TargetBytes: int option
        /// The smallest request the server makes of the stream.
        MinRequestBytes: int option
    }

/// <summary>
/// What a playback stream is asked for: float32 samples, interleaved, at a rate and a channel count.
/// </summary>
type StreamAsk =
    {
        /// The rate in hertz.
        StreamRate: int
        /// The channels.
        StreamChannels: int
        /// The buffer attributes.
        StreamBuffer: BufferAsk
    }

/// <summary>
/// The buffer attributes the server granted a stream, in bytes.
/// </summary>
type BufferGranted =
    {
        /// The most the buffer holds.
        MaxLength: int
        /// The length the server keeps the buffer at.
        TargetLength: int
        /// What it holds before playing starts.
        PreBuffer: int
        /// The smallest request the server makes.
        MinRequest: int
    }

/// <summary>
/// A playback stream the system made, with what it granted.
/// </summary>
type OpenedStream =
    {
        /// The stream's handle.
        Stream: nativeint
        /// The name of the sink the stream plays on.
        StreamDevice: string
        /// The rate the server gave the stream.
        SpecRate: int
        /// The channels the server gave the stream.
        SpecChannels: int
        /// The buffer attributes granted.
        StreamGranted: BufferGranted
        /// What the system's callbacks need to stay alive for as long as the stream is open.
        Holds: obj
    }

/// <summary>
/// What the server said when asked for the latency of a playing stream.
/// </summary>
/// <remarks>
/// The server answers only once it has sent timing information for the stream, which with the timing flags set it does within a few milliseconds of the stream becoming ready; before that the library answers that there is no data. The figure is the library's own total (`pa_stream_get_latency`): what the stream holds that is not yet played, the sink's latency and the transport's.
/// </remarks>
type LatencyReading =
    | NoTimingYet
    | Microseconds of microseconds: int64
    | StreamReleased

/// <summary>
/// The system's calls as a record of functions: the seam at which the library, or a fake, is put.
/// </summary>
/// <remarks>
/// The real record is made by `PulseSystem.real` over `DllImport`; a test makes another that answers what it is told and calls the pull itself, from a thread of its own. Every failure is a value. The stream's pull is lent to `OpenStream`: from then on the system calls its `Fill` on a thread of its own with a span of exactly the frames the server asked for, until `CloseStream` has returned, which is the one moment after which it is not called again.
/// </remarks>
[<NoEquality; NoComparison>]
type SystemCalls =
    {
        /// Makes a threaded main loop and a context, connects it to the default server and waits until it is ready; the function is told of every later event.
        ConnectServer: (DeviceEvent -> unit) -> Result<Connection, Failure>
        /// Reads the server's name, version and default sink.
        ReadServerInfo: Connection -> Result<ServerReading, Failure>
        /// Reads a sink by name, the default one when the name is empty.
        ReadSinkInfo: Connection -> string -> Result<SinkReading, Failure>
        /// Makes a playback stream that takes the sink's rate and channels as they are, connects it and waits until it is ready; the server calls the pull from then on.
        OpenPlayback: Connection -> StreamAsk -> IFrameSource -> Result<OpenedStream, Failure>
        /// Silences and releases a stream; the pull is not called after it returns.
        ClosePlayback: Connection -> nativeint -> Result<unit, Failure>
        /// Disconnects the context and ends the main loop.
        DisconnectServer: Connection -> Result<unit, Failure>
        /// Reads the latency of a stream, but only while the function it is given says the device still holds that stream: the answer is made under the main loop's lock, where no release can run, so the stream is never read after it was freed.
        ReadStreamLatency: Connection -> OpenedStream -> (unit -> bool) -> Result<LatencyReading, Failure>
        /// The means to run the calling thread ahead of ordinary ones.
        Urgency: Urgency
    }

module DeviceEvent =

    /// <summary>
    /// Whether an event means that the device cannot play any more.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>True when the connection or the stream failed, ended, or was killed by the server.</returns>
    let endsDevice event =
        match event with
        | ContextFailed _
        | ContextTerminated
        | StreamFailed _
        | StreamTerminated
        | StreamKilled -> true
        | StreamMoved _
        | StreamSuspended
        | StreamResumed
        | StreamUnderflow
        | StartRefused _
        | StopRefused _ -> false
