namespace Fonia.Device.CoreAudio

open Fonia.Device

/// <summary>
/// The shape of the render callback of an output unit: the context, the action flags, the time stamp, the bus, the frames asked for and the list of buffers to fill; it answers a status, zero for success.
/// </summary>
type RenderCallback = delegate of nativeint * nativeint * nativeint * uint32 * uint32 * nativeint -> int

/// <summary>
/// The shape of the listener of a property of an audio object: the object, the number of addresses, the addresses and the context; it answers a status.
/// </summary>
type PropertyListener = delegate of uint32 * uint32 * nativeint * nativeint -> int

/// <summary>
/// The shape of the function an audio queue calls when it has done with a buffer: the context, the queue and the buffer.
/// </summary>
type BufferReturned = delegate of nativeint * nativeint * nativeint -> unit

/// <summary>
/// The calls the backend makes of the system, named for the failure that reports them.
/// </summary>
type Call =
    | ReadDefaultOutput
    | NewQueue
    | AllocateBuffer
    | EnqueueBuffer
    | StartQueue
    | StopQueue
    | DisposeQueue
    | AddListener
    | RemoveListener

module Call =

    /// <summary>
    /// The name of the system function a call is made through, as the headers write it.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <returns>The function's name.</returns>
    let name call =
        match call with
        | ReadDefaultOutput -> "AudioObjectGetPropertyData"
        | NewQueue -> "AudioQueueNewOutput"
        | AllocateBuffer -> "AudioQueueAllocateBuffer"
        | EnqueueBuffer -> "AudioQueueEnqueueBufferWithParameters"
        | StartQueue -> "AudioQueueStart"
        | StopQueue -> "AudioQueueStop"
        | DisposeQueue -> "AudioQueueDispose"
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
        | NewQueue
        | AllocateBuffer
        | EnqueueBuffer
        | StartQueue
        | StopQueue
        | DisposeQueue -> "AudioToolbox"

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
    | WatchFormat of stream: uint32

/// <summary>
/// The system's calls as a record of functions: the seam at which the real frameworks, or a fake, are put.
/// </summary>
/// <remarks>
/// The real record is made by `System.real` over `DllImport`; a test makes another that answers what it is told and
/// calls the delegates itself, from a thread of its own. A handle is the system's reference to the queue or to a buffer of it, a plain number here. The two calls made for every buffer answer numbers in a struct, since a result would be an allocation.
/// </remarks>
[<NoEquality; NoComparison>]
type SystemCalls =
    {
        /// Reads the default output device's properties.
        Read: unit -> Result<DeviceReading, Failure>
        /// Makes an output queue on the default output device for float32, interleaved, at the rate in hertz and with the channels, that gives each buffer back to the function when it has played it.
        New: float -> int -> BufferReturned -> Result<nativeint, Failure>
        /// Makes a buffer of a number of bytes for a queue; it lives as long as the queue.
        Allocate: nativeint -> int -> Result<nativeint, Failure>
        /// Hands a buffer to a queue, to be played after the last one handed over, or no sooner than a sample time of the queue when one is given that is a number: the status, and the sample time it begins at.
        Enqueue: nativeint -> nativeint -> float -> struct (int * float)
        /// The sample time of the queue that is heard now: the status, and the time.
        Now: nativeint -> struct (int * float)
        /// Starts the queue: buffers are played and given back from then on, on a thread of the system's.
        Start: nativeint -> Result<unit, Failure>
        /// Stops the queue at once and drops what it holds.
        Stop: nativeint -> Result<unit, Failure>
        /// Disposes the queue and its buffers.
        Dispose: nativeint -> Result<unit, Failure>
        /// The means to run a thread that makes sound ahead of ordinary ones, for the milliseconds of sound it makes in a turn.
        Urgency: float -> Urgency
        /// Adds a listener on a property.
        Listen: Watch -> PropertyListener -> Result<unit, Failure>
        /// Removes a listener from a property.
        Unlisten: Watch -> PropertyListener -> Result<unit, Failure>
    }

/// <summary>
/// The physical format of one output stream of a device: what the hardware itself takes.
/// </summary>
type StreamFormat =
    {
        /// The stream's identifier.
        StreamNumber: uint32
        /// The four characters of the format, `lpcm` for plain samples.
        FormatCode: string
        /// Whether the samples are floating numbers.
        FloatingNumbers: bool
        /// The channels of a frame of the stream.
        StreamChannels: int
        /// The bits of a sample.
        SampleBits: int
    }

/// <summary>
/// A codec of High Definition Audio as the registry of the system lists it.
/// </summary>
type Codec =
    {
        /// Where the registry places it: the device, the function and the codec's address.
        CodecLocation: string
        /// Its vendor identification: the maker in the upper sixteen bits, the device in the lower.
        CodecNumber: uint32
    }

/// <summary>
/// The system's reads for describing the output, each on its own so that one the system refuses costs one detail only.
/// </summary>
/// <remarks>
/// The real record is made by `System.description`; a test makes another that answers what it is told.
/// </remarks>
[<NoEquality; NoComparison>]
type DescriptionCalls =
    {
        /// The identifier of the default output device; zero when there is none.
        DefaultDevice: unit -> Result<uint32, Failure>
        /// The device's name.
        NameOf: uint32 -> string option
        /// The device's maker.
        MakerOf: uint32 -> string option
        /// The device's persistent identifier.
        IdentifierOf: uint32 -> string option
        /// The four characters of the way the device is connected, as a number.
        TransportOf: uint32 -> uint32 option
        /// The nominal rate in hertz.
        RateOf: uint32 -> float option
        /// The channels of the output streams, summed.
        ChannelsOf: uint32 -> int option
        /// The size of the buffer in frames.
        BufferOf: uint32 -> int option
        /// The latency in frames, output scope.
        LatencyOf: uint32 -> int option
        /// The safety offset in frames, output scope.
        SafetyOffsetOf: uint32 -> int option
        /// The physical formats of the output streams.
        StreamsOf: uint32 -> StreamFormat list
        /// The codecs of the computer.
        Codecs: unit -> Codec list
        /// Adds a listener on a property.
        ListenTo: Watch -> PropertyListener -> Result<unit, Failure>
        /// Removes a listener from a property.
        UnlistenFrom: Watch -> PropertyListener -> Result<unit, Failure>
    }
