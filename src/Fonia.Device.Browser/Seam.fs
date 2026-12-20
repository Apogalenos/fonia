namespace Fonia.Device.Browser

open System.Threading.Tasks

/// <summary>
/// Why the page could not give what the backend asked of it.
/// </summary>
type PageFault =
    | AudioNotAvailable
    | WorkletNotAvailable
    | ContextRefused of reason: string
    | ModuleRefused of reason: string
    | NodeRefused of reason: string
    | ShapeRefused of fault: ShapeFault
    | PageRefused of reason: string

/// <summary>
/// What a browser says a context is doing.
/// </summary>
type ContextState =
    | Suspended
    | Running
    | Held
    | Closed

/// <summary>
/// The frames' way into the worklet, for one delivery: five functions on a ring the page holds.
/// </summary>
[<NoEquality; NoComparison>]
type Sink =
    {
        /// The worklet's read index, as the page last saw it.
        ReadIndex: unit -> int
        /// The count of quanta the worklet could not fill from the ring, as the page last saw it.
        Underruns: unit -> int
        /// Copies samples from an array into the ring's storage at a sample position; the copy is the page's, and the array is the caller's again when the call returns.
        CopyIn: int -> float32[] -> int -> int -> unit
        /// Whether the worklet reported an error: the browser then silences the node for good.
        Failed: unit -> bool
        /// Publishes the new write index, so that the worklet may read what was copied before it.
        Publish: int -> unit
        /// Disconnects the node and drops the ring.
        Release: unit -> Task
    }

/// <summary>
/// An audio context the page made, with what the browser says of it.
/// </summary>
[<NoEquality; NoComparison>]
type PageContext =
    {
        /// The context's own rate in hertz.
        Rate: int
        /// The context's base latency in seconds.
        BaseLatency: float
        /// The most channels the destination takes.
        MaxChannels: int
        /// The context's output latency in seconds, which is zero until it runs.
        OutputLatency: unit -> float
        /// The context's state now.
        State: unit -> ContextState
        /// Asks the browser to resume the context; the task ends with the state the browser answered.
        Resume: unit -> Task<ContextState>
        /// Loads the worklet and connects a node that drains a ring of the shape, by the delivery.
        Attach: Delivery -> RingShape -> Task<Result<Sink, PageFault>>
        /// Closes the context.
        Close: unit -> Task
    }

/// <summary>
/// What the backend asks of the page: whether it is cross-origin isolated, and a context.
/// </summary>
[<NoEquality; NoComparison>]
type Page =
    {
        /// Whether a shared buffer may be shared with the worklet.
        Isolated: unit -> bool
        /// Makes a context at the browser's own rate.
        Create: unit -> Result<PageContext, PageFault>
    }
