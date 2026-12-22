namespace Fonia.Resample

open System

/// <summary>
/// Why a block cannot be converted.
/// </summary>
type ConvertFault =
    | OutputTooShort of needed: int * lent: int
    | WorkspaceForAnotherPlan
    | StreamForAnotherPlan

/// <summary>
/// What a conversion remembers from one block to the next: the inputs the filter still needs and where the next output
/// stands.
/// </summary>
/// <remarks>
/// The history array is made for the state and never written afterwards, and nothing mutable is reachable from it: two
/// continuations from one state are independent.
/// </remarks>
[<NoEquality; NoComparison>]
type Stream =
    private
        {
            /// The last 2T - 1 inputs before the next block, zeros before the start of the signal.
            History: float32 array
            /// The index of the input at the centre of the next output, relative to the start of the next block.
            Ahead: int
            /// The phase of the next output, from 0 to one less than the up factor.
            Phase: int
        }

/// <summary>
/// The storage a conversion works in, lent by the caller and holding nothing between calls.
/// </summary>
/// <remarks>
/// It is written inside a call and read by nothing outside it; one workspace serves one call at a time.
/// </remarks>
[<NoEquality; NoComparison>]
type Workspace =
    private
        {
            /// The history first, then the chunk.
            Work: float32 array
        }

/// <summary>
/// The constants of a conversion that the recursive writers pass on.
/// </summary>
[<Struct>]
type private Shape =
    {
        /// The latency T in input samples, half the length of a row.
        Taps: int
        /// The up factor.
        Up: int
        /// The down factor.
        Down: int
    }

module Stream =

    /// <summary>
    /// The state of a conversion that has seen no input.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The state: a history of zeros, the first output due at the first input.</returns>
    let start plan =
        { History = Array.zeroCreate (max 0 (2 * Plan.latency plan - 1))
          Ahead = 0
          Phase = 0 }

module Workspace =

    let private chunkLength = 1024

    /// <summary>
    /// Makes the workspace for a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>A workspace that holds a history and a chunk of 1024 inputs.</returns>
    let make plan =
        { Work = Array.zeroCreate (max 0 (2 * Plan.latency plan - 1) + chunkLength) }

    /// <summary>
    /// The number of inputs a call takes into the workspace at a time.
    /// </summary>
    /// <returns>The chunk length.</returns>
    let chunk () = chunkLength

module Conversion =

    /// <summary>
    /// How many outputs a block of a given length completes.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="stream">The state before the block.</param>
    /// <param name="inputLength">The number of inputs in the block.</param>
    /// <returns>The count: the outputs whose centre input, plus the latency, lies within the block.</returns>
    /// <remarks>
    /// With a the input of the next output relative to the block and r its phase, an output with k further outputs before
    /// it has its centre at a + (r + k down) / up, and is complete when that plus T is below the block's length B + T + a + 1;
    /// the count of such k is ((B + 1) up - 1 - r) / down + 1 for B = length - 1 - T - a, and none when B is negative.
    /// </remarks>
    let outputCount plan stream inputLength =
        let taps = Plan.latency plan

        match taps with
        | 0 -> inputLength
        | _ ->
            let slack = inputLength - 1 - taps - stream.Ahead

            match slack < 0 with
            | true -> 0
            | false ->
                int (((int64 slack + 1L) * int64 (Plan.upFactor plan) - 1L - int64 stream.Phase) / int64 (Plan.downFactor plan) + 1L)

    /// <summary>
    /// Writes the outputs a chunk completes.
    /// </summary>
    /// <param name="table">The polyphase table.</param>
    /// <param name="work">The history and the chunk.</param>
    /// <param name="output">The block lent for the outputs.</param>
    /// <param name="shape">The latency, the up factor and the down factor.</param>
    /// <param name="limit">The last centre, relative to the chunk, whose output is complete.</param>
    /// <param name="written">The outputs written so far.</param>
    /// <param name="ahead">The centre of the next output, relative to the chunk.</param>
    /// <param name="phase">The phase of the next output.</param>
    /// <returns>The outputs written, the centre and the phase of the next output.</returns>
    [<TailCall>]
    let rec private emit (table: ReadOnlySpan<float32>) (work: ReadOnlySpan<float32>) (output: Span<float32>) shape limit written ahead phase =
        match ahead <= limit with
        | false -> struct (written, ahead, phase)
        | true ->
            let { Taps = taps; Up = up; Down = down } = shape
            let width = 2 * taps
            output[written] <- float32 (Lanes.vector (table.Slice(phase * width, width)) (work.Slice(taps + ahead, width)))
            let advanced = phase + down
            emit table work output shape limit (written + 1) (ahead + advanced / up) (advanced % up)

    /// <summary>
    /// Converts an input in chunks that fit the workspace.
    /// </summary>
    /// <param name="table">The polyphase table.</param>
    /// <param name="work">The workspace's storage: the history first, the chunk after it.</param>
    /// <param name="input">The input.</param>
    /// <param name="output">The block lent for the outputs.</param>
    /// <param name="shape">The latency, the up factor and the down factor.</param>
    /// <param name="offset">The index in the input of the next chunk.</param>
    /// <param name="written">The outputs written so far.</param>
    /// <param name="ahead">The centre of the next output, relative to the next chunk.</param>
    /// <param name="phase">The phase of the next output.</param>
    /// <returns>The outputs written, the centre relative to the end of the input and the phase of the next output.</returns>
    /// <remarks>
    /// After a chunk the last 2T - 1 entries of the workspace are moved to its start, so the next chunk sees them as
    /// history, which is what a cut of the input there would leave.
    /// </remarks>
    [<TailCall>]
    let rec private chunks (table: ReadOnlySpan<float32>) (work: float32 array) (input: ReadOnlySpan<float32>) (output: Span<float32>) shape offset written ahead phase =
        match offset < input.Length with
        | false -> struct (written, ahead, phase)
        | true ->
            let { Taps = taps } = shape
            let history = 2 * taps - 1
            let size = min (Workspace.chunk ()) (input.Length - offset)
            input.Slice(offset, size).CopyTo(Span(work, history, size))

            let struct (written', ahead', phase') =
                emit table (ReadOnlySpan work) output shape (size - 1 - taps) written ahead phase

            Span(work, size, history).CopyTo(Span(work, 0, history))
            chunks table work input output shape (offset + size) written' (ahead' - size) phase'

    /// <summary>
    /// Converts a block: writes the outputs it completes into the block lent and returns the state after it.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The storage lent for the call.</param>
    /// <param name="stream">The state before the block, which is not changed.</param>
    /// <param name="input">The block of inputs, of any length, empty included.</param>
    /// <param name="output">The block lent for the outputs, as long as `outputCount` says, or longer.</param>
    /// <returns>The state after the block, or why the call was refused; nothing is written when it is refused.</returns>
    /// <remarks>
    /// Any cut of one input into blocks writes the same outputs, bit for bit. The one allocation of a call is the history
    /// of the state it returns; the identity and an empty block allocate nothing.
    /// </remarks>
    let step plan workspace stream (input: ReadOnlySpan<float32>) (output: Span<float32>) =
        let taps = Plan.latency plan
        let needed = outputCount plan stream input.Length

        match taps with
        | 0 when needed > output.Length -> Error(OutputTooShort(needed, output.Length))
        | 0 ->
            input.CopyTo output
            Ok stream
        | _ when Array.length stream.History <> 2 * taps - 1 -> Error StreamForAnotherPlan
        | _ when Array.length workspace.Work <> 2 * taps - 1 + Workspace.chunk () -> Error WorkspaceForAnotherPlan
        | _ when needed > output.Length -> Error(OutputTooShort(needed, output.Length))
        | _ when input.Length = 0 -> Ok stream
        | _ ->
            let history = 2 * taps - 1
            ReadOnlySpan(stream.History).CopyTo(Span(workspace.Work, 0, history))

            let struct (_, ahead, phase) =
                chunks
                    (Plan.table plan).Span
                    workspace.Work
                    input
                    output
                    { Taps = taps
                      Up = Plan.upFactor plan
                      Down = Plan.downFactor plan }
                    0
                    0
                    stream.Ahead
                    stream.Phase

            Ok
                { History = Span(workspace.Work, 0, history).ToArray()
                  Ahead = ahead
                  Phase = phase }

    /// <summary>
    /// A whole signal at the plan's output rate, from its first sample.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="input">The samples at the input rate.</param>
    /// <returns>A new array of as many samples as cover the same time, rounded up, the first at the time of the input's first.</returns>
    /// <remarks>The signal is followed by as much silence as the filter looks ahead, and the output is made to the length the step states, so the step has no block to refuse.</remarks>
    let whole plan input =
        let padded = Array.append input (Array.create (Plan.latency plan) 0.0f)
        let start = Stream.start plan
        let output = Array.zeroCreate (outputCount plan start padded.Length)
        step plan (Workspace.make plan) start (ReadOnlySpan padded) (Span output) |> ignore
        output
