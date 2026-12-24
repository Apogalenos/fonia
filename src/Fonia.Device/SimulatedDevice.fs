namespace Fonia.Device

open System
open System.Threading
open System.Threading.Tasks
open Fonia.Primitives
open Fonia.Output

/// <summary>
/// On which thread a simulated device asks its source for the blocks of its script.
/// </summary>
type Driving =
    | OnCallersThread
    | OnOwnThread

/// <summary>
/// Whether, and when, a simulated device goes away.
/// </summary>
type Presence =
    | Stays
    | GoneBeforeStart
    | GoneAfter of blocks: int

/// <summary>
/// Whether a simulated device takes the format it was granted.
/// </summary>
type Acceptance =
    | AcceptsFormat
    | RefusesFormat

/// <summary>
/// What a simulated device does: what it offers, which blocks it asks for, on which thread and whether it stays.
/// </summary>
type Script =
    {
        /// What the device offers.
        Offer: Destination
        /// The number of frames of each block it asks for, in order; zero is a block of nothing.
        Blocks: int list
        /// The thread the blocks are asked on.
        Driving: Driving
        /// Whether, and when, the device goes away.
        Presence: Presence
        /// Whether the device takes the format granted.
        Acceptance: Acceptance
    }

/// <summary>
/// Everything a simulated device was handed and asked, over the runs that have ended.
/// </summary>
type Heard =
    {
        /// The bytes handed to the device, in the granted format, every block after the one before.
        HeardBytes: byte[]
        /// The frames asked for in each block.
        BlocksAsked: int list
        /// The frames the source gave in each block; the rest of the block was silence.
        FramesProvided: int list
    }

/// <summary>
/// A simulated device and the function that reads back what it heard.
/// </summary>
[<NoEquality; NoComparison>]
type Simulation =
    {
        /// The port.
        Device: IDevice
        /// What the device heard in the runs that have ended; the record is read back after a stop.
        Heard: unit -> Heard
    }

/// <summary>
/// What one run of a simulated device handed out and asked.
/// </summary>
type private Run =
    {
        /// The bytes handed, in the granted format.
        RunBytes: byte[]
        /// The frames asked in each block, in order.
        RunAsked: int list
        /// The frames the source gave in each block, in order.
        RunProvided: int list
        /// Whether the device went away at the end of the run.
        RunWentAway: bool
    }

/// <summary>
/// What a simulated device is doing: idle with the runs it has finished, or running one.
/// </summary>
type private Phase =
    | Idle of finished: Run list
    | Running of work: Task<Result<Run, DeviceFault>> * finished: Run list

module SimulatedDevice =

    /// <summary>
    /// The frames the stream held before a run: those asked in the runs before it.
    /// </summary>
    /// <param name="finished">The finished runs.</param>
    /// <returns>The frames.</returns>
    let private framesBefore finished =
        finished |> List.sumBy (fun run -> List.sum run.RunAsked)

    /// <summary>
    /// Asks a source for each block in turn, pads what it did not give with silence, and packs the block into the record at the stream's position.
    /// </summary>
    /// <param name="grant">The format granted.</param>
    /// <param name="source">Where the frames come from.</param>
    /// <param name="blocks">The frames of each block.</param>
    /// <param name="wentAway">Whether the device goes away when the blocks are done.</param>
    /// <param name="first">The position in the stream of the first frame.</param>
    /// <returns>What the run handed out and asked, or the format refused when the format function refuses a block the device sized.</returns>
    let private serve grant (source: IFrameSource) blocks wentAway first =
        let record = Array.zeroCreate<byte> (int (Frames.byteCount grant (List.sum blocks)))
        let channels = grant.GrantedChannels
        let scratch = Array.zeroCreate<float32> (List.fold max 0 blocks * channels)

        let rec go position written remaining asked provided =
            match remaining with
            | [] -> Ok(List.rev asked, List.rev provided)
            | frames :: rest ->
                let lent = Span<float32>(scratch, 0, frames * channels)
                let given = max 0 (min frames (source.Fill lent))
                lent.Slice(given * channels).Clear()
                let bytes = int (Frames.byteCount grant frames)

                match Frames.pack grant position (ReadOnlySpan<float32>(scratch, 0, frames * channels)) (Span<byte>(record, written, bytes)) with
                | Ok() -> go (position + uint64 frames * 1UL<sample>) (written + bytes) rest (frames :: asked) (given :: provided)
                | Error _ -> Error(FormatRefused grant)

        go (first * 1UL<sample>) 0 blocks [] []
        |> Result.map (fun (asked, provided) ->
            {
                RunBytes = record
                RunAsked = asked
                RunProvided = provided
                RunWentAway = wentAway
            })

    /// <summary>
    /// Whether a phase is a run that has ended by the device going away.
    /// </summary>
    /// <param name="phase">The phase.</param>
    /// <returns>True when the device is gone.</returns>
    let private isGone phase =
        match phase with
        | Running(work, _) when not work.IsCompleted -> false
        | Running(work, _) ->
            match work.Result with
            | Ok run -> run.RunWentAway
            | Error _ -> true
        | Idle _ -> false

    /// <summary>
    /// Opens a simulated device for a request.
    /// </summary>
    /// <param name="script">What the device does.</param>
    /// <param name="request">The request for the format.</param>
    /// <returns>The device and its record, or the refusal of the format or of a block of fewer than no frames.</returns>
    let create script request =
        let granted = Request.grant request script.Offer

        let blocksRun, wentAway =
            match script.Presence with
            | GoneAfter count -> List.truncate count script.Blocks, count <= List.length script.Blocks
            | Stays
            | GoneBeforeStart -> script.Blocks, false

        let cell = ref (Idle [])

        let swap before after =
            obj.ReferenceEquals(Interlocked.CompareExchange(&cell.contents, after, before), before)

        let rec start (source: IFrameSource) =
            match script.Presence, Volatile.Read(&cell.contents) with
            | GoneBeforeStart, _ -> Error DeviceGone
            | _, phase when isGone phase -> Error DeviceGone
            | _, Running _ -> Error AlreadyStarted
            | _, (Idle finished as phase) ->
                let work =
                    new Task<Result<Run, DeviceFault>>(
                        Func<Result<Run, DeviceFault>>(fun () -> serve granted source blocksRun wentAway (uint64 (framesBefore finished))),
                        TaskCreationOptions.LongRunning
                    )

                match swap phase (Running(work, finished)) with
                | false -> start source
                | true ->
                    match script.Driving with
                    | OnCallersThread -> work.RunSynchronously()
                    | OnOwnThread -> work.Start()

                    Ok()

        let rec stop () =
            match script.Presence, Volatile.Read(&cell.contents) with
            | GoneBeforeStart, _ -> Error DeviceGone
            | _, Idle _ -> Error NotStarted
            | _, (Running(work, finished) as phase) ->
                match work.Result with
                | Error fault -> Error fault
                | Ok run when run.RunWentAway -> Error DeviceGone
                | Ok run ->
                    match swap phase (Idle(run :: finished)) with
                    | true -> Ok()
                    | false -> stop ()

        let state () =
            match script.Presence, Volatile.Read(&cell.contents) with
            | GoneBeforeStart, _ -> Gone
            | _, phase when isGone phase -> Gone
            | _, Idle _ -> Stopped
            | _, Running _ -> Started

        let heard () =
            let runs =
                match Volatile.Read(&cell.contents) with
                | Idle finished -> List.rev finished
                | Running(work, finished) when work.IsCompleted ->
                    match work.Result with
                    | Ok run -> List.rev (run :: finished)
                    | Error _ -> List.rev finished
                | Running(_, finished) -> List.rev finished

            {
                HeardBytes = runs |> List.map _.RunBytes |> Array.concat
                BlocksAsked = runs |> List.collect _.RunAsked
                FramesProvided = runs |> List.collect _.RunProvided
            }

        match script.Acceptance, List.tryFind (fun frames -> frames < 0) script.Blocks with
        | _, Some frames -> Error(BlockLengthNegative frames)
        | RefusesFormat, None -> Error(FormatRefused granted)
        | AcceptsFormat, None when granted.GrantedChannels < 1 -> Error(FormatRefused granted)
        | AcceptsFormat, None ->
            Ok
                {
                    Device =
                        { new IDevice with
                            /// <summary>What the script offers.</summary>
                            member _.Offered = script.Offer
                            /// <summary>The grant of the request.</summary>
                            member _.Granted = granted
                            /// <summary>The state, derived from the phase and the script.</summary>
                            /// <returns>The state.</returns>
                            member _.State() = state ()
                            /// <summary>Starts the script's run, on the caller's thread or on a thread of its own.</summary>
                            /// <param name="source">Where the frames come from.</param>
                            /// <returns>Unit, or the fault.</returns>
                            member _.Start source = start source
                            /// <summary>Waits for the run to end and closes it.</summary>
                            /// <returns>Unit, or the fault.</returns>
                            member _.Stop() = stop ()
                            /// <summary>The simulated device raises no events.</summary>
                            /// <returns>None.</returns>
                            member _.TakeEvents() = []
                            /// <summary>What the device holds of the sound it was handed.</summary>
                            /// <returns>The reading.</returns>
                            member _.Ahead() = PlaysAsAsked
                            /// <summary>The platform's means to run a thread ahead of others.</summary>
                            /// <param name="frames">The frames of a turn.</param>
                            /// <returns>The means.</returns>
                            member _.Urgency _ = Urgency.none
                            /// <summary>The simulated device reports no latency.</summary>
                            /// <returns>LatencyNotReported.</returns>
                            member _.Latency() = LatencyNotReported }
                    Heard = heard
                }
