namespace Fonia

open System
open Fonia.Device
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives

/// <summary>
/// A firing's dry sound on its way to being kept: an engine with that one voice, and what it has made.
/// </summary>
[<NoEquality; NoComparison>]
type internal Making =
    {
        /// <summary>The engine, which has the voice alone.</summary>
        MakingEngine: Engine
        /// <summary>The buffers lent to the engine.</summary>
        MakingLent: Lent
        /// <summary>The blocks made, the latest first.</summary>
        MakingBlocks: float32[] list
        /// <summary>The samples still to make.</summary>
        MakingLeft: int
        /// <summary>The seconds over which the sound fades once it is released.</summary>
        MakingRelease: float
    }

/// <summary>
/// How far a sound that is kept has come.
/// </summary>
[<NoEquality; NoComparison>]
type internal Kept =
    | InTheMaking of making: Making
    | Replayed of definition: int64
    | AlwaysLive

module internal Keeping =

    let private longestBlock = 256

    /// <summary>
    /// Begins to make the dry samples of a sound.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="release">The seconds over which the sound fades once it is released.</param>
    /// <param name="arguments">The arguments the voice starts with.</param>
    /// <param name="length">The samples to make: those of the sound, and those over which its release fades.</param>
    /// <param name="patch">The sound's patch.</param>
    /// <returns>The making, or nothing when the engine refuses the patch.</returns>
    let start rate release arguments length patch =
        Score.definitions rate [ Score.definition 1 1 release patch ]
        |> Result.toOption
        |> Option.bind (Engine.create rate 1 release >> Result.toOption)
        |> Option.map (
            Engine.enter
                [ { At = 0L<sample>
                    Sequence = 1L
                    Event = StartInstance(DefinitionId 1L, InstanceId 1L, arguments) } ]
        )
        |> Option.bind (fun engine ->
            Lent.make longestBlock 1 engine
            |> Result.toOption
            |> Option.map (fun lent ->
                { MakingEngine = engine
                  MakingLent = lent
                  MakingBlocks = []
                  MakingLeft = length
                  MakingRelease = release }))

    /// <summary>
    /// Makes some more of a sound.
    /// </summary>
    /// <param name="wanted">The samples to make at most.</param>
    /// <param name="making">The making.</param>
    /// <returns>The making after them, or nothing when the engine refuses to go on.</returns>
    [<TailCall>]
    let rec onward wanted making =
        match min (min wanted longestBlock) making.MakingLeft with
        | count when count <= 0 -> Some making
        | count ->
            let block = Array.zeroCreate count

            match Advance.advance making.MakingLent count (Memory block) making.MakingEngine with
            | Error _ -> None
            | Ok(next, _) ->
                onward
                    (wanted - count)
                    { making with
                        MakingEngine = next
                        MakingBlocks = block :: making.MakingBlocks
                        MakingLeft = making.MakingLeft - count }

    /// <summary>
    /// The patch that plays the samples made.
    /// </summary>
    /// <param name="rate">The rate in hertz they were made at.</param>
    /// <param name="making">The making, which has nothing left to make.</param>
    /// <returns>The patch.</returns>
    let replaying rate making =
        making.MakingBlocks |> List.rev |> Array.concat |> Clip.ofSamples rate |> Patch.sampleSource

    /// <summary>
    /// A device that does some work after each block it pulls, on the thread that pulls it.
    /// </summary>
    /// <param name="work">The work, given the frames that were pulled.</param>
    /// <param name="device">The device.</param>
    /// <returns>The device with the work beside it.</returns>
    let besideThePull work (device: IDevice) =
        { new IDevice with
            /// <summary>What the port behind offers.</summary>
            member _.Offered = device.Offered
            /// <summary>The grant of the port behind.</summary>
            member _.Granted = device.Granted
            /// <summary>The state of the port behind.</summary>
            /// <returns>The state.</returns>
            member _.State() = device.State()
            /// <summary>Starts the port behind with the work after each block of the source.</summary>
            /// <param name="source">Where the frames come from.</param>
            /// <returns>The answer of the port behind.</returns>
            member _.Start source =
                device.Start
                    { new IFrameSource with
                        /// <summary>Fills the block from the source, then does the work.</summary>
                        /// <param name="target">The block the device lends.</param>
                        /// <returns>The frames the source filled.</returns>
                        member _.Fill target =
                            let filled = source.Fill target
                            work filled
                            filled }
            /// <summary>Stops the port behind.</summary>
            /// <returns>The answer of the port behind.</returns>
            member _.Stop() = device.Stop()
            /// <summary>Takes the events of the port behind.</summary>
            /// <returns>The events.</returns>
            member _.TakeEvents() = device.TakeEvents()
            /// <summary>What the port behind holds ahead.</summary>
            /// <returns>The answer of the port behind.</returns>
            member _.Ahead() = device.Ahead()
            /// <summary>The urgency the port behind asks of the thread that renders.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The answer of the port behind.</returns>
            member _.Urgency frames = device.Urgency frames
            /// <summary>The latency of the port behind.</summary>
            /// <returns>The answer of the port behind.</returns>
            member _.Latency() = device.Latency() }
