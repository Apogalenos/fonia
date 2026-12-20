namespace Fonia.Device.Linux

open System.Threading
open Fonia.Device

/// <summary>
/// The count of the blocks the source could not fill, shared between the thread that plays and the thread that reads it.
/// </summary>
type Underruns =
    {
        /// The count, changed only by atomic increments.
        Count: int64 ref
    }

/// <summary>
/// What a pull is made of: the source it asks, the channels of a frame, and the count it adds to.
/// </summary>
type Pulled =
    {
        /// Where the frames come from.
        PulledSource: IFrameSource
        /// The channels of a frame.
        PulledChannels: int
        /// The count of underruns the pull adds to.
        PulledUnderruns: Underruns
    }

module Pull =

    /// <summary>
    /// A count of underruns that starts at zero.
    /// </summary>
    /// <returns>The count.</returns>
    let noUnderruns () = { Count = ref 0L }

    /// <summary>
    /// The underruns counted so far.
    /// </summary>
    /// <param name="underruns">The count.</param>
    /// <returns>How many blocks the source filled with fewer frames than were asked.</returns>
    let counted underruns =
        Volatile.Read(&underruns.Count.contents)

    /// <summary>
    /// The pull the system calls: the source's frames, then silence for what the source did not give, and one more underrun counted for the block.
    /// </summary>
    /// <param name="pulled">The source, the channels of a frame and the count to add to.</param>
    /// <returns>The pull.</returns>
    /// <remarks>
    /// It runs on the library's thread (ADR-0004 rule 2): it allocates nothing, takes no lock and blocks on nothing. A block that is not a whole number of frames has its last samples silenced and is not short for that. A source that claims more frames than were asked is held to what was asked, and one that claims fewer than none gave none.
    /// </remarks>
    let create pulled =
        { new IFrameSource with
            /// <summary>Asks the source, silences the rest of the block, and counts a short block.</summary>
            /// <param name="target">The span the system lent.</param>
            /// <returns>The whole frames the source gave, within what was asked.</returns>
            member _.Fill target =
                let channels = pulled.PulledChannels
                let asked = target.Length / channels
                let given = max 0 (min asked (pulled.PulledSource.Fill target))
                target.Slice(given * channels).Clear()

                match given < asked with
                | true -> Interlocked.Increment(&pulled.PulledUnderruns.Count.contents) |> ignore
                | false -> ()

                given }

    /// <summary>
    /// The pull the library calls, with every exception of the source stopped at the edge: the one place a handler may be written that catches what the source throws.
    /// </summary>
    /// <param name="halted">Whether the device has halted on a fault, read before each call, so that a source that threw is not called again.</param>
    /// <param name="onFault">What is done once with the type name and the message of an exception the source threw: it reports them and halts the device.</param>
    /// <param name="pulled">The source, the channels of a frame and the count to add to.</param>
    /// <returns>The pull: the plain pull while the source behaves; no frame and a silent block once the source has thrown or the device has halted.</returns>
    /// <remarks>
    /// A managed exception that leaves a function libpulse called aborts the process (PITFALLS T-043). The source is the caller's code of any type, so its exceptions are not ours to name: the handler matches the base type of every exception on purpose, at the one boundary where nothing may leave (the row of `guard/exceptions.allowed`). The path without an exception costs nothing: a handler is a table of the runtime, not code that runs.
    /// </remarks>
    let guarded halted onFault pulled =
        let plain = create pulled

        { new IFrameSource with
            /// <summary>Calls the plain pull, or silences the block when the device has halted or the source throws.</summary>
            /// <param name="target">The span the system lent.</param>
            /// <returns>The frames the source gave, or none.</returns>
            member _.Fill target =
                match halted () with
                | true ->
                    target.Clear()
                    0
                | false ->
                    try
                        plain.Fill target
                    with failure ->
                        target.Clear()
                        onFault (failure.GetType().Name) failure.Message
                        0 }
