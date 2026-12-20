namespace Fonia.Device

open System
open Fonia.Place

/// <summary>
/// Why a head stage is not made.
/// </summary>
type HeadStageFault =
    | HeadNotStarted of fault: StartFault
    | WorkspaceNotMade of fault: WorkspaceFault

/// <summary>
/// The two ears' channels of a window, each as long as the largest block.
/// </summary>
type Ears =
    {
        /// <summary>The left ear's samples of the window.</summary>
        EarsLeft: float32[]
        /// <summary>The right ear's samples of the window.</summary>
        EarsRight: float32[]
    }

module private Interleave =

    /// <summary>
    /// Writes a window's two ears into the device's block, left then right in each frame, each frame multiplied by its rise while an entry from silence lasts.
    /// </summary>
    /// <param name="channels">The two ears.</param>
    /// <param name="target">The lent samples of the window.</param>
    /// <param name="entered">The frames of the entry already played before this window.</param>
    /// <param name="total">The frames of the entry, or zero when none is under way.</param>
    /// <param name="frame">The frame to write next.</param>
    /// <param name="count">The frames of the window.</param>
    [<TailCall>]
    let rec ears channels (target: Span<float32>) entered total frame count =
        match frame < count with
        | false -> ()
        | true ->
            match entered + frame < total with
            | true ->
                let rise = float32 (entered + frame) / float32 total
                target[2 * frame] <- channels.EarsLeft[frame] * rise
                target[2 * frame + 1] <- channels.EarsRight[frame] * rise
            | false ->
                target[2 * frame] <- channels.EarsLeft[frame]
                target[2 * frame + 1] <- channels.EarsRight[frame]

            ears channels target entered total (frame + 1) count

/// <summary>
/// The head's window renderer: two state stores used in turn, the workspace and the two ears' channels, all made once when the player starts.
/// </summary>
/// <remarks>
/// A window reads the state from one store and writes the next state into the other, whole; a refused window writes neither, so the struct is not replaced. After a window the two stores swap places in the struct that is returned. The channels are as long as the largest block, which no window exceeds; the ears are interleaved into the device's block, left then right.
/// </remarks>
[<Struct; NoEquality; NoComparison>]
type HeadWindows =
    {
        /// <summary>The store the next window reads the state from.</summary>
        HeadBefore: HeadStateStore
        /// <summary>The store the next window writes the next state into.</summary>
        HeadAfter: HeadStateStore
        /// <summary>The memory lent to every render.</summary>
        HeadWork: HeadWorkspace
        /// <summary>The ears' channels.</summary>
        HeadEars: Ears
        /// <summary>The frames of the entry from silence after a block given up, or zero when none is under way.</summary>
        HeadEntering: int
        /// <summary>The frames of that entry already played.</summary>
        HeadEntered: int
    }

    interface IWindowRenderer<HeadWindows> with
        /// <summary>Renders the window by HeadRenderer.renderWindow, interleaves the ears into the block and swaps the two state stores.</summary>
        /// <param name="store">The store.</param>
        /// <param name="offset">The first frame.</param>
        /// <param name="count">The frames.</param>
        /// <param name="trajectory">The trajectory.</param>
        /// <param name="target">The lent samples.</param>
        /// <returns>The renderer after the window, or nothing when it was refused.</returns>
        member renderer.Window(store, offset, count, trajectory, target) =
            match HeadRenderer.renderWindow renderer.HeadBefore renderer.HeadAfter store offset count trajectory renderer.HeadWork (Span<float32>(renderer.HeadEars.EarsLeft)) (Span<float32>(renderer.HeadEars.EarsRight)) with
            | Error _ -> ValueNone
            | Ok() ->
                Interleave.ears renderer.HeadEars target renderer.HeadEntered renderer.HeadEntering 0 count

                let entered = renderer.HeadEntered + count

                ValueSome
                    { HeadBefore = renderer.HeadAfter
                      HeadAfter = renderer.HeadBefore
                      HeadWork = renderer.HeadWork
                      HeadEars = renderer.HeadEars
                      HeadEntering = (if entered >= renderer.HeadEntering then 0 else renderer.HeadEntering)
                      HeadEntered = (if entered >= renderer.HeadEntering then 0 else entered) }

        /// <summary>Headphones are never changed in place: the host asks for a new device.</summary>
        /// <param name="arrangement">The arrangement asked for.</param>
        /// <param name="fade">The frames of the fade.</param>
        /// <returns>Nothing.</returns>
        member renderer.Change(arrangement, fade) =
            ignore (arrangement, fade)
            ValueNone

        /// <summary>Resumes the store the next window reads, and enters from silence over the frames.</summary>
        /// <param name="fade">The frames of the entry.</param>
        /// <returns>The renderer with an entry under way from its first frame.</returns>
        member renderer.Resume fade =
            let before = renderer.HeadBefore
            HeadStateStore.resume before

            { HeadBefore = before
              HeadAfter = renderer.HeadAfter
              HeadWork = renderer.HeadWork
              HeadEars = renderer.HeadEars
              HeadEntering = fade
              HeadEntered = 0 }

        /// <summary>Always settled.</summary>
        member renderer.Settled = true

module HeadStage =

    /// <summary>
    /// A head stage before any block: the renderer started with every slot empty, its two stores and the workspace made once.
    /// </summary>
    /// <param name="reader">The queue's reader end.</param>
    /// <param name="setting">The head setting.</param>
    /// <param name="slots">The slots of the queue's blocks.</param>
    /// <param name="largest">The largest block, the capacity of the queue's blocks.</param>
    /// <param name="links">What the player shares with the stage.</param>
    /// <returns>The stage, or why the renderer was not started or the workspace not made.</returns>
    /// <remarks>Allocates: it is made once, off the device's thread.</remarks>
    let make reader setting slots largest links =
        match HeadRenderer.start setting slots with
        | Error fault -> Error(HeadNotStarted fault)
        | Ok state ->
            let first = HeadStateStore.ofState state

            match HeadRenderer.workspaceFor first largest with
            | Error fault -> Error(WorkspaceNotMade fault)
            | Ok work ->
                Ok(
                    PlacedStage.make
                        reader
                        { HeadBefore = first
                          HeadAfter = HeadStateStore.spare first
                          HeadWork = work
                          HeadEars =
                            { EarsLeft = Array.zeroCreate largest
                              EarsRight = Array.zeroCreate largest }
                          HeadEntering = 0
                          HeadEntered = 0 }
                        links
                )
