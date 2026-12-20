namespace Fonia

open System.Threading
open Fonia.Device

module ReplaySource =

    /// <summary>
    /// A source that a device pulls, over a replay: it holds the position and gives the replay's frames from it.
    /// </summary>
    /// <param name="replay">The replay, made for the device's rate and channels.</param>
    /// <returns>The source, and a function that reads the frames it has given, from any thread.</returns>
    /// <remarks>
    /// The one cell is the position, written by the device's thread only and read by volatile reads; each call is `Replay.fill` at that position, so nothing else is held and a call allocates nothing. After the end the source gives no frame and the device pads with silence.
    /// </remarks>
    let over replay =
        let position = [| 0 |]

        let source =
            { new IFrameSource with
                /// <summary>Gives the next frames of the replay.</summary>
                /// <param name="target">The span lent for this call.</param>
                /// <returns>The frames written.</returns>
                member _.Fill target =
                    let at = Volatile.Read(&position[0])
                    let given = Replay.fill replay at target
                    Volatile.Write(&position[0], at + given)
                    given }

        source, (fun () -> int64 (Volatile.Read(&position[0])))
