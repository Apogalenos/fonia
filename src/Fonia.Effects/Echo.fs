namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module Echo =

    /// <summary>
    /// Appends a delay line after a patch.
    /// </summary>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// A delay that rounds below one sample at the render's rate is carried and refused by `compile` with every other fault. The first samples of the output, as many as the delay, are positive zero.
    /// </remarks>
    let delay seconds patch =
        Operators.sequence patch (Patch.delay (NodeKey.named "delay") seconds)

    /// <summary>
    /// Appends a feedback loop of a key after a patch, with a given stage between the delayed output and the loop gain.
    /// </summary>
    /// <param name="name">The name that keys the delay.</param>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The feedback gain.</param>
    /// <param name="stage">The stage between the delayed output and the loop gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let internal loop name seconds gain stage patch =
        let delayed = Patch.select 2 0 |> stage
        let incoming = Patch.select 2 1

        let body =
            Operators.sequence
                (Operators.split (Patch.wires 2) (Operators.alongside incoming (Operators.sequence delayed (Patch.gain (float32 (gain * 1.0))))))
                Patch.add

        let recirculating = Operators.recursion (NodeKey.named name) (LoopThrough.Delay(Real64.ofNumber seconds)) body
        Operators.sequence patch recirculating

    /// <summary>
    /// Appends a feedback delay of a key after a patch: the output is the input plus the gain times the output a delay ago.
    /// </summary>
    /// <param name="name">The name that keys the delay.</param>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The feedback gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let internal feedback name seconds gain patch = loop name seconds gain id patch

    /// <summary>
    /// Appends an echo after a patch.
    /// </summary>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The feedback gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let echo seconds gain patch = feedback "echo" seconds gain patch
