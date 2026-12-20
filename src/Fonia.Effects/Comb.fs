namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

module Comb =

    /// <summary>
    /// Appends a feedback comb filter after a patch.
    /// </summary>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The feedback gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let comb seconds gain patch = Echo.feedback "comb" seconds gain patch

    /// <summary>
    /// Appends an all-pass filter in its form of one delay line after a patch.
    /// </summary>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    /// <remarks>
    /// The loop feeds back v, which is the input plus the gain times the delayed v, and offers v and y, where y is minus the gain times v plus the delayed v; the projection keeps y. A recursion feeds back as many outputs as its body has inputs, up to the outputs it has: the body has three inputs, the delayed v, one that no node holds and the dry signal, so that y finds no node to feed and gets no delay.
    /// </remarks>
    let allPass seconds gain patch =
        let gain = float32 (gain * 1.0)
        let delayed = Patch.select 2 0
        let incoming = Patch.select 2 1

        let forward =
            Operators.sequence
                (Operators.split (Patch.wires 2) (Operators.alongside incoming (Operators.sequence delayed (Patch.gain gain))))
                Patch.add

        let pair = Operators.split (Patch.wires 2) (Operators.alongside forward delayed)

        let thrice =
            Operators.split
                (Patch.wires 2)
                (Operators.alongside
                    (Operators.alongside (Patch.select 2 0) (Operators.sequence (Patch.select 2 0) (Patch.gain -gain)))
                    (Patch.select 2 1))

        let withSink = Operators.alongside (Operators.alongside Patch.wire (Patch.select 1 1)) Patch.wire

        let body =
            Operators.sequence
                withSink
                (Operators.sequence pair (Operators.sequence thrice (Operators.alongside Patch.wire Patch.add)))

        let loop = Operators.recursion (NodeKey.named "allpass") (LoopThrough.Delay(Real64.ofNumber seconds)) body
        Operators.sequence patch (Operators.sequence loop (Patch.select 2 1))

    /// <summary>
    /// Appends a damped comb filter after a patch: a one-pole low-pass inside the loop.
    /// </summary>
    /// <param name="seconds">The delay in seconds.</param>
    /// <param name="gain">The feedback gain.</param>
    /// <param name="dampingHertz">The cut-off of the low-pass in hertz, narrowed once to float32; `compile` makes the pole of it for the rate of the render (rule R9).</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let damped seconds gain dampingHertz patch =
        Echo.loop "damped" seconds gain (fun signal -> Operators.sequence signal (Patch.onePole (NodeKey.named "damping") (float32 (dampingHertz * 1.0)))) patch
