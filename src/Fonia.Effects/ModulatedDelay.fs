namespace Fonia.Effects

open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// How a delay is swept: the centre and the half width of its movement in seconds, and the frequency of the sine that moves it.
/// </summary>
type Sweep =
    {
        /// The delay at the middle of the movement, in seconds.
        SweepCentre: float
        /// The half width of the movement, in seconds.
        SweepDepth: float
        /// The frequency of the sine that moves the delay.
        SweepFrequency: float<hertz>
    }

module ModulatedDelay =

    /// <summary>
    /// The driving signal of a sweep as a patch: the constant centre plus the depth times a sine, the constant first and the gain applied to the sine first.
    /// </summary>
    /// <param name="sweep">The movement.</param>
    /// <returns>The patch with no input and one output, the delay in seconds at each clock; the delay converts it to samples (rule R7).</returns>
    let private position sweep =
        let moving =
            Operators.sequence
                (Patch.sine (NodeKey.named "sweep") (Tuning.Steady(Real64.ofNumber (sweep.SweepFrequency / 1.0<hertz>))))
                (Patch.gain (float32 sweep.SweepDepth))

        Operators.sequence (Operators.alongside (Patch.constant (float32 sweep.SweepCentre)) moving) Patch.add

    /// <summary>
    /// The least and the greatest delay of a sweep.
    /// </summary>
    /// <param name="sweep">The movement.</param>
    /// <returns>The centre minus the depth and the centre plus the depth in seconds, each formed in double.</returns>
    let private range sweep =
        Real64.ofNumber (sweep.SweepCentre - sweep.SweepDepth), Real64.ofNumber (sweep.SweepCentre + sweep.SweepDepth)

    /// <summary>
    /// Reads a patch's signal from a delay that moves, keyed by a name.
    /// </summary>
    /// <param name="name">The name that keys the delay.</param>
    /// <param name="sweep">The movement.</param>
    /// <param name="signal">The patch whose signal is written into the delay.</param>
    /// <returns>The patch whose output is the signal read from the delay.</returns>
    let private read name sweep signal =
        let (Real64.Real64 least), (Real64.Real64 greatest) = range sweep

        Operators.sequence
            (Operators.alongside signal (position sweep))
            (Patch.modulatedDelay (NodeKey.named name) least greatest)

    /// <summary>
    /// Appends a vibrato after a patch: the signal read from a delay that moves, wet only.
    /// </summary>
    /// <param name="sweep">The movement.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let vibrato sweep patch = read "vibrato" sweep patch

    /// <summary>
    /// Appends a chorus after a patch: the dry signal and the vibrato, each with a weight, the dry first.
    /// </summary>
    /// <param name="sweep">The movement.</param>
    /// <param name="dry">The weight of the dry signal.</param>
    /// <param name="wet">The weight of the delayed signal.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let chorus sweep dry wet patch =
        let branches =
            Operators.alongside
                (Patch.gain (float32 (dry * 1.0)))
                (Operators.sequence (read "chorus" sweep Patch.wire) (Patch.gain (float32 (wet * 1.0))))

        Operators.sequence patch (Operators.sequence (Operators.split Patch.wire branches) Patch.add)

    /// <summary>
    /// Appends a flanger after a patch: the dry signal plus the signal read from a moving delay, which is fed back into its own line.
    /// </summary>
    /// <param name="sweep">The movement.</param>
    /// <param name="feedback">The feedback gain.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch.</returns>
    let flanger sweep feedback patch =
        let least, greatest = range sweep
        let read = Patch.select 3 0
        let dry = Patch.select 3 2

        let signals =
            Operators.split
                (Patch.wires 3)
                (Operators.alongside
                    (Operators.alongside (Operators.alongside dry (Operators.sequence read (Patch.gain (float32 (feedback * 1.0))))) dry)
                    read)

        let body = Operators.sequence signals (Operators.alongside Patch.add Patch.add)

        let loop =
            Operators.recursion
                (NodeKey.named "flanger")
                (LoopThrough.ModulatedDelay(least, greatest))
                body

        Operators.sequence
            patch
            (Operators.sequence (Operators.alongside (position sweep) Patch.wire) (Operators.sequence loop (Patch.select 2 1)))
