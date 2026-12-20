namespace Fonia.Device

open System

/// <summary>
/// The one function between the ring and the device, with its own state as a value (ADR-0016 rule 3): the shape of ADR-0002 rule 7, an interface of a few functions implemented by an immutable struct and passed as a type argument.
/// </summary>
/// <remarks>
/// A stage is its own state: Run receives the block the device lent, interleaved by channel, whose first frames, as many as its second argument
/// says, are what the ring held (a frame is as many samples as the third argument says), leaves in the whole block what the device is to play, silence where nothing was held,
/// and returns the stage as it is after the block, a new value of the same struct. It runs on the device's thread, so
/// it allocates nothing, takes no lock and blocks on nothing; a struct that is replaced after a block allocates
/// nothing. The interface, not a function type, because a function type cannot take a span; the implementer is a
/// struct, so a caller generic over it is specialised for each stage, with no delegate, no closure and no allocation.
/// Today the stage is the identity; a spatial renderer is another struct that implements this interface, which
/// carries the listener's trajectory and its own state in its fields and reads them where the stage runs, so that
/// whatever waits in the ring has no head in it.
/// </remarks>
type ILateStage<'stage> =
    /// <summary>Makes the block the device plays, in place, from the frames the ring held.</summary>
    /// <param name="block">The block lent by the device, whose first frames are the ring's.</param>
    /// <param name="filled">How many frames the ring held.</param>
    /// <param name="channels">The samples of a frame.</param>
    /// <returns>The stage after this block.</returns>
    abstract Run: block: Span<float32> * filled: int * channels: int -> 'stage
    /// <summary>How many blocks so far could not be filled from the ring.</summary>
    abstract Starved: int

/// <summary>
/// The identity stage: it keeps a count of the blocks the ring could not fill.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type IdentityStage =
    {
        /// <summary>The count of starved blocks so far.</summary>
        BlocksStarved: int
    }

    interface ILateStage<IdentityStage> with
        /// <summary>Silence after the frames the ring held, and the count one more where it held fewer than the block, saturating at the largest 32-bit integer.</summary>
        /// <param name="block">The block lent.</param>
        /// <param name="filled">The frames the ring held.</param>
        /// <param name="channels">The samples of a frame.</param>
        /// <returns>The stage with the count after this block.</returns>
        member stage.Run(block, filled, channels) =
            block.Slice(filled * channels).Clear()

            match filled < block.Length / channels, stage.BlocksStarved < Int32.MaxValue with
            | true, true -> { BlocksStarved = stage.BlocksStarved + 1 }
            | true, false -> stage
            | false, _ -> stage

        /// <summary>The count.</summary>
        member stage.Starved = stage.BlocksStarved

module LateStage =

    /// <summary>
    /// The identity stage that starts with a given count of starved blocks.
    /// </summary>
    /// <param name="starved">The count at the start.</param>
    /// <returns>The stage, whose count saturates at the largest 32-bit integer and does not wrap.</returns>
    let identityFrom starved = { BlocksStarved = starved }

    /// <summary>
    /// The identity stage: silence where the ring had nothing, and a count of the blocks that had less than was asked.
    /// </summary>
    /// <returns>The stage.</returns>
    let identity () = identityFrom 0
