namespace Fonia.Render

open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Why the state of a plan cannot be made.
/// </summary>
type StateFault = RingRefused of ring: int * fault: DelayRingError

/// <summary>
/// The state of one instance of a plan: the absolute clock of its next sample, the flat cells indexed by the plan's offsets, and a delay ring for each delay line.
/// </summary>
[<NoEquality; NoComparison>]
type State =
    private
        {
            /// The absolute sample clock of the next sample.
            Clock: int64<sample>
            /// The phase of each oscillator and each partial, by the plan's offsets.
            Cells: Phase[]
            /// The delay rings, by the plan's ring numbers.
            Rings: DelayRing[]
        }

module State =

    /// <summary>
    /// The ring of a delay line of a plan: the block is the smaller of the standard block length and the delay.
    /// </summary>
    /// <param name="ring">The ring number.</param>
    /// <param name="samples">The delay in samples.</param>
    /// <returns>The empty ring, or the refusal of its maker.</returns>
    let private ringOf ring samples =
        DelayRing.create (min DelayRing.standardBlockLength samples) samples
        |> Result.mapError (fun fault -> RingRefused(ring, fault))

    /// <summary>
    /// The cells from an offset to a last offset, gathered in order.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="first">The first offset wanted.</param>
    /// <param name="offset">The offset to take next, counting down.</param>
    /// <param name="gathered">The cells taken so far, from the offset above.</param>
    /// <returns>The phases from the first offset to the last.</returns>
    [<TailCall>]
    let rec private gatherCells cells first offset gathered =
        match offset < first with
        | true -> gathered
        | false -> gatherCells cells first (offset - 1) (Array.item offset cells :: gathered)

    /// <summary>
    /// The state before the first sample.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The state, or the fault of the first ring refused (a plan has no delay below one sample).</returns>
    /// <remarks>
    /// The clock is zero (decision D1 of the reference renders), the cells are the plan's initial cells, and each delay has an
    /// empty ring of its own length whose block is the smaller of 128 samples and the delay, so that a write of one sample
    /// copies at most a block less one.
    /// </remarks>
    let initial plan =
        Plan.rings plan
        |> List.mapi ringOf
        |> List.fold (fun made each -> made |> Result.bind (fun rings -> each |> Result.map (fun ring -> ring :: rings))) (Ok [])
        |> Result.map (fun reversed ->
            { Clock = 0L<sample>
              Cells = Array.ofList (Plan.initialCells plan)
              Rings = reversed |> List.rev |> Array.ofList })

    /// <summary>
    /// The clock of the next sample.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The absolute sample clock.</returns>
    let clock state = state.Clock

    /// <summary>
    /// The cells of a state.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The cells in the order of the plan's offsets.</returns>
    let cells state = List.ofArray state.Cells

    /// <summary>
    /// The rings of a state.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The rings in the order of the plan's ring numbers.</returns>
    let rings state = List.ofArray state.Rings

    /// <summary>
    /// The state after some samples.
    /// </summary>
    /// <param name="clock">The clock of the next sample.</param>
    /// <param name="cells">The cells.</param>
    /// <param name="rings">The rings.</param>
    /// <returns>The state.</returns>
    let next clock cells rings =
        { Clock = clock
          Cells =
            match cells with
            | [] -> Array.empty
            | some -> Array.ofList some
          Rings =
            match rings with
            | [] -> Array.empty
            | some -> Array.ofList some }

    /// <summary>
    /// The state a call writes into: the cells copied into an array of its own, and the rings made ready for the call, at the clock the call ends.
    /// </summary>
    /// <param name="callLength">The number of samples the call renders.</param>
    /// <param name="state">The state before the call, which is not changed.</param>
    /// <returns>A state that shares no array it writes with the one given, to be written by the plan's offsets and returned, by `finish`, as the call's result; for a call of no samples the state given.</returns>
    /// <remarks>
    /// An array with no element is shared, not copied: nothing can be written into it. Everything the call writes goes into this state
    /// and nothing else, so the state given stays readable by every other call and what the call returns is reachable from no other state.
    /// A call that renders nothing has nothing to write: the state given comes back, as a value that is never changed.
    /// </remarks>
    let internal beginWriting callLength state =
        match callLength with
        | 0 -> state
        | _ ->
            { Clock = state.Clock + int64 callLength * 1L<sample>
              Cells =
                match state.Cells with
                | [||] -> state.Cells
                | cells -> Array.copy cells
              Rings =
                match state.Rings with
                | [||] -> state.Rings
                | rings -> Array.init (Array.length rings) (fun index -> DelayRing.beginWriting callLength rings[index]) }

    /// <summary>
    /// Writes the new phase of one cell into a state made by `beginWriting`.
    /// </summary>
    /// <param name="offset">The offset of the cell, below the cell count.</param>
    /// <param name="phase">The new phase.</param>
    /// <param name="state">The state being written.</param>
    let internal writeCell offset phase state = state.Cells[offset] <- phase

    /// <summary>
    /// Writes the new phases of a run of cells, in order, into a state made by `beginWriting`.
    /// </summary>
    /// <param name="first">The offset of the first cell.</param>
    /// <param name="phases">The new phases, as many as the run has cells.</param>
    /// <param name="state">The state being written.</param>
    [<TailCall>]
    let rec internal writeCells first phases state =
        match phases with
        | [] -> ()
        | phase :: rest ->
            writeCell first phase state
            writeCells (first + 1) rest state

    /// <summary>
    /// Turns the rings of a state made by `beginWriting` into the rings the call returns, from a ring number on.
    /// </summary>
    /// <param name="state">The state being written.</param>
    /// <param name="ring">The number of the next ring to turn.</param>
    /// <returns>The state, or the number of the first ring that was not written as far as the call was to write it.</returns>
    [<TailCall>]
    let rec private freezeFrom state ring =
        match ring < Array.length state.Rings with
        | false -> Ok state
        | true ->
            match DelayRing.freeze state.Rings[ring] with
            | ValueNone -> Error ring
            | ValueSome frozen ->
                state.Rings[ring] <- frozen
                freezeFrom state (ring + 1)

    /// <summary>
    /// The state a call returns: the state made by `beginWriting`, its rings turned into rings that are never written again.
    /// </summary>
    /// <param name="state">The state being written, once every inner block of the call has been written into it.</param>
    /// <returns>The same state, or the number of the first ring whose samples were not all written.</returns>
    /// <remarks>
    /// After this the state holds no array that a later write of the call could reach: the call has ended.
    /// </remarks>
    let internal finish state = freezeFrom state 0

    /// <summary>
    /// The number of cells.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The count.</returns>
    let internal cellCount state = Array.length state.Cells

    /// <summary>
    /// The number of rings.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The count.</returns>
    let internal ringCount state = Array.length state.Rings

    /// <summary>
    /// One cell, by the plan's offset.
    /// </summary>
    /// <param name="offset">The offset, below the cell count (the step checks the state against its plan before it reads).</param>
    /// <param name="state">The state.</param>
    /// <returns>The phase.</returns>
    let internal cellAt offset state = state.Cells[offset]

    /// <summary>
    /// One ring, by the plan's ring number.
    /// </summary>
    /// <param name="ring">The ring number, below the ring count (the step checks the state against its plan before it reads).</param>
    /// <param name="state">The state.</param>
    /// <returns>The ring.</returns>
    let internal ringAt ring state = state.Rings[ring]

    /// <summary>
    /// A run of cells, by the plan's offsets.
    /// </summary>
    /// <param name="first">The offset of the first.</param>
    /// <param name="count">The number of cells.</param>
    /// <param name="state">The state.</param>
    /// <returns>The phases, in order.</returns>
    let internal cellsFrom first count state =
        gatherCells state.Cells first (first + count - 1) []

    /// <summary>
    /// Whether two states hold the same content.
    /// </summary>
    /// <param name="first">The first state.</param>
    /// <param name="second">The second state.</param>
    /// <returns>True when the clocks, the cells and the rings agree by content.</returns>
    /// <remarks>
    /// The cells agree bit for bit and the rings by content (`DelayRing.equal`), never by which blocks they share (ADR-0013 rule 8).
    /// </remarks>
    let equal first second =
        first.Clock = second.Clock
        && first.Cells = second.Cells
        && Array.length first.Rings = Array.length second.Rings
        && Array.forall2 DelayRing.equal first.Rings second.Rings
