namespace Fonia.Flow

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The buffers an evaluation works in: a pool of slots, a node of a plan using the one its scope's offset and its own index name, and the most samples one stretch holds.
/// </summary>
/// <remarks>
/// Its representation is private. A scratch belongs to one evaluation at a time and holds nothing from one evaluation to the next: each node's slot is written in full before it is read. The slots are lent by the caller and are never part of a plan or of the state of an engine.
/// </remarks>
type Scratch =
    private
        {
            /// The most samples one stretch holds.
            Capacity: int
            /// One buffer for each slot, each longer than the capacity by a group of lanes.
            Pool: float32 array array
        }

module internal WaveSteps =

    /// <summary>
    /// The 32-bit steps of a sine's phase at a local sample, and a mask that is all ones where the phase is not finite.
    /// </summary>
    /// <param name="phase">The closed-form phase of the sine's frequency.</param>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="local">The local sample.</param>
    /// <returns>The steps and the mask.</returns>
    /// <remarks>
    /// The turns are float64, the fraction of their magnitude is cut to steps, and a negative phase negates the steps, so
    /// that the sine is odd; a magnitude from 2 to the 52 turns on is a whole number of turns.
    /// </remarks>
    let at phase hertz local =
        let turns = Fonia.Flow.Phase.turnsAt phase (float local / hertz)

        match Double.IsFinite turns, abs turns >= 4503599627370496.0 with
        | false, _ -> struct (0u, 0xFFFFFFFFu)
        | true, true -> struct (0u, 0u)
        | true, false ->
            let magnitude = abs turns
            let steps = uint32 ((magnitude - float (int64 magnitude)) * 4294967296.0)
            struct ((if turns < 0.0 then 0u - steps else steps), 0u)

    /// <summary>
    /// Four numbers loaded from an array.
    /// </summary>
    /// <param name="source">The array.</param>
    /// <param name="index">The index of the first.</param>
    /// <returns>The four lanes.</returns>
    let load source index = Vector128.Create<float32>(ReadOnlySpan<float32>(source, index, 4))

/// <summary>
/// The ramp of a move at a stretch of local samples: the start plus the difference times the ease of the position.
/// </summary>
[<Struct>]
type internal RampBody =
    {
        /// The value at the start.
        From: float32
        /// The finish less the start.
        Rise: float32
        /// The length of the move in samples, as a float32.
        Length: float32
        /// The local sample of index zero.
        First: int64
        /// The ease.
        Shape: Ease
    }

    interface IIndexBody with
        /// <summary>The ramp at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index =
            body.From + body.Rise * Ease.number body.Shape (float32 (body.First + int64 index) / body.Length)

        /// <summary>The ramp at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first =
            let at = body.First + int64 first
            let positions = Vector128.Create(float32 at, float32 (at + 1L), float32 (at + 2L), float32 (at + 3L))
            Vector128.Create body.From + Vector128.Create body.Rise * Ease.lanes body.Shape (positions / Vector128.Create body.Length)

/// <summary>
/// The sine of a closed-form phase at a stretch of local samples.
/// </summary>
[<Struct>]
type internal WaveBody =
    {
        /// The closed-form phase of the sine's frequency.
        Turns: Fonia.Flow.Phase
        /// The sample rate in hertz, as a float64.
        Hertz: float
        /// The local sample of index zero.
        First: int64
        /// The amplitude as a float32.
        Amplitude: float32
    }

    interface IIndexBody with
        /// <summary>The sine at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index =
            let struct (steps, bad) = WaveSteps.at body.Turns body.Hertz (body.First + int64 index)

            match bad with
            | 0u -> PhaseSine.number PhaseSine.sine (Fonia.Kernels.Phase.ofSteps steps) * body.Amplitude
            | _ -> Single.NaN

        /// <summary>The sine at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first =
            let at = body.First + int64 first
            let struct (s0, b0) = WaveSteps.at body.Turns body.Hertz at
            let struct (s1, b1) = WaveSteps.at body.Turns body.Hertz (at + 1L)
            let struct (s2, b2) = WaveSteps.at body.Turns body.Hertz (at + 2L)
            let struct (s3, b3) = WaveSteps.at body.Turns body.Hertz (at + 3L)
            let values = PhaseSine.lanes PhaseSine.sine (Vector128.Create(s0, s1, s2, s3)) * Vector128.Create body.Amplitude
            Vector128.ConditionalSelect(Vector128.Create(b0, b1, b2, b3).AsSingle(), Vector128.Create Single.NaN, values)

/// <summary>
/// The sum of two buffers.
/// </summary>
[<Struct>]
type internal SumBody =
    {
        /// The buffer added to.
        Augend: float32 array
        /// The buffer added.
        Addend: float32 array
    }

    interface IIndexBody with
        /// <summary>The sum at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index = Array.item index body.Augend + Array.item index body.Addend

        /// <summary>The sum at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first = WaveSteps.load body.Augend first + WaveSteps.load body.Addend first

/// <summary>
/// The product of two buffers.
/// </summary>
[<Struct>]
type internal ProductBody =
    {
        /// The first buffer.
        Multiplicand: float32 array
        /// The second buffer.
        Multiplier: float32 array
    }

    interface IIndexBody with
        /// <summary>The product at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index = Array.item index body.Multiplicand * Array.item index body.Multiplier

        /// <summary>The product at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first = WaveSteps.load body.Multiplicand first * WaveSteps.load body.Multiplier first

/// <summary>
/// The power of two to an exponent buffer over an octave.
/// </summary>
[<Struct>]
type internal PowerBody =
    {
        /// The buffer of the exponents.
        Exponent: float32 array
        /// The octave.
        Octave: float32
    }

    interface IIndexBody with
        /// <summary>The power at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index = PowerOfTwo.number (Array.item index body.Exponent / body.Octave)

        /// <summary>The power at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first = PowerOfTwo.lanes (WaveSteps.load body.Exponent first / Vector128.Create body.Octave)

/// <summary>
/// A buffer held between two bounds by comparison.
/// </summary>
[<Struct>]
type internal BoundedBody =
    {
        /// The low bound.
        Floor: float32
        /// The high bound.
        Ceiling: float32
        /// The buffer.
        Source: float32 array
    }

    interface IIndexBody with
        /// <summary>The held value at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index = Arithmetic.bounded body.Floor body.Ceiling (Array.item index body.Source)

        /// <summary>The held values at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first =
            let x = WaveSteps.load body.Source first
            let low = Vector128.Create body.Floor
            let high = Vector128.Create body.Ceiling

            Vector128.ConditionalSelect(
                Vector128.LessThan(x, low),
                low,
                Vector128.ConditionalSelect(Vector128.GreaterThan(x, high), high, x)
            )

/// <summary>
/// The blend of two buffers by a third.
/// </summary>
[<Struct>]
type internal BlendBody =
    {
        /// The weight buffer.
        Mix: float32 array
        /// The buffer at weight nought.
        Below: float32 array
        /// The buffer at weight one.
        Above: float32 array
    }

    interface IIndexBody with
        /// <summary>The blend at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index =
            Arithmetic.blended (Array.item index body.Mix) (Array.item index body.Below) (Array.item index body.Above)

        /// <summary>The blend at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first =
            let w = WaveSteps.load body.Mix first
            let a = WaveSteps.load body.Below first
            let b = WaveSteps.load body.Above first
            let mixed = a + (b - a) * w

            Vector128.ConditionalSelect(
                Vector128.LessThanOrEqual(w, Vector128.Zero),
                a,
                Vector128.ConditionalSelect(Vector128.GreaterThanOrEqual(w, Vector128.Create 1.0f), b, mixed)
            )

/// <summary>
/// A buffer copied with every not-a-number made the canonical quiet one.
/// </summary>
[<Struct>]
type internal CanonicalBody =
    {
        /// The buffer.
        Source: float32 array
        /// The index in the buffer of index zero.
        Skip: int
    }

    interface IIndexBody with
        /// <summary>The value at one index.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member body.Number index =
            let x = Array.item (body.Skip + index) body.Source
            if Single.IsNaN x then BitConverter.UInt32BitsToSingle 0x7FC00000u else x

        /// <summary>The values at four indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member body.Lanes first =
            let x = WaveSteps.load body.Source (body.Skip + first)
            Vector128.ConditionalSelect(Vector128.Equals(x, x), x, Vector128.Create(BitConverter.UInt32BitsToSingle 0x7FC00000u))

/// <summary>
/// Whether a stretch is filled four samples at a time or one.
/// </summary>
type internal Form =
    | Scalar
    | Vector

module Evaluation =

    /// <summary>
    /// Makes a pool of slots, for any plan that needs no more.
    /// </summary>
    /// <param name="slots">The count of slots, at least one.</param>
    /// <param name="capacity">The most samples evaluated in one stretch, at least one.</param>
    /// <returns>The scratch, to be lent to evaluations one at a time.</returns>
    /// <remarks>
    /// A plan needs `Plan.nodeCount` slots, which is at most `Plan.nodeLimit`: a pool of that many serves every plan that can be made.
    /// </remarks>
    let pool slots capacity =
        let held = max 1 capacity
        { Capacity = held; Pool = Array.init (max 1 slots) (fun _ -> Array.zeroCreate (held + 4)) }

    /// <summary>
    /// Makes the buffers for a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="capacity">The most samples evaluated in one stretch, at least one.</param>
    /// <returns>The scratch, with as many slots as the plan has nodes.</returns>
    let scratch plan capacity = pool (Plan.nodeCount plan) capacity

    /// <summary>
    /// The slots a scratch holds.
    /// </summary>
    /// <param name="scratch">The scratch.</param>
    /// <returns>The count.</returns>
    let slots scratch = Array.length scratch.Pool

    /// <summary>
    /// The buffer of a node of a scope.
    /// </summary>
    /// <param name="pool">The slots.</param>
    /// <param name="scope">The scope.</param>
    /// <param name="index">The node's index in the scope.</param>
    /// <returns>The buffer.</returns>
    let private slotAt pool scope index = Array.item (scope.Offset + index) pool

    /// <summary>
    /// The one canonical not-a-number for any not-a-number, any other value unchanged.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The value, or the canonical not-a-number where it is not a number.</returns>
    let private canonical value =
        match Single.IsNaN value with
        | true -> BitConverter.UInt32BitsToSingle 0x7FC00000u
        | false -> value

    /// <summary>
    /// Fills a window of a buffer with a body, one sample at a time or four.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="body">The body.</param>
    /// <param name="buffer">The buffer.</param>
    /// <param name="offset">The index of the first element written.</param>
    /// <param name="count">The count of elements written.</param>
    let private fillWith form body buffer offset count =
        match form with
        | Scalar -> BlockApplication.fillNumbers body (Span<float32>(buffer, offset, count))
        | Vector -> BlockApplication.fillLanes body (Span<float32>(buffer, offset, count))

    /// <summary>
    /// Evaluates every node of a scope for a window of local samples, each node once, into the pool's buffers.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="scope">The scope.</param>
    /// <param name="pool">The slots.</param>
    /// <param name="first">The local sample of the window's first sample.</param>
    /// <param name="count">The count of samples.</param>
    let rec private runScope form hertz scope pool first count = runNodes form hertz scope pool first count 0

    /// <summary>
    /// Evaluates the nodes of a scope from an index on.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="scope">The scope.</param>
    /// <param name="pool">The slots.</param>
    /// <param name="first">The local sample of the window's first sample.</param>
    /// <param name="count">The count of samples.</param>
    /// <param name="index">The next node.</param>
    and private runNodes form hertz scope pool first count index =
        match index < Array.length scope.Nodes with
        | true ->
            runNode form hertz (Array.item index scope.Nodes) scope pool index first count
            runNodes form hertz scope pool first count (index + 1)
        | false -> ()

    /// <summary>
    /// Evaluates one node into its buffer.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="node">The node.</param>
    /// <param name="scope">The node's scope.</param>
    /// <param name="pool">The slots.</param>
    /// <param name="index">The node's index.</param>
    /// <param name="first">The local sample of the window's first sample.</param>
    /// <param name="count">The count of samples.</param>
    and private runNode form hertz node scope pool index first count =
        let slot = slotAt pool scope index
        match node with
        | Level bits -> Array.fill slot 0 count (BitConverter.UInt32BitsToSingle bits)
        | Ramp(start, finish, length, ease) ->
            let from = BitConverter.UInt32BitsToSingle start
            let upTo = BitConverter.UInt32BitsToSingle finish
            let rising = int (min (int64 count) (max 0L (length - first)))

            fillWith form { From = from; Rise = upTo - from; Length = float32 length; First = first; Shape = ease } slot 0 rising
            Array.fill slot rising (count - rising) upTo
        | Wave(phase, amplitude) ->
            fillWith form { Turns = phase; Hertz = hertz; First = first; Amplitude = BitConverter.UInt32BitsToSingle amplitude } slot 0 count
        | Sum(a, b) -> fillWith form { Augend = slotAt pool scope a; Addend = slotAt pool scope b } slot 0 count
        | Product(a, b) -> fillWith form { Multiplicand = slotAt pool scope a; Multiplier = slotAt pool scope b } slot 0 count
        | Power(exponent, octave) -> fillWith form { Exponent = slotAt pool scope exponent; Octave = BitConverter.UInt32BitsToSingle octave } slot 0 count
        | Bounded(low, high, flow) ->
            fillWith form { Floor = BitConverter.UInt32BitsToSingle low; Ceiling = BitConverter.UInt32BitsToSingle high; Source = slotAt pool scope flow } slot 0 count
        | Blend(weight, a, b) -> fillWith form { Mix = slotAt pool scope weight; Below = slotAt pool scope a; Above = slotAt pool scope b } slot 0 count
        | Legs(legs, last) -> runLegs form hertz legs last pool slot 0L first count

    /// <summary>
    /// Evaluates a sequence for a window of its own local samples: each leg and the last flow over the part of the window
    /// that falls in them, each part by the leg's own program from the leg's own start, copied into the sequence's buffer.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="hertz">The sample rate in hertz.</param>
    /// <param name="legs">The legs not yet passed.</param>
    /// <param name="last">The scope of the flow after the legs.</param>
    /// <param name="pool">The slots.</param>
    /// <param name="slot">The sequence's buffer.</param>
    /// <param name="legStart">The local sample at which the first leg named starts.</param>
    /// <param name="first">The local sample of the window's first sample.</param>
    /// <param name="count">The count of samples.</param>
    and private runLegs form hertz legs last pool slot legStart first count =
        let windowEnd = first + int64 count

        match legs with
        | leg :: restLegs ->
            let from = max first legStart
            let upTo = min windowEnd (legStart + leg.Length)

            if from < upTo then
                runScope form hertz leg.Within pool (from - legStart) (int (upTo - from))
                Array.blit (slotAt pool leg.Within leg.Within.Result) 0 slot (int (from - first)) (int (upTo - from))

            runLegs form hertz restLegs last pool slot (legStart + leg.Length) first count
        | [] ->
            let from = max first legStart

            if from < windowEnd then
                runScope form hertz last pool (from - legStart) (int (windowEnd - from))
                Array.blit (slotAt pool last last.Result) 0 slot (int (from - first)) (int (windowEnd - from))

    /// <summary>
    /// Fills a stretch of a block, at most as long as the scratch holds, from a sample on.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="scratch">The scratch.</param>
    /// <param name="local">The flow's local sample of the stretch's first sample; below zero the flow's start is held.</param>
    /// <param name="target">The block.</param>
    /// <param name="offset">The index of the stretch's first element.</param>
    /// <param name="count">The count of samples of the stretch.</param>
    let private stretch form plan scratch local target offset count =
        let program = Plan.programOf plan
        let hertz = float (Plan.hertzOf plan)
        let held = int (min (int64 count) (max 0L (0L - local)))
        let ahead = count - held
        let rootSlot = slotAt scratch.Pool program program.Result

        if held > 0 then
            runScope form hertz program scratch.Pool 0L 1
            let value = Array.item 0 rootSlot
            Array.fill target offset held (canonical value)

        if ahead > 0 then
            runScope form hertz program scratch.Pool (max local 0L) ahead
            fillWith form { Source = rootSlot; Skip = 0 } target (offset + held) ahead

    /// <summary>
    /// Fills a block in stretches of the scratch's capacity.
    /// </summary>
    /// <param name="form">Which form.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="scratch">The scratch.</param>
    /// <param name="start">The sample at which the flow starts.</param>
    /// <param name="first">The sample of the first element of the block's window.</param>
    /// <param name="offset">The index of the first element written.</param>
    /// <param name="length">The count of elements written.</param>
    /// <param name="target">The block.</param>
    /// <param name="written">The count of elements already written.</param>
    [<TailCall>]
    let rec private fillFrom form plan scratch start first offset length target written =
        match written < length with
        | true ->
            let count = min scratch.Capacity (length - written)
            stretch form plan scratch (first + int64 written - start) target (offset + written) count
            fillFrom form plan scratch start first offset length target (written + count)
        | false -> ()

    /// <summary>
    /// Fills a block with the values of a flow, four samples at a time where it can.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="scratch">The scratch made for the plan.</param>
    /// <param name="start">The sample at which the flow starts; a sample before it holds the value at the start.</param>
    /// <param name="first">The sample of the first element written.</param>
    /// <param name="offset">The index of the first element written.</param>
    /// <param name="length">The count of elements written.</param>
    /// <param name="target">The block.</param>
    /// <remarks>
    /// Closed form: the value at a sample needs only the integer sample and the start, so any cut of a block gives the
    /// same bits. The write into the lent block goes through BlockApplication and Array.fill and Array.blit on the
    /// scratch and the block; nothing is allocated.
    /// </remarks>
    let fill plan scratch start first offset length target = fillFrom Vector plan scratch start first offset length target 0

    /// <summary>
    /// Fills a block with the values of a flow, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="scratch">The scratch made for the plan.</param>
    /// <param name="start">The sample at which the flow starts; a sample before it holds the value at the start.</param>
    /// <param name="first">The sample of the first element written.</param>
    /// <param name="offset">The index of the first element written.</param>
    /// <param name="length">The count of elements written.</param>
    /// <param name="target">The block.</param>
    let fillScalar plan scratch start first offset length target = fillFrom Scalar plan scratch start first offset length target 0

    /// <summary>
    /// The value of a flow at one sample, read from the root's slot with nothing written to a block.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="scratch">The scratch lent for the evaluation, made for this plan or for any plan with no more nodes.</param>
    /// <param name="start">The sample at which the flow starts; a sample before it holds the value at the start.</param>
    /// <param name="sample">The sample.</param>
    /// <returns>The float32 that `fill` writes at that sample, bit for bit.</returns>
    /// <remarks>
    /// The same evaluation as `fill` of one sample, in the vector form: a sample before the start is the flow's first sample, and every not-a-number is the one canonical not-a-number, as in `fill`.
    /// It makes no array and no object, so a caller on a render path may call it for each sample it needs; the scratch is the caller's, written in full before it is read, and shared by no other call at the time.
    /// </remarks>
    let valueAt plan scratch start sample =
        let program = Plan.programOf plan
        let hertz = float (Plan.hertzOf plan)
        runScope Vector hertz program scratch.Pool (max (sample - start) 0L) 1
        canonical (Array.item 0 (slotAt scratch.Pool program program.Result))
