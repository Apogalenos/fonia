namespace Fonia.Kernels

open System
open System.Runtime.Intrinsics

/// <summary>
/// A body applied to every element of a block: one function on an element and the same function on four lanes.
/// </summary>
type IBlockBody<'S when 'S: struct> =
    /// <summary>The body on one element.</summary>
    /// <param name="value">The element.</param>
    /// <returns>The result.</returns>
    abstract Number: value: 'S -> float32
    /// <summary>The same body on four lanes, each lane as Number gives it.</summary>
    /// <param name="values">The four elements.</param>
    /// <returns>The four results.</returns>
    abstract Lanes: values: Vector128<'S> -> Vector128<float32>

/// <summary>
/// A body applied to every number of a block: one function on a number and the same function on four lanes.
/// </summary>
type IMapBody = IBlockBody<float32>

/// <summary>
/// A body applied to every phase of a block given as steps: one function on the steps of a phase and the same function
/// on four lanes.
/// </summary>
type IPhaseBody = IBlockBody<uint32>

/// <summary>
/// A body generated from the position in a block: one function on an index and the same function on four consecutive
/// indices, for a block that has no source, such as the values of a ramp.
/// </summary>
type IIndexBody =
    /// <summary>The body at one index.</summary>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The value.</returns>
    abstract Number: index: int -> float32
    /// <summary>The same body at four consecutive indices, each as Number gives it.</summary>
    /// <param name="first">The index of the first lane; the others follow.</param>
    /// <returns>The four values.</returns>
    abstract Lanes: first: int -> Vector128<float32>

/// <summary>
/// A body over phases that run on from one sample to the next: the wave at a phase, and the steps the phase advances
/// after the sample at an index.
/// </summary>
/// <remarks>
/// The phase of the sample at index n is the start plus the sum of the increments of the indices before n, an exact
/// integer sum modulo 2 to the power 32, so a block of any length, cut anywhere, gives the same phases.
/// </remarks>
type IUnfoldBody =
    /// <summary>The wave at the phase of some steps.</summary>
    /// <param name="steps">The steps.</param>
    /// <returns>The value.</returns>
    abstract Number: steps: uint32 -> float32
    /// <summary>The same wave at four phases, each lane as Number gives it.</summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <returns>The four values.</returns>
    abstract Lanes: steps: Vector128<uint32> -> Vector128<float32>
    /// <summary>The steps the phase advances after the sample at an index.</summary>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The steps.</returns>
    abstract Increment: index: int -> uint32

/// <summary>
/// A body over a phase that runs on and is moved by a block of modulating values: the wave at a phase and a modulating
/// value, and the steps the phase advances after the sample at an index.
/// </summary>
/// <remarks>
/// The phase that runs on is the carrier's alone, as in IUnfoldBody; the modulating value moves only the sample taken at
/// that phase, never the phase that runs on, so a block cut anywhere still gives the same bits.
/// </remarks>
type IModulatedBody =
    /// <summary>The wave at the phase of some steps moved by a modulating value.</summary>
    /// <param name="steps">The steps.</param>
    /// <param name="modulation">The modulating value.</param>
    /// <returns>The value.</returns>
    abstract Number: steps: uint32 * modulation: float32 -> float32
    /// <summary>The same wave at four phases and four modulating values, each lane as Number gives it.</summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="modulation">The four modulating values.</param>
    /// <returns>The four values.</returns>
    abstract Lanes: steps: Vector128<uint32> * modulation: Vector128<float32> -> Vector128<float32>
    /// <summary>The steps the phase advances after the sample at an index.</summary>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The steps.</returns>
    abstract Increment: index: int -> uint32

/// <summary>
/// A body applied to every pair of numbers read from two blocks: one function on two numbers and the same function on
/// four lanes of each.
/// </summary>
type IPairBody =
    /// <summary>The body on one number of each block.</summary>
    /// <param name="first">The number of the first block.</param>
    /// <param name="second">The number of the second block.</param>
    /// <returns>The result.</returns>
    abstract Number: first: float32 * second: float32 -> float32
    /// <summary>The same body on four lanes of each block, each lane as Number gives it.</summary>
    /// <param name="first">Four numbers of the first block.</param>
    /// <param name="second">Four numbers of the second block.</param>
    /// <returns>The four results.</returns>
    abstract Lanes: first: Vector128<float32> * second: Vector128<float32> -> Vector128<float32>

/// <summary>
/// A body over a block with a state that runs on from one sample to the next: one sample and the state before it give the
/// number written and the state after it.
/// </summary>
/// <remarks>
/// The state is any struct (one float32 for a one-pole, two numbers for a biquad); the body applies the cut-off of ADR-0009
/// where it writes the state. A recurrence in time has no lane form.
/// </remarks>
type IRecurrenceBody<'S when 'S: struct> =
    /// <summary>The body on one sample.</summary>
    /// <param name="state">The state before the sample.</param>
    /// <param name="value">The sample read.</param>
    /// <returns>The number written and the state after the sample.</returns>
    abstract Step: state: 'S * value: float32 -> struct (float32 * 'S)

/// <summary>
/// A body over a block with a state that runs on, moved by a second block of control values read at the same index: the
/// sample, its control value and the state before them give the number written and the state after.
/// </summary>
/// <remarks>
/// The control block is the moving gain or cut-off of a filter; as in IRecurrenceBody the body writes the state with the
/// cut-off of ADR-0009 and the shape has no lane form.
/// </remarks>
type IControlledRecurrenceBody<'S when 'S: struct> =
    /// <summary>The body on one sample and its control value.</summary>
    /// <param name="state">The state before the sample.</param>
    /// <param name="value">The sample read.</param>
    /// <param name="control">The control value at the same index.</param>
    /// <returns>The number written and the state after the sample.</returns>
    abstract Step: state: 'S * value: float32 * control: float32 -> struct (float32 * 'S)

module BlockApplication =

    /// <summary>
    /// Applies a body to one number after another from an index up to a limit.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <param name="index">The next element to process.</param>
    /// <param name="limit">The number of elements to process.</param>
    [<TailCall>]
    let rec private applyNumbers<'B, 'S when 'B: struct and 'B :> IBlockBody<'S>> (body: 'B) (source: ReadOnlySpan<'S>) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            target[index] <- body.Number source[index]
            applyNumbers body source target (index + 1) limit
        | false -> ()

    /// <summary>
    /// Applies a body to four lanes after another from an index up to a limit that is a multiple of four.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <param name="index">The first element of the next group.</param>
    /// <param name="limit">The number of elements to process.</param>
    [<TailCall>]
    let rec private applyLanes<'B, 'S when 'B: struct and 'B :> IBlockBody<'S>> (body: 'B) (source: ReadOnlySpan<'S>) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            body.Lanes(Vector128.Create(values = source.Slice(index, 4))).CopyTo(target.Slice(index, 4))
            applyLanes body source target (index + 4) limit
        | false -> ()

    /// <summary>
    /// Applies a body to a block one number at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <remarks>
    /// As many elements are processed as both spans hold; none is written beyond that.
    /// </remarks>
    let mapNumbers<'B, 'S when 'B: struct and 'B :> IBlockBody<'S>> (body: 'B) (source: ReadOnlySpan<'S>) (target: Span<float32>) =
        applyNumbers body source target 0 (min source.Length target.Length)

    /// <summary>
    /// Applies a body to a block four lanes at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    let mapLanes<'B, 'S when 'B: struct and 'B :> IBlockBody<'S>> (body: 'B) (source: ReadOnlySpan<'S>) (target: Span<float32>) =
        let count = min source.Length target.Length
        let full = count / 4 * 4
        applyLanes body source target 0 full

        match count - full with
        | 0 -> ()
        | 1 ->
            let values = body.Lanes(Vector128<'S>.Zero.WithElement(0, source[full]))
            target[full] <- values.GetElement 0
        | 2 ->
            let values = body.Lanes(Vector128<'S>.Zero.WithElement(0, source[full]).WithElement(1, source[full + 1]))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
        | _ ->
            let values = body.Lanes(Vector128<'S>.Zero.WithElement(0, source[full]).WithElement(1, source[full + 1]).WithElement(2, source[full + 2]))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2

    /// <summary>
    /// Fills a block from an index up to a limit, one value at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The next index to fill.</param>
    /// <param name="limit">The number of elements to fill.</param>
    [<TailCall>]
    let rec private fillNumbersFrom<'B when 'B: struct and 'B :> IIndexBody> (body: 'B) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            target[index] <- body.Number index
            fillNumbersFrom body target (index + 1) limit
        | false -> ()

    /// <summary>
    /// Fills a block four values at a time up to a limit that is a multiple of four.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The index of the first value of the next group.</param>
    /// <param name="limit">The number of elements to fill.</param>
    [<TailCall>]
    let rec private fillLanesFrom<'B when 'B: struct and 'B :> IIndexBody> (body: 'B) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            body.Lanes(index).CopyTo(target.Slice(index, 4))
            fillLanesFrom body target (index + 4) limit
        | false -> ()

    /// <summary>
    /// Fills a block with a body generated from the index, one value at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillNumbers body target = fillNumbersFrom body target 0 target.Length

    /// <summary>
    /// Fills a block with a body generated from the index, four values at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <remarks>
    /// The tail of fewer than four values is the first lanes of one more group, of which only the real lanes are written.
    /// </remarks>
    let fillLanes body (target: Span<float32>) =
        let full = target.Length / 4 * 4
        fillLanesFrom body target 0 full

        match target.Length - full with
        | 0 -> ()
        | 1 -> target[full] <- body.Lanes(full).GetElement 0
        | 2 ->
            let values = body.Lanes full
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
        | _ ->
            let values = body.Lanes full
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2

    /// <summary>
    /// Fills a range of a block with a body generated from the index: four values at a time while four remain, the rest
    /// one at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The first index to fill.</param>
    /// <param name="limit">The index after the last element to fill.</param>
    /// <remarks>
    /// Fills the elements from index up to limit: four at a time while four remain, the rest one at a time; precondition
    /// index &lt;= limit; each lane is body.Lanes of its first index, so the stretch alone is touched.
    /// </remarks>
    let fillRange body target index limit =
        let full = index + (limit - index) / 4 * 4
        fillLanesFrom body target index full
        fillNumbersFrom body target full limit

    /// <summary>
    /// Unfolds a phase over a block one sample at a time, carrying the phase through the recursion.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The next index to fill.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldNumbersFrom<'B when 'B: struct and 'B :> IUnfoldBody> (body: 'B) (target: Span<float32>) index limit steps =
        match index < limit with
        | true ->
            target[index] <- body.Number steps
            unfoldNumbersFrom body target (index + 1) limit (steps + body.Increment index)
        | false -> steps

    /// <summary>
    /// Unfolds a phase over a block four samples at a time up to a limit that is a multiple of four: the four phases are
    /// the running sum of four increments, exact integers, and the wave is taken of the four at once.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The index of the first sample of the next group.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldLanesFrom<'B when 'B: struct and 'B :> IUnfoldBody> (body: 'B) (target: Span<float32>) index limit steps =
        match index < limit with
        | true ->
            let second = steps + body.Increment index
            let third = second + body.Increment(index + 1)
            let fourth = third + body.Increment(index + 2)
            body.Lanes(Vector128.Create(steps, second, third, fourth)).CopyTo(target.Slice(index, 4))
            unfoldLanesFrom body target (index + 4) limit (fourth + body.Increment(index + 3))
        | false -> steps

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, so that the next block can begin there.</returns>
    let unfoldNumbers body start target =
        let (Phase.Phase steps) = start
        Phase.ofSteps (unfoldNumbersFrom body target 0 target.Length steps)

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, four samples at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as unfoldNumbers gives it.</returns>
    /// <remarks>
    /// The increments are the body's own scalar function, summed as exact integers, so the phases are those of the scalar
    /// form and only the wave is taken four at a time. The tail of fewer than four samples is padded with zero phases in
    /// the unused lanes, and only its real lanes are written.
    /// </remarks>
    let unfoldLanes body start (target: Span<float32>) =
        let (Phase.Phase steps) = start
        let full = target.Length / 4 * 4
        let atTail = unfoldLanesFrom body target 0 full steps

        match target.Length - full with
        | 0 -> Phase.ofSteps atTail
        | 1 ->
            target[full] <- (body.Lanes(Vector128.Create(atTail, 0u, 0u, 0u))).GetElement 0
            Phase.ofSteps (atTail + body.Increment full)
        | 2 ->
            let second = atTail + body.Increment full
            let values = body.Lanes(Vector128.Create(atTail, second, 0u, 0u))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            Phase.ofSteps (second + body.Increment(full + 1))
        | _ ->
            let second = atTail + body.Increment full
            let third = second + body.Increment(full + 1)
            let values = body.Lanes(Vector128.Create(atTail, second, third, 0u))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2
            Phase.ofSteps (third + body.Increment(full + 2))

    /// <summary>
    /// Unfolds a phase over a block moved by modulating values, one sample at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="modulation">The modulating values.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The next index to fill.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldModulatedNumbersFrom<'B when 'B: struct and 'B :> IModulatedBody> (body: 'B) (modulation: ReadOnlySpan<float32>) (target: Span<float32>) index limit steps =
        match index < limit with
        | true ->
            target[index] <- body.Number(steps, modulation[index])
            unfoldModulatedNumbersFrom body modulation target (index + 1) limit (steps + body.Increment index)
        | false -> steps

    /// <summary>
    /// Unfolds a phase over a block moved by modulating values, four samples at a time up to a limit that is a multiple
    /// of four.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="modulation">The modulating values.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The index of the first sample of the next group.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldModulatedLanesFrom<'B when 'B: struct and 'B :> IModulatedBody> (body: 'B) (modulation: ReadOnlySpan<float32>) (target: Span<float32>) index limit steps =
        match index < limit with
        | true ->
            let second = steps + body.Increment index
            let third = second + body.Increment(index + 1)
            let fourth = third + body.Increment(index + 2)
            body.Lanes(Vector128.Create(steps, second, third, fourth), Vector128.Create(values = modulation.Slice(index, 4))).CopyTo(target.Slice(index, 4))
            unfoldModulatedLanesFrom body modulation target (index + 4) limit (fourth + body.Increment(index + 3))
        | false -> steps

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, moved by modulating values, one sample at a time: the oracle of
    /// the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="modulation">The modulating values, one for each sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, so that the next block can begin there.</returns>
    /// <remarks>
    /// As many samples are made as both spans hold; none is written beyond that, and the phase returned is that after the
    /// last of them.
    /// </remarks>
    let unfoldModulatedNumbers body start (modulation: ReadOnlySpan<float32>) (target: Span<float32>) =
        let (Phase.Phase steps) = start
        Phase.ofSteps (unfoldModulatedNumbersFrom body modulation target 0 (min modulation.Length target.Length) steps)

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, moved by modulating values, four samples at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="modulation">The modulating values, one for each sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as unfoldModulatedNumbers gives it.</returns>
    /// <remarks>
    /// The tail of fewer than four samples is padded with zero phases and zero modulating values in the unused lanes, and
    /// only its real lanes are written.
    /// </remarks>
    let unfoldModulatedLanes body start (modulation: ReadOnlySpan<float32>) (target: Span<float32>) =
        let (Phase.Phase steps) = start
        let count = min modulation.Length target.Length
        let full = count / 4 * 4
        let atTail = unfoldModulatedLanesFrom body modulation target 0 full steps

        match count - full with
        | 0 -> Phase.ofSteps atTail
        | 1 ->
            target[full] <- (body.Lanes(Vector128.Create(atTail, 0u, 0u, 0u), Vector128.Create(modulation[full], 0.0f, 0.0f, 0.0f))).GetElement 0
            Phase.ofSteps (atTail + body.Increment full)
        | 2 ->
            let second = atTail + body.Increment full
            let values = body.Lanes(Vector128.Create(atTail, second, 0u, 0u), Vector128.Create(modulation[full], modulation[full + 1], 0.0f, 0.0f))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            Phase.ofSteps (second + body.Increment(full + 1))
        | _ ->
            let second = atTail + body.Increment full
            let third = second + body.Increment(full + 1)
            let values = body.Lanes(Vector128.Create(atTail, second, third, 0u), Vector128.Create(modulation[full], modulation[full + 1], modulation[full + 2], 0.0f))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2
            Phase.ofSteps (third + body.Increment(full + 2))

    /// <summary>
    /// Applies a body to a pair of numbers after another from an index up to a limit.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="first">The numbers of the first block.</param>
    /// <param name="second">The numbers of the second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <param name="index">The next element to process.</param>
    /// <param name="limit">The number of elements to process.</param>
    [<TailCall>]
    let rec private zipNumbersFrom<'B when 'B: struct and 'B :> IPairBody> (body: 'B) (first: ReadOnlySpan<float32>) (second: ReadOnlySpan<float32>) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            target[index] <- body.Number(first[index], second[index])
            zipNumbersFrom body first second target (index + 1) limit
        | false -> ()

    /// <summary>
    /// Applies a body to four pairs of lanes after another from an index up to a limit that is a multiple of four.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="first">The numbers of the first block.</param>
    /// <param name="second">The numbers of the second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <param name="index">The first element of the next group.</param>
    /// <param name="limit">The number of elements to process.</param>
    [<TailCall>]
    let rec private zipLanesFrom<'B when 'B: struct and 'B :> IPairBody> (body: 'B) (first: ReadOnlySpan<float32>) (second: ReadOnlySpan<float32>) (target: Span<float32>) index limit =
        match index < limit with
        | true ->
            body.Lanes(Vector128.Create(values = first.Slice(index, 4)), Vector128.Create(values = second.Slice(index, 4))).CopyTo(target.Slice(index, 4))
            zipLanesFrom body first second target (index + 4) limit
        | false -> ()

    /// <summary>
    /// Applies a body to two blocks one pair of numbers at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="first">The numbers of the first block.</param>
    /// <param name="second">The numbers of the second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// As many elements are processed as the three spans hold; none is written beyond that. Each element is read from both
    /// sources before it is written, so a target that is a source is safe.
    /// </remarks>
    let zipNumbers body first second target =
        zipNumbersFrom body first second target 0 (min (min first.Length second.Length) target.Length)

    /// <summary>
    /// Applies a body to two blocks four pairs of numbers at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="first">The numbers of the first block.</param>
    /// <param name="second">The numbers of the second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// The tail of fewer than four elements is padded with positive zero in the unused lanes of both blocks, and only its
    /// real lanes are written back, so nothing is read after it was written.
    /// </remarks>
    let zipLanes body (first: ReadOnlySpan<float32>) (second: ReadOnlySpan<float32>) (target: Span<float32>) =
        let count = min (min first.Length second.Length) target.Length
        let full = count / 4 * 4
        zipLanesFrom body first second target 0 full

        match count - full with
        | 0 -> ()
        | 1 ->
            let values = body.Lanes(Vector128.Create(first[full], 0.0f, 0.0f, 0.0f), Vector128.Create(second[full], 0.0f, 0.0f, 0.0f))
            target[full] <- values.GetElement 0
        | 2 ->
            let values = body.Lanes(Vector128.Create(first[full], first[full + 1], 0.0f, 0.0f), Vector128.Create(second[full], second[full + 1], 0.0f, 0.0f))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
        | _ ->
            let values = body.Lanes(Vector128.Create(first[full], first[full + 1], first[full + 2], 0.0f), Vector128.Create(second[full], second[full + 1], second[full + 2], 0.0f))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2

    /// <summary>
    /// Runs a recurrence over a block from an index up to a limit, carrying the state through the recursion.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <param name="index">The next index to process.</param>
    /// <param name="limit">The number of elements to process.</param>
    /// <param name="state">The state before the element at the index.</param>
    /// <returns>The state after the last element.</returns>
    [<TailCall>]
    let rec private recurrenceFrom<'B, 'S when 'S: struct and 'B: struct and 'B :> IRecurrenceBody<'S>> (body: 'B) (source: ReadOnlySpan<float32>) (target: Span<float32>) index limit (state: 'S) =
        match index < limit with
        | true ->
            let struct (value, next) = body.Step(state, source[index])
            target[index] <- value
            recurrenceFrom body source target (index + 1) limit next
        | false -> state

    /// <summary>
    /// Runs a recurrence over a block: each sample and the state before it give the number written and the next state.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The state before the first sample.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <returns>The state after the last sample, so that the next block can begin there.</returns>
    /// <remarks>
    /// As many samples are processed as both spans hold; each is read before it is written, so the target may be the
    /// source. A block of no samples gives the start back. A block cut anywhere gives the same bits and the same final
    /// state, because the state is the only thing carried.
    /// </remarks>
    let recurrence<'B, 'S when 'S: struct and 'B: struct and 'B :> IRecurrenceBody<'S>> (body: 'B) (start: 'S) (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        recurrenceFrom body source target 0 (min source.Length target.Length) start

    /// <summary>
    /// Runs a controlled recurrence over a block from an index up to a limit, carrying the state through the recursion.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="control">The control values read.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <param name="index">The next index to process.</param>
    /// <param name="limit">The number of elements to process.</param>
    /// <param name="state">The state before the element at the index.</param>
    /// <returns>The state after the last element.</returns>
    [<TailCall>]
    let rec private controlledRecurrenceFrom<'B, 'S when 'S: struct and 'B: struct and 'B :> IControlledRecurrenceBody<'S>> (body: 'B) (control: ReadOnlySpan<float32>) (source: ReadOnlySpan<float32>) (target: Span<float32>) index limit (state: 'S) =
        match index < limit with
        | true ->
            let struct (value, next) = body.Step(state, source[index], control[index])
            target[index] <- value
            controlledRecurrenceFrom body control source target (index + 1) limit next
        | false -> state

    /// <summary>
    /// Runs a recurrence moved by a block of control values: each sample, its control value and the state before them give
    /// the number written and the next state.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The state before the first sample.</param>
    /// <param name="control">The control values, one for each sample.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <returns>The state after the last sample, so that the next block can begin there.</returns>
    /// <remarks>
    /// As many samples are processed as the three spans hold; each source element and control value is read before the
    /// element is written, so the target may be either source.
    /// </remarks>
    let controlledRecurrence<'B, 'S when 'S: struct and 'B: struct and 'B :> IControlledRecurrenceBody<'S>> (body: 'B) (start: 'S) (control: ReadOnlySpan<float32>) (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        controlledRecurrenceFrom body control source target 0 (min (min control.Length source.Length) target.Length) start

/// <summary>
/// A body over a phase that runs on and sees the two increments that flank each sample: the wave at a phase, the
/// increment that led to the sample and the increment that leaves it, and the steps the phase advances after the sample
/// at an index.
/// </summary>
/// <remarks>
/// The increment that leaves the sample at index n is the one of index n, the increment that led to it is the one of
/// index n minus one (index minus one for the first sample of a block, read by the body from the clock, so a block cut
/// anywhere gives the same bits). A feature that straddles two samples, such as the step of a saw lying between them,
/// is seen by both samples through the same increment: the one of the interval that holds it.
/// </remarks>
type IUnfoldFlankedBody =
    /// <summary>The wave at the phase of some steps, flanked by two increments.</summary>
    /// <param name="steps">The steps.</param>
    /// <param name="led">The steps the phase advanced to reach this sample.</param>
    /// <param name="leaving">The steps the phase advances after this sample.</param>
    /// <returns>The value.</returns>
    abstract Number: steps: uint32 * led: uint32 * leaving: uint32 -> float32
    /// <summary>The same wave at four phases, each lane as Number gives it.</summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four values.</returns>
    abstract Lanes: steps: Vector128<uint32> * led: Vector128<uint32> * leaving: Vector128<uint32> -> Vector128<float32>
    /// <summary>The steps the phase advances after the sample at an index; the index minus one is asked for as well.</summary>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The steps.</returns>
    abstract Increment: index: int -> uint32

module FlankedApplication =

    /// <summary>
    /// Unfolds a phase over a block one sample at a time, carrying the phase and the increment that led to the sample.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The next index to fill.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <param name="led">The increment that led to the sample at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldNumbersFrom<'B when 'B: struct and 'B :> IUnfoldFlankedBody> (body: 'B) (target: Span<float32>) index limit steps led =
        match index < limit with
        | true ->
            let leaving = body.Increment index
            target[index] <- body.Number(steps, led, leaving)
            unfoldNumbersFrom body target (index + 1) limit (steps + leaving) leaving
        | false -> steps

    /// <summary>
    /// Unfolds a phase over a block four samples at a time up to a limit that is a multiple of four.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="target">The block written.</param>
    /// <param name="index">The index of the first sample of the next group.</param>
    /// <param name="limit">The number of elements to fill.</param>
    /// <param name="steps">The steps of the phase at the index.</param>
    /// <param name="led">The increment that led to the sample at the index.</param>
    /// <returns>The steps of the phase at the limit.</returns>
    [<TailCall>]
    let rec private unfoldLanesFrom<'B when 'B: struct and 'B :> IUnfoldFlankedBody> (body: 'B) (target: Span<float32>) index limit steps led =
        match index < limit with
        | true ->
            let first = body.Increment index
            let second = body.Increment(index + 1)
            let third = body.Increment(index + 2)
            let fourth = body.Increment(index + 3)
            let twoOn = steps + first + second

            body
                .Lanes(Vector128.Create(steps, steps + first, twoOn, twoOn + third), Vector128.Create(led, first, second, third), Vector128.Create(first, second, third, fourth))
                .CopyTo(target.Slice(index, 4))

            unfoldLanesFrom body target (index + 4) limit (twoOn + third + fourth) fourth
        | false -> steps

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, so that the next block can begin there.</returns>
    let unfoldNumbers body start target =
        let (Phase.Phase steps) = start
        Phase.ofSteps (unfoldNumbersFrom body target 0 target.Length steps (body.Increment(-1)))

    /// <summary>
    /// Fills a block with a wave of a phase that runs on, four samples at a time.
    /// </summary>
    /// <param name="body">The body.</param>
    /// <param name="start">The phase of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as unfoldNumbers gives it.</returns>
    /// <remarks>
    /// The tail of fewer than four samples is padded with zero phases and zero increments in the unused lanes, and only
    /// its real lanes are written.
    /// </remarks>
    let unfoldLanes body start (target: Span<float32>) =
        let (Phase.Phase steps) = start
        let full = target.Length / 4 * 4
        let atTail = unfoldLanesFrom body target 0 full steps (body.Increment(-1))
        let led = body.Increment(full - 1)

        match target.Length - full with
        | 0 -> Phase.ofSteps atTail
        | 1 ->
            let first = body.Increment full
            target[full] <- (body.Lanes(Vector128.Create(atTail, 0u, 0u, 0u), Vector128.Create(led, 0u, 0u, 0u), Vector128.Create(first, 0u, 0u, 0u))).GetElement 0
            Phase.ofSteps (atTail + first)
        | 2 ->
            let first = body.Increment full
            let second = body.Increment(full + 1)
            let values = body.Lanes(Vector128.Create(atTail, atTail + first, 0u, 0u), Vector128.Create(led, first, 0u, 0u), Vector128.Create(first, second, 0u, 0u))
            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            Phase.ofSteps (atTail + first + second)
        | _ ->
            let first = body.Increment full
            let second = body.Increment(full + 1)
            let third = body.Increment(full + 2)
            let values =
                body.Lanes(Vector128.Create(atTail, atTail + first, atTail + first + second, 0u), Vector128.Create(led, first, second, 0u), Vector128.Create(first, second, third, 0u))

            target[full] <- values.GetElement 0
            target[full + 1] <- values.GetElement 1
            target[full + 2] <- values.GetElement 2
            Phase.ofSteps (atTail + first + second + third)
