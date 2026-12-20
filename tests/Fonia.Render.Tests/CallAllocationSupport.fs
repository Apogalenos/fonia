module Fonia.Render.Tests.CallAllocationSupport

open System
open Fonia.Patch
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Tests.Allocation

/// <summary>
/// The bytes of an array of a number of elements of a size each on a 64-bit runtime: a header of 24 bytes, rounded up to eight.
/// </summary>
/// <param name="elementBytes">The size of one element.</param>
/// <param name="count">The number of elements.</param>
/// <returns>The bytes.</returns>
let arrayBytes elementBytes count = (24L + int64 elementBytes * int64 count + 7L) / 8L * 8L

let ringRecordBytes =
    let ring = ringOf 8 8
    let source = [| 1.0f |]

    bytesOf (fun () -> DelayRing.write Verbatim (ReadOnlySpan<float32>(source)) ring |> ignore) - arrayBytes 4 1

let stateRecordBytes = 40L

/// <summary>
/// The number of complete blocks a ring keeps when its newest, incomplete block has a number of samples, counted from the definition: the blocks that cover what the capacity needs beyond the incomplete block.
/// </summary>
/// <param name="capacity">The capacity of the ring.</param>
/// <param name="blockLength">The block length of the ring.</param>
/// <param name="tailLength">The samples of the incomplete block.</param>
/// <returns>The number of blocks.</returns>
let blocksNeeded capacity blockLength tailLength =
    match capacity <= tailLength with
    | true -> 0
    | false -> (capacity - tailLength + blockLength - 1) / blockLength

/// <summary>
/// The bytes the writes of one call allocate for one ring, counted from the source of the ring of a call: the ring of the call, the array of references to the old blocks and the new blocks, the new blocks, the new tail, the ring returned, and the array of the blocks it keeps when that is fewer.
/// </summary>
/// <param name="ring">The ring before the call.</param>
/// <param name="length">The samples the call writes to it, in all its inner blocks.</param>
/// <returns>The bytes.</returns>
let ringCallBytes ring length =
    match length with
    | 0 -> 0L
    | _ ->
        let blockLength = DelayRing.blockLength ring
        let capacity = DelayRing.capacity ring
        let written = DelayRing.written ring
        let tail = int (written % int64 blockLength)
        let known = min (int (written / int64 blockLength)) (blocksNeeded capacity blockLength tail)
        let total = tail + length
        let completed = total / blockLength
        let rest = total % blockLength
        let kept = min (known + completed) (blocksNeeded capacity blockLength rest)

        let references =
            match completed with
            | 0 -> 0L
            | _ -> arrayBytes 8 (known + completed) + int64 completed * arrayBytes 4 blockLength

        let newTail =
            match rest with
            | 0 -> 0L
            | _ -> arrayBytes 4 rest

        let trimmed =
            match kept < known + completed, kept with
            | false, _ -> 0L
            | true, 0 -> 0L
            | true, _ -> arrayBytes 8 kept

        ringRecordBytes + references + newTail + ringRecordBytes + trimmed

/// <summary>
/// The bytes the result of a call holds, measured: the layout of a result is the runtime's.
/// </summary>
/// <param name="state">A state.</param>
/// <returns>The bytes.</returns>
let resultBytes state =
    bytesOf (fun () -> GC.KeepAlive(Result<State, StepFault>.Ok state))

/// <summary>
/// The bytes a call over a voice allocates, counted from the source of the step written in place: the one result, the one record of the next state, the array of its cells, the array of its rings, what each ring of the call allocates, and the lists of the partials of a bank.
/// </summary>
/// <param name="bankPartials">The partials of every bank in the plan.</param>
/// <param name="length">The samples of the call.</param>
/// <param name="state">The state before the call.</param>
/// <returns>The bytes; for a call of no samples nothing.</returns>
let callBytes bankPartials length state =
    match length with
    | 0 -> 0L
    | _ ->
        let cells = List.length (State.cells state)
        let rings = State.rings state
        let cellBytes = if cells > 0 then arrayBytes 4 cells else 0L
        let ringArrayBytes = if List.isEmpty rings then 0L else arrayBytes 8 (List.length rings)
        let writes = rings |> List.sumBy (fun ring -> ringCallBytes ring length)
        let bankLists = 2L * 32L * int64 bankPartials
        resultBytes state + stateRecordBytes + cellBytes + bankLists + ringArrayBytes + writes

/// <summary>
/// The bytes a call of a stated length allocates, measured.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="workspace">The workspace.</param>
/// <param name="state">The state before.</param>
/// <param name="length">The samples of the call.</param>
/// <returns>The bytes.</returns>
let callBytesMeasured plan workspace state length =
    let first = Array.zeroCreate length
    let second = Array.zeroCreate length

    bytesOf (fun () -> GC.KeepAlive(Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>(second))))

/// <summary>
/// The lines that say where the bytes of calls differ from the count, for a plan, the lengths of calls and the states a call starts from: the first state, and the states after one call and after two.
/// </summary>
/// <param name="name">The name of the voice.</param>
/// <param name="bankPartials">The partials of every bank in the plan.</param>
/// <param name="plan">The plan.</param>
/// <param name="lengths">The lengths of the calls.</param>
/// <returns>One line for each call whose bytes differ from the count; none when they all agree.</returns>
let differencesOf name bankPartials plan lengths =
    let workspace = workspaceOf plan
    let initial = initialOf plan

    [ for length in lengths do
          let _, _, later = stepBlock plan workspace initial length
          let _, _, onward = stepBlock plan workspace later length

          for label, state in [ "first", initial; "after one call", later; "after two calls", onward ] do
              let expected = callBytes bankPartials length state
              let actual = callBytesMeasured plan workspace state length

              if expected <> actual then
                  yield $"{name}, a call of {length}, {label}: expected {expected} bytes but got {actual}" ]
