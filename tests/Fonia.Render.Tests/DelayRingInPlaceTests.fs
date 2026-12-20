module Fonia.Render.Tests.DelayRingInPlaceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Samples made by hand: a fixed pattern of small whole fractions with some values below the cut-off, so that a stored cut value differs from a stored sample.
/// </summary>
/// <param name="seed">A number that moves the pattern.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let private samplesOf seed count =
    Array.init count (fun index ->
        match (index + seed) % 5 with
        | 0 -> 1.0e-30f
        | 3 -> -1.0e-30f
        | _ -> float32 ((index * 7919 + seed * 131) % 1000 - 500) / 37.0f)

/// <summary>
/// The blocks that a number of samples is cut into when the lengths of a cycle are taken in turn, the last one cut short.
/// </summary>
/// <param name="cycle">The lengths, each at least one.</param>
/// <param name="seed">The seed of the samples.</param>
/// <param name="total">The number of samples.</param>
/// <returns>The blocks in order.</returns>
let private blocksOf cycle seed total =
    let all = samplesOf seed total

    let rec cut position lengths =
        match position >= total, lengths with
        | true, _ -> []
        | false, [] -> cut position cycle
        | false, length :: rest ->
            let taken = min length (total - position)
            Array.sub all position taken :: cut (position + taken) rest

    cut 0 cycle

/// <summary>
/// The ring after blocks written one after the other, each by `write`.
/// </summary>
/// <param name="storage">What is stored.</param>
/// <param name="ring">The ring before.</param>
/// <param name="blocks">The blocks.</param>
/// <returns>The ring after.</returns>
let private persistent storage ring blocks =
    blocks |> List.fold (fun before block -> DelayRing.write storage (ReadOnlySpan<float32>(Array.ofSeq block)) before) ring

/// <summary>
/// The ring of a call written in place, one block after the other, and frozen.
/// </summary>
/// <param name="storage">What is stored.</param>
/// <param name="ring">The ring before.</param>
/// <param name="blocks">The blocks of the call.</param>
/// <returns>The ring the call returns.</returns>
let private inPlace storage ring blocks =
    let working = DelayRing.beginWriting (blocks |> List.sumBy Array.length) ring

    for block in blocks do
        match DelayRing.writeInPlace storage (ReadOnlySpan<float32>(block)) working with
        | Stored -> ()
        | BeyondTheCall -> failwith "a write of the test goes past the end of its call"

    match DelayRing.freeze working with
    | ValueSome frozen -> frozen
    | ValueNone -> failwith "a call of the test did not write what it promised"

/// <summary>
/// What a ring shows: its capacity, its block length, the samples written and the samples a read can reach, bit for bit.
/// </summary>
/// <param name="ring">The ring.</param>
/// <returns>The facts.</returns>
let private shown ring =
    DelayRing.capacity ring, DelayRing.blockLength ring, DelayRing.written ring, bitsOf (DelayRing.contents ring)

let private blockLengths = [ 1; 3; 8; 128 ]

let private capacities = [ 1; 2; 3; 7; 8; 9; 81; 82; 83; 127; 128; 129; 130; 255; 256; 257; 300 ]

let private priors = [ 0; 1; 9; 129; 700 ]

let private cycles = [ [ 1 ]; [ 7 ]; [ 82 ]; [ 128 ]; [ 3; 5; 8; 1 ]; [ 82; 82; 13 ] ]

let private totals = [ 1; 2; 7; 8; 9; 81; 82; 83; 127; 128; 129; 400; 1000 ]

/// <summary>
/// A ring written in place in the inner blocks of a call, then frozen, shows what the ring written by `write` block by block shows, at every capacity, block length, ring before the call, cut of the call into inner blocks and length of the call, and goes on showing the same after a further write.
/// </summary>
[<Fact>]
let ``a ring written in place equals a ring written block by block`` () =
    let differences =
        [ for storage in [ Verbatim; Cut ] do
              for blockLength in blockLengths do
                  for capacity in capacities do
                      for prior in priors do
                          let before = persistent storage (ringOf blockLength capacity) (blocksOf [ 5; 3 ] 1 prior)

                          for cycle in cycles do
                              for total in totals do
                                  let blocks = blocksOf cycle (total + prior) total
                                  let expected = persistent storage before blocks
                                  let actual = inPlace storage before blocks

                                  let further = blocksOf [ capacity + 1 ] 9 (capacity + 1)

                                  if shown expected <> shown actual
                                     || shown (persistent storage expected further) <> shown (persistent storage actual further) then
                                      yield $"{storage}, block {blockLength}, capacity {capacity}, before {prior}, cycle {cycle}, total {total}" ]

    same [] differences

/// <summary>
/// A call that writes no sample returns the very ring it was given, and the ring frozen is the same by content.
/// </summary>
[<Fact>]
let ``a call of no samples keeps the ring it was given`` () =
    for blockLength, capacity in [ 1, 1; 8, 8; 128, 300 ] do
        let ring = persistent Verbatim (ringOf blockLength capacity) (blocksOf [ 4 ] 2 50)
        let working = DelayRing.beginWriting 0 ring
        Assert.True(Object.ReferenceEquals(ring, working))

        match DelayRing.freeze working with
        | ValueSome frozen -> same (shown ring) (shown frozen)
        | ValueNone -> Assert.Fail "a ring that was written as promised was not frozen"

/// <summary>
/// A read of the ring of a call, at distances back across a block and its neighbours, gives after every inner block what a read of the ring written by `write` up to that block gives, bit for bit: a read after a write sees the write.
/// </summary>
[<Fact>]
let ``a read during the call sees every block written so far`` () =
    let differences =
        [ for blockLength, capacity in [ 1, 1; 3, 7; 8, 20; 128, 129; 128, 300; 82, 82; 8, 9 ] do
              for cycle in [ [ 1 ]; [ 5 ]; [ 8 ]; [ 3; 5; 8; 1 ] ] do
                  let before = persistent Cut (ringOf blockLength capacity) (blocksOf [ 4 ] 2 33)
                  let blocks = blocksOf cycle 5 200
                  let working = DelayRing.beginWriting 200 before

                  let references =
                      blocks
                      |> List.scan (fun reference block -> DelayRing.write Cut (ReadOnlySpan<float32>(Array.ofSeq block)) reference) before
                      |> List.tail

                  for index, block in List.indexed blocks do
                      let reference = references[index]

                      match DelayRing.writeInPlace Cut (ReadOnlySpan<float32>(block)) working with
                      | Stored -> ()
                      | BeyondTheCall -> yield $"refused at block {index}"

                      for ago in List.distinct [ 1; 2; capacity / 2 + 1; blockLength; blockLength + 1; capacity - 1; capacity ] |> List.filter (fun ago -> ago >= 1 && ago <= capacity) do
                          for length in List.distinct [ 1; min ago 3; min ago blockLength ] do
                              let target = Array.create length sentinel
                              let expected = Array.create length sentinel

                              let refused =
                                  match DelayRing.read ago working (Span<float32>(target)), DelayRing.read ago reference (Span<float32>(expected)) with
                                  | Filled, Filled -> false
                                  | first, second -> first <> second

                              if refused || bitsOf target <> bitsOf expected then
                                  yield $"block {blockLength}, capacity {capacity}, cycle {cycle}, after block {index}, ago {ago}, length {length}" ]

    same [] differences

/// <summary>
/// A fractional read of the ring of a call gives after every inner block what the ring written by `write` gives, bit for bit.
/// </summary>
[<Fact>]
let ``a fractional read during the call sees every block written so far`` () =
    let rate =
        match SampleRate.create 1 with
        | Ok rate -> rate
        | Error error -> failwith $"a rate of the test is refused: %A{error}"

    let range =
        match DelayRange.create 4.0f 20.0f with
        | Ok range -> range
        | Error fault -> failwith $"a range of the test is refused: %A{fault}"

    let capacity = DelayRange.ringCapacity range
    let driving = Array.init 4 (fun index -> 4.25f + 3.5f * float32 index)

    let differences =
        [ for blockLength in [ 3; 8; 128 ] do
              let before = persistent Verbatim (ringOf blockLength capacity) (blocksOf [ 4 ] 2 33)
              let blocks = blocksOf [ 4 ] 6 100
              let working = DelayRing.beginWriting 100 before

              let references =
                  blocks
                  |> List.scan (fun reference block -> DelayRing.write Verbatim (ReadOnlySpan<float32>(Array.ofSeq block)) reference) before
                  |> List.tail

              for index, block in List.indexed blocks do
                  let reference = references[index]
                  DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(block)) working |> ignore

                  let target = Array.create 4 sentinel
                  let expected = Array.create 4 sentinel
                  let drivingMemory = ReadOnlyMemory<float32>(driving)

                  let outcomes =
                      DelayRing.readFractional rate range drivingMemory working (Span<float32>(target)),
                      DelayRing.readFractional rate range drivingMemory reference (Span<float32>(expected))

                  if outcomes <> (Interpolated, Interpolated) || bitsOf target <> bitsOf expected then
                      yield $"block {blockLength}, after block {index}" ]

    same [] differences

/// <summary>
/// Many calls one after the other, each from the ring the one before returned, with a call much longer than the capacity among them, show at the end what the textbook delay shows.
/// </summary>
[<Fact>]
let ``repeated calls over a ring many times its capacity agree with the textbook delay`` () =
    for blockLength, capacity in [ 1, 1; 3, 5; 8, 8; 8, 9; 128, 130; 128, 257 ] do
        let calls = [ 1; capacity; capacity + 1; 17; 4 * capacity + 3; 2; 0; 1000; 5 ]

        let ring, history =
            calls
            |> List.fold
                (fun (ring, history) total ->
                    let blocks = blocksOf [ max 1 (min capacity 82) ] (history |> Array.length) total
                    inPlace Verbatim ring blocks, Array.append history (Array.concat blocks))
                (ringOf blockLength capacity, Array.empty)

        Assert.True(agreesWithPlain history ring, $"block {blockLength}, capacity {capacity}")
        same (history |> Array.length |> int64) (DelayRing.written ring)

/// <summary>
/// A write that goes past the end of the call it was made ready for stores nothing and is refused, a ring that was not made ready for a call refuses every write, and a ring not written to the end of its call is not frozen.
/// </summary>
[<Fact>]
let ``a write beyond the call is refused with nothing stored`` () =
    let ring = persistent Verbatim (ringOf 8 20) (blocksOf [ 4 ] 2 30)
    let working = DelayRing.beginWriting 10 ring
    let before = bitsOf (DelayRing.contents working)
    let ten = samplesOf 4 10
    let eleven = samplesOf 4 11

    same BeyondTheCall (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(eleven)) working)
    same before (bitsOf (DelayRing.contents working))
    same (DelayRing.written ring) (DelayRing.written working)
    same ValueNone (DelayRing.freeze working |> ValueOption.map (fun _ -> ()))
    same Stored (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.sub ten 0 6)) working)
    same BeyondTheCall (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.sub ten 0 5)) working)
    same ValueNone (DelayRing.freeze working |> ValueOption.map (fun _ -> ()))
    same Stored (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.sub ten 0 4)) working)
    same (ValueSome()) (DelayRing.freeze working |> ValueOption.map (fun _ -> ()))
    same BeyondTheCall (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.sub ten 0 1)) ring)
    same Stored (DelayRing.writeInPlace Verbatim ReadOnlySpan<float32>.Empty ring)

/// <summary>
/// The ring given to a call is not changed by it, and the rings two calls return from the one ring share no array that either writes: each shows what `write` shows, whatever the other call wrote, and each can be continued twice.
/// </summary>
[<Fact>]
let ``two calls from one ring return rings that do not affect each other or the ring given`` () =
    let differences =
        [ for blockLength, capacity in [ 1, 1; 8, 8; 8, 20; 128, 130; 82, 300 ] do
              let given = persistent Cut (ringOf blockLength capacity) (blocksOf [ 4 ] 2 77)
              let shownGiven = shown given
              let firstBlocks = blocksOf [ 5 ] 11 300
              let secondBlocks = blocksOf [ 5 ] 12 300
              let first = inPlace Cut given firstBlocks
              let second = inPlace Cut given secondBlocks
              let again = inPlace Cut given firstBlocks

              let furtherFirst = blocksOf [ 7 ] 21 40
              let furtherSecond = blocksOf [ 7 ] 22 40

              if shown given <> shownGiven then yield $"given ring changed, block {blockLength} capacity {capacity}"
              if shown first <> shown (persistent Cut given firstBlocks) then yield $"first, block {blockLength} capacity {capacity}"
              if shown second <> shown (persistent Cut given secondBlocks) then yield $"second, block {blockLength} capacity {capacity}"
              if shown first <> shown again then yield $"first again, block {blockLength} capacity {capacity}"

              let firstThenFirst = inPlace Cut first furtherFirst
              let secondThenSecond = inPlace Cut second furtherSecond
              let firstThenSecond = inPlace Cut first furtherSecond

              if shown firstThenFirst <> shown (persistent Cut (persistent Cut given firstBlocks) furtherFirst) then
                  yield $"first then first, block {blockLength} capacity {capacity}"

              if shown secondThenSecond <> shown (persistent Cut (persistent Cut given secondBlocks) furtherSecond) then
                  yield $"second then second, block {blockLength} capacity {capacity}"

              if shown firstThenSecond <> shown (persistent Cut (persistent Cut given firstBlocks) furtherSecond) then
                  yield $"first then second, block {blockLength} capacity {capacity}"

              if shown first <> shown (persistent Cut given firstBlocks) then
                  yield $"first changed by what came after, block {blockLength} capacity {capacity}" ]

    same [] differences

/// <summary>
/// The writing functions of a ring are not part of the public surface: the assembly shows no public method of those names on the ring's module, so a later change cannot expose them quietly.
/// </summary>
[<Fact>]
let ``the writing functions of a ring are not public`` () =
    let ringModule =
        typeof<DelayRing>.Assembly.GetTypes()
        |> Array.filter (fun found -> found.FullName = "Fonia.Render.DelayRingModule")

    same 1 ringModule.Length

    let publicNames =
        ringModule[0].GetMethods(System.Reflection.BindingFlags.Public ||| System.Reflection.BindingFlags.Static)
        |> Array.map _.Name

    same true (publicNames |> Array.contains "write")

    for name in [ "beginWriting"; "writeInPlace"; "freeze" ] do
        same (name, false) (name, Array.contains name publicNames)
