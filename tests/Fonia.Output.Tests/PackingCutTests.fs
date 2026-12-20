module Fonia.Output.Tests.PackingCutTests

open Xunit
open FsCheck.Xunit
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

let private lengths = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 63; 64; 65; 127; 128; 129; 1000 ]

/// <summary>
/// The pieces of an array cut after the given numbers of elements, each cut taken modulo what is left, so any list of numbers is a cut.
/// </summary>
/// <param name="cuts">The sizes of the pieces but the last, which takes the rest.</param>
/// <param name="samples">The array.</param>
/// <returns>The pieces, in order, which together are the array.</returns>
let private piecesOf cuts samples =
    let step (pieces, rest) size =
        let take = size % (Array.length rest + 1)
        Array.sub rest 0 take :: pieces, Array.sub rest take (Array.length rest - take)

    let pieces, last = List.fold step ([], samples) cuts
    List.rev (last :: pieces)

/// <summary>
/// Every length of the list packs to the bytes of the same samples packed one at a time.
/// </summary>
[<Fact>]
let ``a block of any length is its samples packed one at a time`` () =
    let signal = hashSignal ()

    for encoding in encodings do
        for length in lengths do
            let block = Array.sub signal 0 length
            let oneByOne = block |> Array.collect (fun sample -> packed encoding [| sample |])
            same (hashOf oneByOne) (hashOf (packed encoding block))

/// <summary>
/// A stream packed whole equals its cuts packed one after the other, at every split of a block of the signal in two.
/// </summary>
[<Fact>]
let ``every cut in two gives the bytes of the whole`` () =
    let block = Array.sub (hashSignal ()) 0 70

    for encoding in encodings do
        let whole = hashOf (packed encoding block)

        for split in 0..70 do
            let together = Array.append (packed encoding block[.. split - 1]) (packed encoding block[split..])
            same whole (hashOf together)

/// <summary>
/// Any cut of any block, with every float32 FsCheck draws (not-a-numbers and infinities among them), gives the same bytes.
/// </summary>
/// <param name="samples">The block.</param>
/// <param name="cuts">The sizes of the pieces.</param>
[<Property>]
let ``any cut of any block gives the bytes of the whole`` (samples: float32[]) (cuts: int list) =
    encodings
    |> List.forall (fun encoding ->
        let whole = packed encoding samples
        let pieces = piecesOf (cuts |> List.map abs) samples |> List.map (packed encoding) |> Array.concat
        whole = pieces)
