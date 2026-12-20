module Fonia.Output.Tests.PackingHashTests

open Xunit
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// The name beside the stored hash of an encoding, without dither: the evaluation in tools/hashes/output_hashes.py names it.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <returns>The file name without its extension.</returns>
let private nameOf encoding =
    match encoding with
    | FloatingPoint32 -> "output-float32"
    | Integer16 -> "output-int16"
    | Integer24Packed -> "output-int24"
    | Integer24In32 -> "output-int24-in-32"
    | Integer32 -> "output-int32"

/// <summary>
/// The 4105 samples of the stored signal packed in each encoding hash to what an independent evaluation in explicit binary64 arithmetic gives.
/// </summary>
[<Fact>]
let ``each encoding of the stored signal has the hash of the independent evaluation`` () =
    let signal = hashSignal ()
    same 4105 (Array.length signal)

    for encoding in encodings do
        same (storedHash (nameOf encoding)) (hashOf (packed encoding signal))
