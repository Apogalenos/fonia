[<Xunit.Collection("allocation")>]
module Fonia.Output.Tests.PackingAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// A call allocates the same number of bytes at every block length, whatever the encoding, and no more than the one result it returns (24 bytes: the JIT may place that result on the stack, and then it is nothing).
/// </summary>
[<Fact>]
let ``packing allocates nothing in proportion to the block`` () =
    let signal = hashSignal ()

    let measured =
        [ for encoding in encodings do
              for length in [ 0; 1; 127; 128; 129; 4000 ] do
                  let source = Array.sub signal 0 length
                  let target = Array.zeroCreate (int (SampleEncoding.byteCount encoding length))

                  yield
                      bytesOf (fun () -> Packing.pack encoding (ReadOnlySpan<float32>(source)) (Span<byte>(target)) |> ignore) ]

    same 1 (measured |> List.distinct |> List.length)
    Assert.True(List.max measured <= 24L, $"%A{measured}")
