module Fonia.Output.Tests.EncodingTests

open Xunit
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// The width of each encoding is the one the specification's table states.
/// </summary>
[<Fact>]
let ``each encoding takes the number of bytes the table states`` () =
    same [ 4; 2; 3; 4; 4 ] (encodings |> List.map SampleEncoding.bytesPerSample)

/// <summary>
/// The bytes a block needs are the width times the count, at zero, one and a count whose product does not fit 32 bits.
/// </summary>
[<Fact>]
let ``the bytes a block needs are the width times the number of samples`` () =
    let counts = [ 0; 1; 2; 1000; 2147483647 ]

    let expected =
        [ for encoding in encodings do
              for count in counts do
                  yield int64 (SampleEncoding.bytesPerSample encoding) * int64 count ]

    let found =
        [ for encoding in encodings do
              for count in counts do
                  yield SampleEncoding.byteCount encoding count ]

    same expected found
    same 6442450941L (SampleEncoding.byteCount Integer24Packed 2147483647)
    same 8589934588L (SampleEncoding.byteCount Integer32 2147483647)

/// <summary>
/// The scale is two to the power of the bits minus one for each integer encoding and nothing for the floating-point one.
/// </summary>
[<Fact>]
let ``the scale of an integer encoding is two to the power of its bits less one`` () =
    same
        [ ValueNone; ValueSome 32768.0; ValueSome 8388608.0; ValueSome 8388608.0; ValueSome 2147483648.0 ]
        (encodings |> List.map SampleEncoding.integerScale)
