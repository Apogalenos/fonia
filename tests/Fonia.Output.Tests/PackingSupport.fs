module Fonia.Output.Tests.PackingSupport

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Output

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or by a stored file.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let encodings =
    [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ]

/// <summary>
/// A single-precision number from its bit pattern.
/// </summary>
/// <param name="bits">The 32 bits.</param>
/// <returns>The number.</returns>
let ofBits bits = BitConverter.UInt32BitsToSingle bits

/// <summary>
/// The single-precision number numerator times two to the power exponent, exact for a numerator of at most 24 bits.
/// </summary>
/// <param name="numerator">The whole number.</param>
/// <param name="exponent">The power of two.</param>
/// <returns>The number.</returns>
let scaled numerator exponent = MathF.ScaleB(float32 numerator, exponent)

/// <summary>
/// The bytes a hexadecimal text names.
/// </summary>
/// <param name="text">Two digits per byte.</param>
/// <returns>The bytes.</returns>
let bytesOfHex (text: string) = Convert.FromHexString text

/// <summary>
/// The bytes a block of samples is packed into, from a target filled with a marker byte, or a failed test when it is refused.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="samples">The samples.</param>
/// <returns>Exactly the bytes the block needs.</returns>
let packed encoding samples =
    let needed = int (SampleEncoding.byteCount encoding (Array.length samples))
    let target = Array.create (needed + 3) 0xAAuy

    match Packing.pack encoding (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() ->
        same (Array.create 3 0xAAuy) target[needed..]
        target[.. needed - 1]
    | Error refusal -> failwithf "the block was refused with %A" refusal

/// <summary>
/// The samples of the stored signal: nine special values, then 4096 samples of a lattice that meets every half step, every
/// full scale and clips, in the order the independent evaluation writes them.
/// </summary>
/// <returns>The 4105 samples.</returns>
let hashSignal () =
    let specials =
        [| 0.0f; -0.0f; 1.0f; -1.0f; ofBits 0x7FC00000u; Single.PositiveInfinity; Single.NegativeInfinity; 1.5f; ofBits 0xFFC12345u |]

    let lattice =
        Array.init 4096 (fun index ->
            let numerator = (index * 40503 + 12345) % 262144 - 131072
            scaled numerator (-(16 + index % 17)))

    Array.append specials lattice

/// <summary>
/// The stored hash of a case.
/// </summary>
/// <param name="name">The name of the file beside the vectors, without its extension.</param>
/// <returns>The hexadecimal SHA-256, trimmed of its line ending.</returns>
let storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// The hexadecimal SHA-256 of some bytes, in lower case.
/// </summary>
/// <param name="octets">The bytes.</param>
/// <returns>The 64 digits.</returns>
let hashOf (octets: byte[]) =
    Convert.ToHexString(SHA256.HashData octets).ToLowerInvariant()
