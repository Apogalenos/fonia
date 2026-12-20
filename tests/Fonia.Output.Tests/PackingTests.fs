module Fonia.Output.Tests.PackingTests

open System
open Xunit
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// One sample and the bytes the specification gives it, written by hand from the rules.
/// </summary>
type private Row =
    {
        /// What the row tests, in words.
        Meaning: string
        /// The sample.
        Sample: float32
        /// The bytes, two hexadecimal digits each, the first byte first.
        Hex: string
    }

/// <summary>
/// A row.
/// </summary>
/// <param name="meaning">What the row tests.</param>
/// <param name="sample">The sample.</param>
/// <param name="hex">The bytes by hand.</param>
/// <returns>The row.</returns>
let private row meaning sample hex =
    { Meaning = meaning; Sample = sample; Hex = hex }

let private integer16 =
    [ row "zero" 0.0f "0000"
      row "minus zero" -0.0f "0000"
      row "plus one clips to the largest code" 1.0f "FF7F"
      row "minus one is the smallest code" -1.0f "0080"
      row "one step" (scaled 1 -15) "0100"
      row "minus one step" (scaled -1 -15) "FFFF"
      row "half a step goes to the even zero" (scaled 1 -16) "0000"
      row "minus half a step goes to zero" (scaled -1 -16) "0000"
      row "just under half a step" (ofBits (BitConverter.SingleToUInt32Bits(scaled 1 -16) - 1u)) "0000"
      row "just over half a step" (ofBits (BitConverter.SingleToUInt32Bits(scaled 1 -16) + 1u)) "0100"
      row "one and a half steps go to the even two" (scaled 3 -16) "0200"
      row "minus one and a half steps go to minus two" (scaled -3 -16) "FEFF"
      row "two and a half steps go to the even two" (scaled 5 -16) "0200"
      row "minus two and a half steps go to minus two" (scaled -5 -16) "FEFF"
      row "half of full scale" 0.5f "0040"
      row "minus half of full scale" -0.5f "00C0"
      row "the largest number below one clips" (ofBits 0x3F7FFFFFu) "FF7F"
      row "one step below one is the largest code" (scaled 32767 -15) "FF7F"
      row "beyond full scale" 1.5f "FF7F"
      row "beyond minus full scale" -1.5f "0080"
      row "plus infinity" Single.PositiveInfinity "FF7F"
      row "minus infinity" Single.NegativeInfinity "0080"
      row "not a number" (ofBits 0x7FC00000u) "0000"
      row "a not a number of the other sign and a payload" (ofBits 0xFFC12345u) "0000" ]

let private integer24Packed =
    [ row "zero" 0.0f "000000"
      row "minus zero" -0.0f "000000"
      row "plus one clips to the largest code" 1.0f "FFFF7F"
      row "minus one is the smallest code" -1.0f "000080"
      row "one step" (scaled 1 -23) "010000"
      row "minus one step" (scaled -1 -23) "FFFFFF"
      row "half a step goes to the even zero" (scaled 1 -24) "000000"
      row "minus half a step goes to zero" (scaled -1 -24) "000000"
      row "one and a half steps go to the even two" (scaled 3 -24) "020000"
      row "two and a half steps go to the even two" (scaled 5 -24) "020000"
      row "minus one and a half steps go to minus two" (scaled -3 -24) "FEFFFF"
      row "a quarter of full scale" 0.25f "000020"
      row "half of full scale" 0.5f "000040"
      row "minus half of full scale" -0.5f "0000C0"
      row "beyond full scale" 1.5f "FFFF7F"
      row "beyond minus full scale" -1.5f "000080"
      row "plus infinity" Single.PositiveInfinity "FFFF7F"
      row "minus infinity" Single.NegativeInfinity "000080"
      row "not a number" (ofBits 0x7FC00000u) "000000" ]

let private integer24In32 =
    [ row "zero" 0.0f "00000000"
      row "plus one clips to the largest code" 1.0f "00FFFF7F"
      row "minus one is the smallest code" -1.0f "00000080"
      row "one step" (scaled 1 -23) "00010000"
      row "minus one step" (scaled -1 -23) "00FFFFFF"
      row "half a step goes to the even zero" (scaled 1 -24) "00000000"
      row "one and a half steps go to the even two" (scaled 3 -24) "00020000"
      row "half of full scale" 0.5f "00000040"
      row "beyond full scale" 1.5f "00FFFF7F"
      row "minus infinity" Single.NegativeInfinity "00000080"
      row "not a number" (ofBits 0x7FC00000u) "00000000" ]

let private integer32 =
    [ row "zero" 0.0f "00000000"
      row "minus zero" -0.0f "00000000"
      row "plus one clips to the largest code" 1.0f "FFFFFF7F"
      row "minus one is the smallest code" -1.0f "00000080"
      row "one step" (scaled 1 -31) "01000000"
      row "minus one step" (scaled -1 -31) "FFFFFFFF"
      row "half a step goes to the even zero" (scaled 1 -32) "00000000"
      row "one and a half steps go to the even two" (scaled 3 -32) "02000000"
      row "half of full scale" 0.5f "00000040"
      row "the largest number below one" (ofBits 0x3F7FFFFFu) "80FFFF7F"
      row "beyond full scale" 1.5f "FFFFFF7F"
      row "plus infinity" Single.PositiveInfinity "FFFFFF7F"
      row "minus infinity" Single.NegativeInfinity "00000080"
      row "not a number" (ofBits 0x7FC00000u) "00000000" ]

let private floatingPoint32 =
    [ row "zero" 0.0f "00000000"
      row "minus zero keeps its sign" -0.0f "00000080"
      row "one" 1.0f "0000803F"
      row "minus one" -1.0f "000080BF"
      row "one and a half is not clipped" 1.5f "0000C03F"
      row "plus infinity is not changed" Single.PositiveInfinity "0000807F"
      row "minus infinity is not changed" Single.NegativeInfinity "000080FF"
      row "a not a number keeps its bits" (ofBits 0x7FC00000u) "0000C07F"
      row "a not a number with a sign and a payload keeps its bits" (ofBits 0xFFC12345u) "4523C1FF"
      row "the smallest subnormal number" (ofBits 1u) "01000000" ]

/// <summary>
/// The rows of an encoding.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <returns>The rows written by hand for it.</returns>
let private rowsOf encoding =
    match encoding with
    | FloatingPoint32 -> floatingPoint32
    | Integer16 -> integer16
    | Integer24Packed -> integer24Packed
    | Integer24In32 -> integer24In32
    | Integer32 -> integer32

/// <summary>
/// Fails the test naming every row of an encoding whose packed bytes differ from the hand-built ones.
/// </summary>
/// <param name="encoding">The encoding.</param>
let private everyRowIsPacked encoding =
    let wrong =
        rowsOf encoding
        |> List.choose (fun candidate ->
            let found = packed encoding [| candidate.Sample |]
            let expected = bytesOfHex candidate.Hex

            if found = expected then
                None
            else
                Some $"{candidate.Meaning}: expected {Convert.ToHexString expected} but got {Convert.ToHexString found}")

    same List.empty<string> wrong

/// <summary>
/// The floating-point encoding writes the bits of the sample unchanged, little-endian.
/// </summary>
[<Fact>]
let ``float32 samples are written bit for bit`` () = everyRowIsPacked FloatingPoint32

/// <summary>
/// The 16-bit encoding at zero, full scale, a step, a half step each side, beyond full scale and the non-numbers.
/// </summary>
[<Fact>]
let ``16-bit samples round halves to even, clip at the ends and send a not-a-number to zero`` () =
    everyRowIsPacked Integer16

/// <summary>
/// The 24-bit packed encoding, three bytes, the least significant first.
/// </summary>
[<Fact>]
let ``24-bit samples are packed in three bytes, least significant first`` () =
    everyRowIsPacked Integer24Packed

/// <summary>
/// The 24 in 32 encoding, the code in the high three bytes of a little-endian word.
/// </summary>
[<Fact>]
let ``24 bits in a 32-bit word leave the lowest byte zero`` () = everyRowIsPacked Integer24In32

/// <summary>
/// The 32-bit integer encoding, scale 2^31.
/// </summary>
[<Fact>]
let ``32-bit samples are scaled by two to the 31 and clipped at the ends`` () = everyRowIsPacked Integer32

/// <summary>
/// All the rows of one encoding in one block come out as the rows' bytes one after the other.
/// </summary>
[<Fact>]
let ``a block of the rows is the rows' bytes one after the other`` () =
    for encoding in encodings do
        let rows = rowsOf encoding
        let expected = rows |> List.map (fun candidate -> bytesOfHex candidate.Hex) |> Array.concat
        let found = packed encoding (rows |> List.map _.Sample |> List.toArray)
        same (Convert.ToHexString expected) (Convert.ToHexString found)

/// <summary>
/// The code of a sample is the integer the rules give: by hand at the ends, the steps and the ties, and zero for a not-a-number.
/// </summary>
[<Fact>]
let ``the code of a sample follows the rules of the specification`` () =
    same 32767L (Packing.quantise 32768.0 0.0 1.0f)
    same -32768L (Packing.quantise 32768.0 0.0 -1.0f)
    same 0L (Packing.quantise 32768.0 0.0 (ofBits 0x7FC00000u))
    same 2L (Packing.quantise 32768.0 0.0 (scaled 5 -16))
    same -2L (Packing.quantise 32768.0 0.0 (scaled -5 -16))
    same 2147483647L (Packing.quantise 2147483648.0 0.0 Single.PositiveInfinity)

/// <summary>
/// An offset in steps is added before the clip and the rounding: a quarter of a step lifts a half step to the code above
/// it, an offset of minus a quarter leaves the even one, and a sample at full scale is still clipped, never wrapped.
/// </summary>
[<Fact>]
let ``an offset is added before the clip and the rounding`` () =
    same 1L (Packing.quantise 32768.0 0.25 (scaled 1 -16))
    same 0L (Packing.quantise 32768.0 -0.25 (scaled 1 -16))
    same 32767L (Packing.quantise 32768.0 0.75 1.0f)
    same -32768L (Packing.quantise 32768.0 -0.75 -1.0f)
    same 0L (Packing.quantise 32768.0 0.9 (ofBits 0x7FC00000u))

/// <summary>
/// A target too short is refused whole, naming what was needed and what was given, and no byte of it is written; a block
/// of no samples fits a target of no bytes; a longer target keeps its other bytes.
/// </summary>
[<Fact>]
let ``a target that is too short is refused before any byte is written`` () =
    for encoding in encodings do
        let width = SampleEncoding.bytesPerSample encoding
        let source = [| 0.5f; 0.25f; -0.5f |]
        let target = Array.create (3 * width - 1) 0xAAuy

        match Packing.pack encoding (ReadOnlySpan<float32>(source)) (Span<byte>(target)) with
        | Error(TargetTooShort(needed, given)) ->
            same (int64 (3 * width)) needed
            same (3 * width - 1) given
        | Error(DitherNotApplicable asked) -> Assert.Fail $"a dither was refused for {asked}, none was asked"
        | Error(SourceNotWholeFrames length) -> Assert.Fail $"a compact block of {length} samples was refused as not whole frames"
        | Error(ChannelsNotPositive channels) -> Assert.Fail $"a compact block was refused for {channels} channels"
        | Ok() -> Assert.Fail "a target one byte short was accepted"

        same (Array.create (3 * width - 1) 0xAAuy) target

        match Packing.pack encoding (ReadOnlySpan<float32>(Array.empty<float32>)) (Span<byte>(Array.empty<byte>)) with
        | Ok() -> ()
        | Error refusal -> Assert.Fail $"a block of no samples was refused with %A{refusal}"
