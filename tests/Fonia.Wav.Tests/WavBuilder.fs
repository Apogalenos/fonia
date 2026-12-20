module Fonia.Wav.Tests.WavBuilder

open System

/// <summary>
/// A run of bytes of a file, flagged when it is a header, length or offset field a damage sweep may change.
/// </summary>
type Segment =
    {
        /// The name of the run, for failure messages.
        Label: string
        /// The bytes of the run.
        Octets: byte[]
        /// Whether the run is a field rather than sample data or padding.
        IsField: bool
    }

/// <summary>
/// The two bytes of a number, least significant first.
/// </summary>
/// <param name="value">The number; only its low 16 bits are used.</param>
/// <returns>The bytes.</returns>
let u16 value = [| byte (value &&& 0xFF); byte ((value >>> 8) &&& 0xFF) |]

/// <summary>
/// The three bytes of a number, least significant first.
/// </summary>
/// <param name="value">The number; only its low 24 bits are used.</param>
/// <returns>The bytes.</returns>
let u24 value =
    [| byte (value &&& 0xFF); byte ((value >>> 8) &&& 0xFF); byte ((value >>> 16) &&& 0xFF) |]

/// <summary>
/// The four bytes of a number, least significant first.
/// </summary>
/// <param name="value">The number; only its low 32 bits are used, so a negative number gives its two's complement.</param>
/// <returns>The bytes.</returns>
let u32 value =
    [|
        byte (value &&& 0xFFL)
        byte ((value >>> 8) &&& 0xFFL)
        byte ((value >>> 16) &&& 0xFFL)
        byte ((value >>> 24) &&& 0xFFL)
    |]

/// <summary>
/// A run of bytes that is a header, length or offset field.
/// </summary>
/// <param name="label">The name of the run.</param>
/// <param name="octets">The bytes.</param>
/// <returns>The segment.</returns>
let field label octets =
    { Label = label; Octets = octets; IsField = true }

/// <summary>
/// A run of bytes that is sample data, padding or the body of a chunk the reader skips.
/// </summary>
/// <param name="label">The name of the run.</param>
/// <param name="octets">The bytes.</param>
/// <returns>The segment.</returns>
let payload label octets =
    { Label = label; Octets = octets; IsField = false }

/// <summary>
/// The ASCII bytes of a text.
/// </summary>
/// <param name="text">The text, of ASCII characters.</param>
/// <returns>One byte per character.</returns>
let ascii text =
    text |> Seq.map byte |> Seq.toArray

/// <summary>
/// The number of bytes in a list of segments.
/// </summary>
/// <param name="segments">The segments.</param>
/// <returns>The total length.</returns>
let length segments =
    segments |> List.sumBy (fun segment -> Array.length segment.Octets)

/// <summary>
/// A chunk whose declared size is given, followed by a pad byte when the body is of odd length.
/// </summary>
/// <param name="chunkId">The four characters naming the chunk.</param>
/// <param name="size">The size to declare, which need not be the body's length.</param>
/// <param name="body">The segments of the body.</param>
/// <returns>The segments of the chunk.</returns>
let chunkDeclaring chunkId size body =
    [
        field $"{chunkId} id" (ascii chunkId)
        field $"{chunkId} size" (u32 size)
        yield! body
        match length body % 2 with
        | 1 -> payload $"{chunkId} pad" [| 0uy |]
        | _ -> ()
    ]

/// <summary>
/// A chunk that declares the true length of its body.
/// </summary>
/// <param name="chunkId">The four characters naming the chunk.</param>
/// <param name="body">The segments of the body.</param>
/// <returns>The segments of the chunk.</returns>
let chunk chunkId body =
    chunkDeclaring chunkId (int64 (length body)) body

/// <summary>
/// The sixteen bytes of a format chunk's body, each field given.
/// </summary>
/// <param name="tag">The format tag.</param>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="bits">The bits per sample.</param>
/// <param name="blockAlign">The declared bytes per frame.</param>
/// <param name="byteRate">The declared bytes per second.</param>
/// <returns>The segments of the body.</returns>
let formatBody tag channels rate bits blockAlign byteRate =
    [
        field "format tag" (u16 tag)
        field "channels" (u16 channels)
        field "sample rate" (u32 rate)
        field "byte rate" (u32 byteRate)
        field "block align" (u16 blockAlign)
        field "bits per sample" (u16 bits)
    ]

/// <summary>
/// The body of a format chunk whose block align and byte rate are consistent.
/// </summary>
/// <param name="tag">The format tag.</param>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="bits">The bits per sample, a multiple of eight.</param>
/// <returns>The segments of the body.</returns>
let honestFormat tag channels rate bits =
    let blockAlign = channels * bits / 8
    formatBody tag channels (int64 rate) bits blockAlign (int64 rate * int64 blockAlign)

/// <summary>
/// A RIFF file declaring a size, around chunks.
/// </summary>
/// <param name="size">The size to declare, which need not be the body's length.</param>
/// <param name="chunks">The chunks, each a list of segments.</param>
/// <returns>The segments of the file.</returns>
let riffDeclaring size chunks =
    [
        field "RIFF id" (ascii "RIFF")
        field "RIFF size" (u32 size)
        field "form type" (ascii "WAVE")
        yield! List.concat chunks
    ]

/// <summary>
/// A RIFF file declaring the true size of its body.
/// </summary>
/// <param name="chunks">The chunks, each a list of segments.</param>
/// <returns>The segments of the file.</returns>
let riff chunks =
    riffDeclaring (int64 (4 + length (List.concat chunks))) chunks

/// <summary>
/// The bytes of a list of segments.
/// </summary>
/// <param name="segments">The segments.</param>
/// <returns>All their bytes in order.</returns>
let bytesOf segments =
    segments |> List.map _.Octets |> Array.concat

/// <summary>
/// The fields of a list of segments, each with its offset and width.
/// </summary>
/// <param name="segments">The segments.</param>
/// <returns>The label, offset and width of every field.</returns>
let fieldsOf segments =
    let offsets =
        segments |> List.map (fun segment -> Array.length segment.Octets) |> List.scan (+) 0

    List.zip (List.truncate (List.length segments) offsets) segments
    |> List.filter (fun (_, segment) -> segment.IsField)
    |> List.map (fun (offset, segment) -> segment.Label, offset, Array.length segment.Octets)

/// <summary>
/// Sixteen-bit samples, each a signed integer.
/// </summary>
/// <param name="values">The samples, interleaved by channel.</param>
/// <returns>The data segment.</returns>
let pcm16 values =
    payload "pcm16 samples" (values |> List.map u16 |> Array.concat)

/// <summary>
/// Twenty-four-bit samples, each a signed integer.
/// </summary>
/// <param name="values">The samples, interleaved by channel.</param>
/// <returns>The data segment.</returns>
let pcm24 values =
    payload "pcm24 samples" (values |> List.map u24 |> Array.concat)

/// <summary>
/// Thirty-two-bit samples, each a signed integer.
/// </summary>
/// <param name="values">The samples, interleaved by channel.</param>
/// <returns>The data segment.</returns>
let pcm32 values =
    payload "pcm32 samples" (values |> List.map u32 |> Array.concat)

/// <summary>
/// Thirty-two-bit floating-point samples, each written as the bits of its IEEE 754 form.
/// </summary>
/// <param name="values">The samples, interleaved by channel.</param>
/// <returns>The data segment.</returns>
let float32s values =
    payload
        "float32 samples"
        (values |> List.map (fun sample -> u32 (int64 (BitConverter.SingleToUInt32Bits sample))) |> Array.concat)

/// <summary>
/// A file of one format chunk and one data chunk.
/// </summary>
/// <param name="tag">The format tag.</param>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="bits">The bits per sample.</param>
/// <param name="samples">The data segment.</param>
/// <returns>The segments of the file.</returns>
let plainFile tag channels rate bits samples =
    riff [ chunk "fmt " (honestFormat tag channels rate bits); chunk "data" [ samples ] ]

/// <summary>
/// The forty bytes of an extensible format chunk's body for integer samples with a channel mask of zero, each field given by hand: the base structure with tag 0xFFFE and cbSize 22, then the valid bits, the mask and the sub-format of integer samples.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="bits">The bits of the container, a multiple of eight.</param>
/// <param name="validBits">The bits of precision.</param>
/// <returns>The segments of the body.</returns>
let extensibleIntegerFormat channels rate bits validBits =
    let blockAlign = channels * bits / 8

    [
        field "format tag" (u16 0xFFFE)
        field "channels" (u16 channels)
        field "sample rate" (u32 (int64 rate))
        field "byte rate" (u32 (int64 rate * int64 blockAlign))
        field "block align" (u16 blockAlign)
        field "bits per sample" (u16 bits)
        field "cbSize" (u16 22)
        field "valid bits" (u16 validBits)
        field "channel mask" (u32 0L)
        field "sub-format" [| 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0x10uy; 0uy; 0x80uy; 0uy; 0uy; 0xAAuy; 0uy; 0x38uy; 0x9Buy; 0x71uy |]
    ]

/// <summary>
/// A file of an extensible format chunk of integer samples with no stated places and one data chunk.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The sample rate.</param>
/// <param name="bits">The bits of the container.</param>
/// <param name="validBits">The bits of precision.</param>
/// <param name="samples">The data segment.</param>
/// <returns>The segments of the file.</returns>
let extensibleIntegerFile channels rate bits validBits samples =
    riff [ chunk "fmt " (extensibleIntegerFormat channels rate bits validBits); chunk "data" [ samples ] ]
