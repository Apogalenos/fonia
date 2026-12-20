module Fonia.Wav.Tests.ExtensibleDamageTests

open System
open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.ExtensibleSupport

let private headerLength = 68

/// <summary>
/// The intact file the damage is done to: six channels of 24-bit samples, two frames, the mask of 5.1.
/// </summary>
/// <returns>The bytes.</returns>
let private intact () =
    extensibleFile 6 48000 24 24 1 0x3F (dataOf codes24 6 2)

/// <summary>
/// The samples of the intact file as the reader reads them.
/// </summary>
/// <returns>One array per channel.</returns>
let private original () =
    Recording.channels (readContents (intact ())).ContentsRecording

/// <summary>
/// What happened to a damaged file: refused with a typed error, or read as a correct description of the damaged header.
/// </summary>
type private Outcome =
    | Refused
    | ReadCorrectly

/// <summary>
/// Reads a damaged file and checks that the reader gave a typed error, or a read that agrees with the damaged header's own channel count and rate and whose samples are the first frames of the intact file's, bit for bit.
/// </summary>
/// <param name="expected">The samples of the intact file.</param>
/// <param name="damaged">The damaged bytes.</param>
/// <returns>The outcome, or a failed test.</returns>
let private judged expected damaged =
    match WavReader.readDescribed (ReadOnlyMemory damaged) with
    | Error _ -> Refused
    | Ok contents ->
        let recording = contents.ContentsRecording
        let declaredChannels = int (BitConverter.ToUInt16(damaged, 22))
        let declaredRate = int (BitConverter.ToUInt32(damaged, 24))

        let prefix =
            Recording.channels recording
            |> Array.mapi (fun channel read ->
                let first = expected |> Array.tryItem channel

                match first with
                | Some samples ->
                    Array.length read <= Array.length samples
                    && Array.forall2 (fun a b -> BitConverter.SingleToInt32Bits a = BitConverter.SingleToInt32Bits b) read (Array.truncate read.Length samples)
                | None -> false)
            |> Array.forall id

        if Recording.channelCount recording <> declaredChannels || Recording.sampleRate recording <> declaredRate || not prefix then
            Assert.Fail "a damaged file was read as something its header does not say"

        ReadCorrectly

/// <summary>
/// The file with one range of bytes replaced.
/// </summary>
/// <param name="offset">The offset of the first byte.</param>
/// <param name="values">The new bytes.</param>
/// <returns>The damaged copy.</returns>
let private damagedAt offset values =
    let copy = intact ()
    values |> Array.iteri (fun index value -> copy[offset + index] <- value)
    copy

/// <summary>
/// Every one of the 68 header bytes is changed, one at a time, to each of the other 255 values.
/// </summary>
[<Fact>]
let ``every header byte changed to every other value is refused or read correctly`` () =
    let expected = original ()
    let outcomes = [ for offset in 0 .. headerLength - 1 do for value in 0..255 do if byte value <> (intact ())[offset] then yield judged expected (damagedAt offset [| byte value |]) ]
    let refused = outcomes |> List.filter ((=) Refused) |> List.length
    let read = outcomes |> List.filter ((=) ReadCorrectly) |> List.length
    same (68 * 255) (refused + read)
    same (17287, 53) (refused, read)

/// <summary>
/// Each length field is set to zero, one less, one more and its largest value.
/// </summary>
[<Fact>]
let ``every length field set to zero, one less, one more and the largest value is refused or read correctly`` () =
    let expected = original ()
    let intactBytes = intact ()

    let fields =
        [ "RIFF size", 4, 4
          "format chunk size", 16, 4
          "extension size", 36, 2
          "data chunk size", 64, 4 ]

    let outcomes =
        [ for _, offset, width in fields do
              let current = if width = 4 then int64 (BitConverter.ToUInt32(intactBytes, offset)) else int64 (BitConverter.ToUInt16(intactBytes, offset))
              let largest = if width = 4 then 0xFFFFFFFFL else 0xFFFFL

              for value in [ 0L; current - 1L; current + 1L; largest ] do
                  yield judged expected (damagedAt offset (little width value)) ]

    same 16 (List.length outcomes)
    same (15, 1) (outcomes |> List.filter ((=) Refused) |> List.length, outcomes |> List.filter ((=) ReadCorrectly) |> List.length)

/// <summary>
/// A file cut at every length from nothing to one byte short is refused.
/// </summary>
[<Fact>]
let ``a file cut at every length is refused`` () =
    let whole = intact ()

    for length in 0 .. whole.Length - 1 do
        match WavReader.readDescribed (ReadOnlyMemory(whole, 0, length)) with
        | Error _ -> ()
        | Ok _ -> Assert.Fail $"a file cut to {length} bytes was accepted"

/// <summary>
/// The intact file itself is read, with the sixty-eight bytes of header it was built with.
/// </summary>
[<Fact>]
let ``the intact file is read whole`` () =
    same 6 (Array.length (original ()))
    same 2 (Array.length (Array.head (original ())))
    same (headerLength + 36) (Array.length (intact ()))
