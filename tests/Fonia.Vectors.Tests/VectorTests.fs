module Fonia.Vectors.Tests.VectorTests

open System
open System.Buffers.Binary
open System.IO
open System.Security.Cryptography
open System.Text
open Xunit
open Fonia.Vectors

[<Literal>]
let private Versions = "python=3.14.7 numpy=2.4.4 scipy=1.18.1 mpmath=1.4.1"

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bytes of a vector file for the bit patterns of its elements: eight bytes each, little-endian.
/// </summary>
/// <param name="patterns">The 64 bits of each element.</param>
/// <returns>The file's bytes.</returns>
let private fileOf patterns =
    let octets = Array.zeroCreate (8 * List.length patterns)
    patterns |> List.iteri (fun index pattern -> BinaryPrimitives.WriteInt64LittleEndian(Span(octets, 8 * index, 8), pattern))
    octets

let private noBytes = fileOf []

/// <summary>
/// The SHA-256 of bytes as lowercase hexadecimal.
/// </summary>
/// <param name="octets">The bytes.</param>
/// <returns>Sixty-four digits.</returns>
let private checksumOf octets = Convert.ToHexStringLower(SHA256.HashData(Array.append noBytes octets))

/// <summary>
/// The manifest line of a vector file, from the bytes it should hold.
/// </summary>
/// <param name="path">The path field.</param>
/// <param name="octets">The bytes the checksum is taken of.</param>
/// <param name="count">The count field.</param>
/// <param name="shape">The shape field.</param>
/// <returns>The line with its line feed.</returns>
let private lineOf path octets count shape =
    $"{path}\t{checksumOf octets}\t{count}\t{shape}\t{Versions}\n"

/// <summary>
/// A file of a folder to build for a test.
/// </summary>
type private StoredFile =
    {
        /// The path relative to the folder.
        StoredPath: string
        /// The bytes of the file.
        StoredBytes: byte array
    }

/// <summary>
/// A file of a folder to build for a test.
/// </summary>
/// <param name="path">The path relative to the folder.</param>
/// <param name="content">The bytes of the file.</param>
/// <returns>The file.</returns>
let private stored path content =
    { StoredPath = path; StoredBytes = content }

/// <summary>
/// Runs an action with a new folder holding the given files, and removes the folder afterwards.
/// </summary>
/// <param name="files">The files of the folder.</param>
/// <param name="action">What to do with the folder's path.</param>
/// <returns>What the action returned.</returns>
let private withRoot files action =
    let root = Directory.CreateTempSubdirectory "fonia-vectors-"

    try
        files
        |> List.iter (fun file ->
            let full = Path.Combine(root.FullName, file.StoredPath)
            Directory.CreateDirectory(Path.GetDirectoryName full) |> ignore
            File.WriteAllBytes(full, file.StoredBytes))

        action root.FullName
    finally
        root.Delete true

/// <summary>
/// The manifest file of a root holding the lines.
/// </summary>
/// <param name="lines">The manifest lines, each ended by a line feed.</param>
/// <returns>The file entry for withRoot.</returns>
let private manifestOf lines =
    stored "MANIFEST.sha256" (lines |> String.concat "" |> Encoding.UTF8.GetBytes)

/// <summary>
/// The 64 bits of each element of a loaded vector.
/// </summary>
/// <param name="outcome">What load returned.</param>
/// <returns>The patterns, or the error.</returns>
let private patternsOf outcome =
    outcome |> Result.map (Array.map BitConverter.DoubleToInt64Bits >> Array.toList)

[<Literal>]
let private RandomChecksum = "1fea591026e9a3b019ad0453e87e6812120bd10ce48fb45d96109a970de09f51"


let private awkward =
    [ 0x8000000000000000UL; 0x0UL; 0x1UL; 0x8000000000000001UL; 0x7FEFFFFFFFFFFFFFUL; 0xFFEFFFFFFFFFFFFFUL
      0x0010000000000000UL; 0x7FF0000000000000UL; 0xFFF0000000000000UL; 0x7FF8000000000000UL
      0x3FB999999999999AUL; 0x3FD5555555555555UL ]
    |> List.map int64

/// <summary>
/// A vector with the awkward values loads with every bit intact, as does a plain one.
/// </summary>
[<Fact>]
let ``a vector loads with negative zero, subnormals, the extremes, infinities and NaN intact`` () =
    let file = fileOf awkward
    let root = [ manifestOf [ lineOf "t/awkward.f64" file "12" "12" ]; stored "t/awkward.f64" file ]
    same (Ok awkward) (withRoot root (fun folder -> patternsOf (Vector.load folder "t/awkward")))

/// <summary>
/// The values of a shaped vector come flat in row-major order.
/// </summary>
[<Fact>]
let ``a shaped vector loads flat in file order`` () =
    let patterns = [ 0L .. 5L ] |> List.map (float >> BitConverter.DoubleToInt64Bits)
    let file = fileOf patterns
    let root = [ manifestOf [ lineOf "m.f64" file "6" "2x3" ]; stored "m.f64" file ]
    same (Ok [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0 ]) (withRoot root (fun folder -> Vector.load folder "m" |> Result.map Array.toList))

/// <summary>
/// A vector of no elements loads as an empty array.
/// </summary>
[<Fact>]
let ``a vector of no elements loads as an empty array`` () =
    let root = [ manifestOf [ lineOf "e.f64" noBytes "0" "0" ]; stored "e.f64" noBytes ]
    same (Ok []) (withRoot root (fun folder -> Vector.load folder "e" |> Result.map Array.toList))

/// <summary>
/// The entry is found by name among several, not by position.
/// </summary>
[<Fact>]
let ``the entry is found by its name among several`` () =
    let one = fileOf [ 1L ]
    let two = fileOf [ 2L; 3L ]
    let three = fileOf [ 4L ]

    let root =
        [ manifestOf [ lineOf "a.f64" one "1" "1"; lineOf "b/c.f64" two "2" "2"; lineOf "d.f64" three "1" "1" ]
          stored "a.f64" one
          stored "b/c.f64" two
          stored "d.f64" three ]

    same (Ok [ 2L; 3L ]) (withRoot root (fun folder -> patternsOf (Vector.load folder "b/c")))
    same (Ok [ 4L ]) (withRoot root (fun folder -> patternsOf (Vector.load folder "d")))
    same (Ok [ 1L ]) (withRoot root (fun folder -> patternsOf (Vector.load folder "a")))

/// <summary>
/// A name that is not a plain name is refused before anything is read.
/// </summary>
[<Fact>]
let ``a name that is not plain is refused without touching the disk`` () =
    for name in [ ""; "../x"; "/x"; "a//b"; "A"; "a.b"; "a/"; "a/../b"; "a b"; "x.f64" ] do
        same (Error(NameInvalid name)) (Vector.load "/this/folder/does/not/exist" name |> Result.map Array.toList)

/// <summary>
/// A missing root, a missing manifest and a manifest that is a folder are unreadable with their reason.
/// </summary>
[<Fact>]
let ``a manifest that cannot be read is an error naming why`` () =
    same (Error(ManifestUnreadable Missing)) (Vector.load "/this/folder/does/not/exist" "a" |> Result.map Array.toList)
    same (Error(ManifestUnreadable Missing)) (withRoot [ stored "other" noBytes ] (fun folder -> Vector.load folder "a" |> Result.map Array.toList))

    match withRoot [ stored "MANIFEST.sha256/inner" noBytes ] (fun folder -> Vector.load folder "a") with
    | Error(ManifestUnreadable _) -> ()
    | other -> Assert.Fail $"expected an unreadable manifest but got %A{other}"

/// <summary>
/// A manifest that is not UTF-8 is refused as not text.
/// </summary>
[<Fact>]
let ``a manifest that is not valid UTF-8 is not text`` () =
    let root = [ stored "MANIFEST.sha256" ([| 0xFFuy; 0x0Auy |]) ]
    same (Error ManifestNotText) (withRoot root (fun folder -> Vector.load folder "a" |> Result.map Array.toList))

/// <summary>
/// A manifest with a fault is refused with that fault.
/// </summary>
[<Fact>]
let ``an invalid manifest is refused with its fault`` () =
    let root = [ stored "MANIFEST.sha256" ("a.f64\t1\t1\t1\tv\n" |> Encoding.UTF8.GetBytes) ]
    same (Error(ManifestInvalid(ChecksumInvalid(1, "1")))) (withRoot root (fun folder -> Vector.load folder "a" |> Result.map Array.toList))

/// <summary>
/// A name without an entry, or whose neighbour has an entry, is a missing entry.
/// </summary>
[<Fact>]
let ``a name without an entry is a missing entry`` () =
    let file = fileOf [ 1L ]
    let root = [ manifestOf [ lineOf "ab.f64" file "1" "1" ]; stored "ab.f64" file; stored "a.f64" file ]
    same (Error(EntryMissing "a")) (withRoot root (fun folder -> Vector.load folder "a" |> Result.map Array.toList))
    same (Error(EntryMissing "ab/c")) (withRoot root (fun folder -> Vector.load folder "ab/c" |> Result.map Array.toList))

/// <summary>
/// A listed file that is absent, or is a folder, is unreadable with its path.
/// </summary>
[<Fact>]
let ``a listed file that is absent is unreadable with its path`` () =
    let file = fileOf [ 1L ]
    let root = [ manifestOf [ lineOf "x/a.f64" file "1" "1" ] ]
    same (Error(VectorUnreadable("x/a.f64", Missing))) (withRoot root (fun folder -> Vector.load folder "x/a" |> Result.map Array.toList))

    match withRoot [ manifestOf [ lineOf "a.f64" file "1" "1" ]; stored "a.f64/inner" noBytes ] (fun folder -> Vector.load folder "a") with
    | Error(VectorUnreadable("a.f64", _)) -> ()
    | other -> Assert.Fail $"expected an unreadable file but got %A{other}"

/// <summary>
/// A file one byte short, one byte long, or empty, is refused with the expected and the found length in bytes.
/// </summary>
[<Fact>]
let ``a file of the wrong length is refused with both lengths`` () =
    let file = fileOf [ 1L; 2L ]
    let manifest = manifestOf [ lineOf "a.f64" file "2" "2" ]

    for found in [ Array.take 15 file; Array.append file [| 0uy |]; noBytes; Array.take 8 file; Array.append file file ] do
        same
            (Error(LengthDiffers(16L, int64 found.Length)))
            (withRoot [ manifest; stored "a.f64" found ] (fun folder -> Vector.load folder "a" |> Result.map Array.toList))

/// <summary>
/// A file of the right length with a changed bit is refused with both checksums.
/// </summary>
[<Fact>]
let ``a file with one changed bit is refused with both checksums`` () =
    let file = fileOf [ 1L; 2L ]
    let manifest = manifestOf [ lineOf "a.f64" file "2" "2" ]

    for index in 0 .. file.Length - 1 do
        for mask in [ 1uy; 0x80uy ] do
            let damaged = Array.copy file
            damaged[index] <- damaged[index] ^^^ mask

            same
                (Error(ChecksumDiffers(checksumOf file, checksumOf damaged)))
                (withRoot [ manifest; stored "a.f64" damaged ] (fun folder -> Vector.load folder "a" |> Result.map Array.toList))

/// <summary>
/// A checksum stated by hand: eight zero bytes.
/// </summary>
[<Fact>]
let ``eight zero bytes have the checksum the manifest states`` () =
    let text = "z.f64\taf5570f5a1810b7af78caf4bc70a660f0df51e42baf91d4de5b2328de0e83dfc\t1\t1\tv\n"
    let root = [ stored "MANIFEST.sha256" (Encoding.UTF8.GetBytes text); stored "z.f64" (fileOf [ 0L ]) ]
    same (Ok [ 0.0 ]) (withRoot root (fun folder -> Vector.load folder "z" |> Result.map Array.toList))

/// <summary>
/// Whatever single byte of the manifest is changed, the result is an error or the original values.
/// </summary>
[<Fact>]
let ``a changed byte of the manifest gives an error or the original values`` () =
    let file = fileOf awkward
    let original = (manifestOf [ lineOf "t/awkward.f64" file "12" "12" ]) |> _.StoredBytes

    for index in 0 .. original.Length - 1 do
        for replacement in [ original[index] ^^^ 1uy; 0xFFuy; 0uy; 0x09uy; 0x0Auy ] do
            let damaged = Array.copy original
            damaged[index] <- replacement

            match withRoot [ stored "MANIFEST.sha256" damaged; stored "t/awkward.f64" file ] (fun folder -> patternsOf (Vector.load folder "t/awkward")) with
            | Error _ -> ()
            | Ok found -> same awkward found

/// <summary>
/// Every strict prefix of the manifest is an error, never the vector.
/// </summary>
[<Fact>]
let ``every strict prefix of the manifest is an error`` () =
    let file = fileOf awkward
    let original = (manifestOf [ lineOf "t/awkward.f64" file "12" "12" ]) |> _.StoredBytes

    for length in 0 .. original.Length - 1 do
        match withRoot [ stored "MANIFEST.sha256" (Array.take length original); stored "t/awkward.f64" file ] (fun folder -> Vector.load folder "t/awkward") with
        | Error _ -> ()
        | Ok _ -> Assert.Fail $"a manifest cut to {length} bytes gave the vector"

/// <summary>
/// Every single changed byte of the file is a checksum error.
/// </summary>
[<Fact>]
let ``every changed byte of the file is a checksum error`` () =
    let file = fileOf awkward
    let manifest = manifestOf [ lineOf "t/awkward.f64" file "12" "12" ]

    for index in 0 .. file.Length - 1 do
        let damaged = Array.copy file
        damaged[index] <- damaged[index] ^^^ 0xFFuy

        match withRoot [ manifest; stored "t/awkward.f64" damaged ] (fun folder -> Vector.load folder "t/awkward") with
        | Error(ChecksumDiffers _) -> ()
        | other -> Assert.Fail $"byte {index} changed gave %A{other}"

let private storedVectors = Path.Combine(AppContext.BaseDirectory, "vectors")

/// <summary>
/// The self-test vector of awkward values loads from the stored files bit for bit.
/// </summary>
[<Fact>]
let ``the stored self-test vector of awkward values loads bit for bit`` () =
    same (Ok awkward) (patternsOf (Vector.load storedVectors "selftest/awkward"))

/// <summary>
/// The stored matrix is 0 to 11 in row-major order.
/// </summary>
[<Fact>]
let ``the stored self-test matrix is zero to eleven`` () =
    same (Ok [ 0.0 .. 11.0 ]) (Vector.load storedVectors "selftest/matrix" |> Result.map Array.toList)

/// <summary>
/// The stored random block has 256 values in the half-open unit interval, with the checksum stated by hand.
/// </summary>
[<Fact>]
let ``the stored self-test random block has its stated checksum and range`` () =
    let outcome = Vector.load storedVectors "selftest/random"

    match outcome with
    | Ok values ->
        same 256 values.Length
        same true (values |> Array.forall (fun each -> each >= 0.0 && each < 1.0))
        same RandomChecksum (checksumOf (fileOf (values |> Array.map BitConverter.DoubleToInt64Bits |> Array.toList)))
    | Error error -> Assert.Fail $"the random block was refused with %A{error}"

/// <summary>
/// The stored manifest parses and lists exactly the three self-test vectors among the vectors of the other sets.
/// </summary>
[<Fact>]
let ``the stored manifest lists exactly the three self-test vectors`` () =
    let text = File.ReadAllText(Path.Combine(storedVectors, "MANIFEST.sha256"))

    same
        (Ok [ "selftest/awkward.f64"; "selftest/matrix.f64"; "selftest/random.f64" ])
        (Manifest.parse text |> Result.map (List.map _.EntryPath >> List.filter (fun path -> path.StartsWith "selftest/")))
