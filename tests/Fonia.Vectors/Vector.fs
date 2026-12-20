namespace Fonia.Vectors

open System
open System.Buffers.Binary
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Unicode

/// <summary>
/// Why a file could not be read.
/// </summary>
type FileProblem =
    | Missing
    | Refused
    | PathNotUsable of message: string
    | Faulted of message: string

/// <summary>
/// Why a vector could not be loaded.
/// </summary>
type VectorError =
    | NameInvalid of name: string
    | ManifestUnreadable of FileProblem
    | ManifestNotText
    | ManifestInvalid of ManifestError
    | EntryMissing of name: string
    | VectorUnreadable of path: string * FileProblem
    | LengthDiffers of expected: int64 * found: int64
    | ChecksumDiffers of expected: string * found: string

module Vector =

    /// <summary>
    /// Reads the bytes of a file.
    /// </summary>
    /// <param name="path">The file's path.</param>
    /// <returns>The bytes, or why the file cannot be read.</returns>
    let private readFile path =
        try
            Ok(File.ReadAllBytes path)
        with
        | :? FileNotFoundException -> Error Missing
        | :? DirectoryNotFoundException -> Error Missing
        | :? UnauthorizedAccessException -> Error Refused
        | :? PathTooLongException as failure -> Error(PathNotUsable failure.Message)
        | :? IOException as failure -> Error(Faulted failure.Message)
        | :? ArgumentException as failure -> Error(PathNotUsable failure.Message)
        | :? NotSupportedException as failure -> Error(PathNotUsable failure.Message)

    /// <summary>
    /// Reads the entries of a manifest's bytes.
    /// </summary>
    /// <param name="bytes">The bytes of the manifest file.</param>
    /// <returns>The entries, or why the manifest is not accepted.</returns>
    let private manifestEntries bytes =
        if Utf8.IsValid(ReadOnlySpan<byte>(bytes, 0, Array.length bytes)) then
            Encoding.UTF8.GetString bytes |> Manifest.parse |> Result.mapError ManifestInvalid
        else
            Error ManifestNotText

    /// <summary>
    /// Decodes little-endian binary64 elements, eight bytes each, from a file's bytes.
    /// </summary>
    /// <param name="bytes">The bytes, whose length is a multiple of eight.</param>
    /// <returns>The elements in file order.</returns>
    let private decode bytes =
        Array.init (Array.length bytes / 8) (fun index ->
            BinaryPrimitives.ReadDoubleLittleEndian(ReadOnlySpan<byte>(bytes, index * 8, 8)))

    /// <summary>
    /// Checks that a name is a plain name.
    /// </summary>
    /// <param name="name">The vector's name.</param>
    /// <returns>The name, or the refusal of it.</returns>
    let private nameAccepted name =
        if Manifest.isPlainName name then
            Ok name
        else
            Error(NameInvalid name)

    /// <summary>
    /// Finds the entry of a name among the entries of a manifest.
    /// </summary>
    /// <param name="name">The vector's name.</param>
    /// <param name="entries">The entries of the manifest.</param>
    /// <returns>The entry, or the missing name.</returns>
    let private entryOf name entries =
        match entries |> List.tryFind (fun entry -> entry.EntryPath = name + ".f64") with
        | Some entry -> Ok entry
        | None -> Error(EntryMissing name)

    /// <summary>
    /// Checks that the bytes of a vector file are as many as its entry declares.
    /// </summary>
    /// <param name="entry">The manifest entry.</param>
    /// <param name="bytes">The bytes of the file.</param>
    /// <returns>The bytes, or the expected and the found length.</returns>
    let private lengthAccepted entry bytes =
        match int64 entry.EntryCount * 8L, int64 (Array.length bytes) with
        | expected, found when expected <> found -> Error(LengthDiffers(expected, found))
        | _, _ -> Ok bytes

    /// <summary>
    /// Checks that the bytes of a vector file have the checksum its entry declares.
    /// </summary>
    /// <param name="entry">The manifest entry.</param>
    /// <param name="bytes">The bytes of the file.</param>
    /// <returns>The bytes, or the expected and the found checksum.</returns>
    let private checksumAccepted entry bytes =
        match Convert.ToHexStringLower(SHA256.HashData(ReadOnlySpan<byte>(bytes, 0, Array.length bytes))) with
        | found when found <> entry.EntryChecksum -> Error(ChecksumDiffers(entry.EntryChecksum, found))
        | _ -> Ok bytes

    /// <summary>
    /// Reads, measures and verifies the file of an entry.
    /// </summary>
    /// <param name="root">The folder holding the vectors.</param>
    /// <param name="entry">The manifest entry.</param>
    /// <returns>The values, or the first reason they cannot be trusted.</returns>
    let private valuesOf root entry =
        readFile (Path.Combine(root, entry.EntryPath))
        |> Result.mapError (fun problem -> VectorUnreadable(entry.EntryPath, problem))
        |> Result.bind (lengthAccepted entry)
        |> Result.bind (checksumAccepted entry)
        |> Result.map decode

    /// <summary>
    /// Loads a stored vector.
    /// </summary>
    /// <param name="root">The folder holding MANIFEST.sha256 and the vectors.</param>
    /// <param name="name">The vector's name: its path without the extension.</param>
    /// <returns>The values, or the first reason they cannot be trusted.</returns>
    let load root name =
        nameAccepted name
        |> Result.bind (fun plain ->
            readFile (Path.Combine(root, "MANIFEST.sha256"))
            |> Result.mapError ManifestUnreadable
            |> Result.bind manifestEntries
            |> Result.bind (entryOf plain)
            |> Result.bind (valuesOf root))
