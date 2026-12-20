module Fonia.Examples.Tests.SurfaceExamplesTests

open System
open System.IO
open System.Security.Cryptography
open System.Text.RegularExpressions
open Xunit
open Fonia.Examples.Tests.ExampleScan
open Fonia.Examples.Tests.Support

let private folder = "docs/examples/surface"

/// <summary>
/// The name an unused-binding finding carries.
/// </summary>
/// <param name="found">The finding.</param>
/// <returns>The name, or None for a finding of another kind.</returns>
let private nameOf found =
    match found with
    | UnusedBinding(_, name) -> Some name
    | TabCharacter _
    | BodyNotFourSpacesIn _
    | PaddedSpaces _
    | LineTooLong _
    | TrailingPipe _ -> None

/// <summary>
/// The rows of an allow-file: the file, the name and the reason, each separated by spaces; blank lines and lines that
/// start with a hash are not rows.
/// </summary>
/// <param name="text">The text of the allow-file.</param>
/// <returns>Each row's file, name and reason; the reason is empty when the row has none.</returns>
let private allowedRows text =
    Regex.Split(text, "\r?\n")
    |> Array.map _.Trim()
    |> Array.filter (fun line -> line <> "" && not (line.StartsWith "#"))
    |> Array.map (fun line ->
        match line.Split([| ' ' |], 3, StringSplitOptions.RemoveEmptyEntries) with
        | [| file; name; reason |] -> file, name, reason
        | [| file; name |] -> file, name, ""
        | _ -> line, "", "")
    |> Array.toList

/// <summary>
/// The example files of the surface, found under the folder of examples.
/// </summary>
/// <returns>Each path from the folder, with forward slashes, with its text, in the order of the paths.</returns>
let private exampleFiles () =
    let top = Path.Combine(repositoryRoot (), folder)

    Directory.GetFiles(top, "*.example", SearchOption.AllDirectories)
    |> Array.map (fun path -> Path.GetRelativePath(top, path).Replace('\\', '/'), File.ReadAllText path)
    |> Array.sortBy fst
    |> Array.toList

/// <summary>
/// The rows of the repository's allow-file.
/// </summary>
/// <returns>The rows.</returns>
let private storedAllowed () = repositoryText $"{folder}/honest.allowed" |> allowedRows

/// <summary>
/// The rows of an allow-file are read with their reasons and a row without a reason is seen as one.
/// </summary>
[<Fact>]
let ``the rows of an allow-file are read with their reasons and a row without a reason is seen as one`` () =
    let text = "# a header\n\nreal/a.example brightness it is shown unused on purpose\nreal/b.example other\n"

    same
        [ "real/a.example", "brightness", "it is shown unused on purpose"; "real/b.example", "other", "" ]
        (allowedRows text)

/// <summary>
/// The folder of examples holds the approved piece, its parts and a part that compiles today.
/// </summary>
[<Fact>]
let ``the folder of examples holds the approved piece, its parts and a part that compiles today`` () =
    let names = exampleFiles () |> List.map fst

    for wanted in
        [ "being-built/approved-piece.example"
          "being-built/melody.example"
          "being-built/one-line-note.example"
          "being-built/rhythm-and-harmony.example"
          "real/flows-and-steering.example"
          "real/units-and-notes.example" ] do
        if not (List.contains wanted names) then
            Assert.Fail $"{wanted} is not in the folder"

/// <summary>
/// The approved piece is the approved file, byte for byte.
/// </summary>
[<Fact>]
let ``the approved piece is the approved file, byte for byte`` () =
    let path = Path.Combine(repositoryRoot (), folder, "being-built", "approved-piece.example")
    let hash = SHA256.HashData(File.ReadAllBytes path) |> Convert.ToHexString |> _.ToLowerInvariant()
    same "25f5d96885ff7259dc7edab5887c99422adbdd326b6da2b7b1df121409af533e" hash

/// <summary>
/// Every example of the surface is honest, with every definition used and the layout of the house.
/// </summary>
[<Fact>]
let ``every example of the surface is honest, with every definition used and the layout of the house`` () =
    let allowed = storedAllowed ()

    for path, text in exampleFiles () do
        let names = allowed |> List.filter (fun (file, _, _) -> file = path) |> List.map (fun (_, name, _) -> name) |> Set.ofList
        same (path, []) (path, findings names text)

/// <summary>
/// Every row of the allow-file has a reason, names a file that exists and an unused definition that is really there.
/// </summary>
[<Fact>]
let ``every row of the allow-file has a reason, names a file that exists and an unused definition that is really there`` () =
    let files = exampleFiles ()

    for file, name, reason in storedAllowed () do
        if reason = "" then
            Assert.Fail $"the row for {name} in {file} has no reason"

        match List.tryFind (fst >> (=) file) files with
        | None -> Assert.Fail $"the row for {name} names {file}, which is not an example"
        | Some(_, text) ->
            if not (unused text |> List.exists (fun found -> nameOf found = Some name)) then
                Assert.Fail $"{name} is not unused in {file}: the row is stale"
