module Fonia.Examples.Tests.Support

open System
open System.IO
open Xunit

/// <summary>
/// Fails the test when two values differ, saying both.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The root of the repository: the nearest folder above the test's output that holds the solution file.
/// </summary>
/// <returns>The path of the root.</returns>
let repositoryRoot () =
    let rec above folder =
        let full = Path.GetFullPath folder

        match File.Exists(Path.Combine(full, "Fonia.slnx")), Directory.GetParent full |> Option.ofObj with
        | true, _ -> full
        | false, None -> failwith "no Fonia.slnx above the test's output folder"
        | false, Some parent -> above parent.FullName

    above AppContext.BaseDirectory

/// <summary>
/// The text of a file of the repository.
/// </summary>
/// <param name="relative">The path from the root, with forward slashes.</param>
/// <returns>The text.</returns>
let repositoryText relative =
    File.ReadAllText(Path.Combine(repositoryRoot (), relative))

/// <summary>
/// The files of a fixtures folder, copied beside the tests.
/// </summary>
/// <param name="kind">The folder's name: good, bad or misses.</param>
/// <returns>Each file's name without its extension, with its text, in the order of the names.</returns>
let fixtures kind =
    Directory.GetFiles(Path.Combine(AppContext.BaseDirectory, "fixtures", kind), "*.txt")
    |> Array.sort
    |> Array.map (fun path -> Path.GetFileNameWithoutExtension path, File.ReadAllText path)
    |> Array.toList
