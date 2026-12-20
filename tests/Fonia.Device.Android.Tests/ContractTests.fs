module Fonia.Device.Android.Tests.ContractTests

open System
open System.IO
open Xunit
open Fonia.Device.Contract
open Fonia.Device.Android.Tests.FakeSystem
open Fonia.Device.Android.Tests.AndroidSubject

let private beforeAbsent =
    [
        Rules.startTwice
        Rules.stopFirst
        Rules.stopTwice
        Rules.statesFollow
        Rules.goneBeforeStart
        Rules.goneMidRun
        Rules.formatRefused
        Rules.negativeBlock
        Rules.offerAndGrant
        Rules.silentAfterStop
        Rules.bytesEqual
        Rules.padded
        Rules.continues
        Rules.lent
        Rules.starved
    ]

let private afterAbsent = [ Rules.latencyReported; Rules.faultingSource ]

let private refused = [ Rules.systemRefusal ]

/// <summary>
/// The AAudio backend is asked the contract's rules for its shapes, in order, including the absent-interface rule.
/// </summary>
[<Fact>]
let ``the AAudio backend is asked the contract's rules for its shapes, in order`` () =
    same (beforeAbsent @ refused @ [ Rules.systemAbsent ] @ afterAbsent) (Contract.sentences aaudio)

/// <summary>
/// The AAudio backend meets every rule of the contract that applies to it.
/// </summary>
[<Fact>]
let ``the AAudio backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures aaudio)

/// <summary>
/// The AudioTrack backend is asked the contract's rules for its shapes, in order, without the absent-interface rule: its route names no library, so it declares no absence.
/// </summary>
[<Fact>]
let ``the AudioTrack backend is asked the contract's rules for its shapes, in order, without the absence it cannot tell`` () =
    same (beforeAbsent @ refused @ afterAbsent) (Contract.sentences track)

/// <summary>
/// The AudioTrack backend meets every rule of the contract that applies to it.
/// </summary>
[<Fact>]
let ``the AudioTrack backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures track)

/// <summary>
/// The selector is asked the contract's rules for its shapes, in order, without the absent-interface rule: when AAudio is absent the AudioTrack route opens, and that route is never absent.
/// </summary>
[<Fact>]
let ``the selector is asked the contract's rules for its shapes, in order, without the absence it cannot tell`` () =
    same (beforeAbsent @ refused @ afterAbsent) (Contract.sentences selector)

/// <summary>
/// The selector meets every rule of the contract that applies to it.
/// </summary>
[<Fact>]
let ``the selector meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures selector)

/// <summary>
/// The fallback is asked the contract's rules for its shapes, in order, without the absent-interface rule it does not declare.
/// </summary>
[<Fact>]
let ``the fallback is asked the contract's rules for its shapes, in order`` () =
    same (beforeAbsent @ refused @ afterAbsent) (Contract.sentences fallback)

/// <summary>
/// The fallback meets every rule of the contract that applies to it.
/// </summary>
[<Fact>]
let ``the fallback meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures fallback)

/// <summary>
/// The folder of the repository, found by walking up from the test's own folder to the solution file.
/// </summary>
/// <returns>The folder that holds Fonia.slnx.</returns>
let private repositoryRoot () =
    AppContext.BaseDirectory
    |> Seq.unfold (fun folder -> Path.GetDirectoryName folder |> Option.ofObj |> Option.map (fun parent -> folder, parent))
    |> Seq.find (fun folder -> File.Exists(Path.Combine(folder, "Fonia.slnx")))

/// <summary>
/// The AudioTrack route's source tells no absent library or export: the class is the framework's own, so the route can refuse but never be absent, which is why its subject declares no absence.
/// </summary>
[<Fact>]
let ``the AudioTrack route's source names no absent library or export`` () =
    let text = File.ReadAllText(Path.Combine(repositoryRoot (), "src", "Fonia.Device.Android.Track", "AudioTrackSystem.fs"))

    same [] ([ "LibraryAbsent"; "ExportAbsent"; "DllImport"; "NativeLibrary" ] |> List.filter (fun name -> text.Contains name))
