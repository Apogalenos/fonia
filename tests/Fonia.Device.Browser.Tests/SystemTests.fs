module Fonia.Device.Browser.Tests.SystemTests

open System
open System.IO
open Xunit
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage

/// <summary>
/// The path of a copy of the script's file beside the tests.
/// </summary>
/// <param name="name">The file's name.</param>
/// <returns>The path.</returns>
let private file name = Path.Combine(AppContext.BaseDirectory, "js", name)

/// <summary>
/// The assembly carries exactly the script that is on disk.
/// </summary>
[<Fact>]
let ``the assembly carries exactly the script that is on disk`` () =
    same (Some(File.ReadAllText(file "fonia-web-audio.js"))) (BrowserSystem.script ())

/// <summary>
/// The state codes of the script are the states of the port.
/// </summary>
[<Fact>]
let ``the state codes of the script are the states of the port`` () =
    same [ Suspended; Running; Closed; Held; Held ] ([ 0; 1; 2; 3; 99 ] |> List.map BrowserSystem.stateOfCode)
