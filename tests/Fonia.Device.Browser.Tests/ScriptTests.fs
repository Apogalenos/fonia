module Fonia.Device.Browser.Tests.ScriptTests

open System
open System.IO
open System.Security.Cryptography
open System.Text.RegularExpressions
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
/// The script's hash is the stored one, so the file does not change by accident.
/// </summary>
[<Fact>]
let ``the script's hash is the stored one, so the file does not change by accident`` () =
    let actual = Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(file "fonia-web-audio.js"))).ToLowerInvariant()
    same ((File.ReadAllText(file "fonia-web-audio.js.sha256")).Trim()) actual

/// <summary>
/// The assembly carries exactly the script that is on disk.
/// </summary>
[<Fact>]
let ``the version the script says is the version the protocol writes in the header`` () =
    let found = Regex.Match(File.ReadAllText(file "fonia-web-audio.js"), @"export const version = (\d+);")
    same true found.Success
    same Protocol.version (int found.Groups[1].Value)

/// <summary>
/// The slots the script reads and writes are the slots of the protocol.
/// </summary>
[<Fact>]
let ``the slots the script reads and writes are the slots of the protocol`` () =
    let text = File.ReadAllText(file "fonia-web-audio.js")
    same true (text.Contains $"const WRITE = {Protocol.writeSlot};")
    same true (text.Contains $"const READ = {Protocol.readSlot};")
    same true (text.Contains $"const UNDERRUNS = {Protocol.underrunSlot};")
    same true (text.Contains $"view[0] = {Protocol.version};")
    same true (text.Contains $"view[{Protocol.framesSlot}] = frames;")
    same true (text.Contains $"view[{Protocol.channelsSlot}] = channels;")
    same true (text.Contains "Atomics.store(link.header, 1, write)")
    same true (text.Contains "Atomics.load(link.header, 2)")
    same true (text.Contains "Atomics.load(link.header, 3)")

/// <summary>
/// The script resumes a context that waits at the user's first click, touch or key, and stops listening when the node is released.
/// </summary>
[<Fact>]
let ``the script listens for the user's first gesture and stops when it is released`` () =
    let text = File.ReadAllText(file "fonia-web-audio.js")
    same true (text.Contains "const gestures = ['pointerdown', 'pointerup', 'touchend', 'keydown'];")
    same true (text.Contains "globalThis.addEventListener(kind, link.wake, { capture: true, passive: true })")
    same true (text.Contains "globalThis.removeEventListener(kind, link.wake, { capture: true })")
