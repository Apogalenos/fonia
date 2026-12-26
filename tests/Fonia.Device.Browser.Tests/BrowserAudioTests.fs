module Fonia.Device.Browser.Tests.BrowserAudioTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage

/// <summary>
/// The short sound of the tests.
/// </summary>
/// <returns>The sound.</returns>
let private short () =
    Synth.sineNote E5
    |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.04<s> }

/// <summary>
/// Opens an output through a fake page whose pump runs only when the test says.
/// </summary>
/// <param name="script">What the page does.</param>
/// <returns>What was opened, the pump's tick, the count of stops and the page's calls.</returns>
let private openedOn script =
    let page, calls = pageOf script
    let ticks = ref (fun () -> 0)
    let stops = ref 0

    let pump tick =
        ticks.Value <- tick
        fun () -> stops.Value <- stops.Value + 1

    let opened = (BrowserAudio.openThrough page pump).GetAwaiter().GetResult()
    opened, ticks, stops, calls

/// <summary>
/// Whether what the worklet drains over some turns of the pump sounds.
/// </summary>
/// <param name="tick">The pump's tick.</param>
/// <param name="calls">The page's calls.</param>
/// <returns>True when a sample is not zero.</returns>
let private sounds tick calls =
    [ 1..60 ]
    |> List.map (fun _ ->
        tick () |> ignore
        drained 1 calls.Made.Value.Value [ 128; 128; 128 ])
    |> List.concat
    |> List.exists (fun sample -> sample <> 0.0f)

/// <summary>
/// An output of a page, by a shared ring or by messages, of two channels or of one, is silent until a sound is fired and then sounds, with no thread.
/// </summary>
/// <param name="isolated">Whether the page is isolated.</param>
/// <param name="channels">The channels of the destination.</param>
[<Theory>]
[<InlineData(true, 2)>]
[<InlineData(false, 2)>]
[<InlineData(false, 1)>]
[<InlineData(false, 6)>]
let ``a sound fired on a page's output reaches the worklet`` isolated channels =
    let opened, ticks, stops, calls = openedOn { running with ScriptIsolated = isolated; ScriptChannels = channels }

    match opened with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok output ->
        same false (sounds ticks.Value calls)
        same (Ok()) (short () |> Audio.fire output)
        same true (sounds ticks.Value calls)
        same (Ok()) (Audio.closeOutput output)
        same 1 stops.Value
        same 1 calls.ContextsClosed.Value

/// <summary>
/// While the browser waits for the user's gesture nothing is rendered; the sound fired by the gesture is heard once the context runs.
/// </summary>
[<Fact>]
let ``a sound fired by the first click is heard when the browser lets the page sound`` () =
    let script = startingIn { running with ScriptResumeTo = ref Suspended } Suspended
    let opened, ticks, _, calls = openedOn script

    match opened with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok output ->
        same 0 (ticks.Value())
        same (Ok()) (short () |> Audio.fire output)
        same 0 (ticks.Value())
        script.ScriptState.Value <- Running
        same true (sounds ticks.Value calls)
        Audio.closeOutput output |> ignore

/// <summary>
/// A page with no audio, or whose worklet is refused, gives a fault that says so in words and leaves no context open.
/// </summary>
[<Fact>]
let ``a page that cannot sound says why`` () =
    let reasonOn script =
        match openedOn script with
        | Error(NoDevice(PlatformRefused(platform, reason))), _, _, calls -> platform, reason, calls.ContextsClosed.Value
        | other, _, _, _ -> failwith $"unexpected: %A{other}"

    same ("browser", "the page has no AudioContext", 0) (reasonOn { running with ScriptCreateFault = Some AudioNotAvailable })
    same ("browser", "the audio node was refused: no", 1) (reasonOn { running with ScriptAttachFault = Some(NodeRefused "no") })
