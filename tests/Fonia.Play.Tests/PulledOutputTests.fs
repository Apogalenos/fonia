module Fonia.Play.Tests.PulledOutputTests

open System
open System.Threading
open Xunit
open Fonia
open Fonia.Device
open Fonia.Engine
open Fonia.Output
open Fonia.Place
open Fonia.Device.Tests.PlayerSupport
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PlacedOutputSupport

let private frames = 24000

let private preroll = 4000L

/// <summary>
/// Gives an Ok result or fails the test.
/// </summary>
/// <param name="result">The result.</param>
/// <returns>What the result holds.</returns>
let private made result =
    match result with
    | Ok value -> value
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// An output rendered by its device's pull, over a driven device of some channels.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="release">What releases the device.</param>
/// <returns>The output and the source the device pulls from.</returns>
let private pulledOn channels release =
    let device, source = drivenDeviceOf channels
    let output = Firing.overPulled settings { Channels = device; Stated = None; Free = release } |> made
    output, (source ()).Value

/// <summary>
/// The firings of a page: a held, a decaying and an echoing sound at several places, one with no place, and two at one sample.
/// </summary>
/// <returns>The firings.</returns>
let private firings () =
    let place across = Some(screenPoint across 0.0)
    let none = Map.empty

    [ { Sound = held; Frame = preroll; Place = place 0.5; Arguments = none }
      { Sound = lasting; Frame = preroll + 300L; Place = place -0.5; Arguments = none }
      { Sound = echoing; Frame = preroll + 300L; Place = None; Arguments = none }
      { Sound = lasting; Frame = preroll + 1500L; Place = place 0.0; Arguments = none }
      { Sound = held; Frame = preroll + 4000L; Place = place -0.25; Arguments = none } ]

/// <summary>
/// Fires each firing at its sample.
/// </summary>
/// <param name="each">The firing.</param>
/// <param name="output">The output.</param>
let private fired each output =
    match each.Place with
    | Some point -> output |> Firing.firePlacedAtFrame each.Frame point each.Sound |> made
    | None -> output |> Firing.fireAtFrame each.Frame each.Sound |> made

/// <summary>
/// With no thread the samples are, bit for bit, the offline composition of the same events, for blocks of one frame, of the turn's length and of many turns.
/// </summary>
/// <param name="first">The size of the first pattern of blocks.</param>
/// <param name="second">The size of the second.</param>
[<Theory>]
[<InlineData(1, 1)>]
[<InlineData(100, 37)>]
[<InlineData(256, 257)>]
[<InlineData(4800, 480)>]
let ``an output rendered by its device's pull equals the offline placed render of the same events`` first second =
    let output, source = pulledOn 2 ignore
    let events = firings ()
    events |> List.iter (fun each -> output |> Firing.prepare each.Sound |> made)
    events |> List.iter (fun each -> fired each output)
    let heard = pulledChannels source 2 [ first; second ] frames
    Firing.close output |> made |> ignore
    sameSamples (offlinePlaced events (layoutOf StandardLayout.stereo) frames) heard

/// <summary>
/// Every pull is answered in full at once, on the thread that asks, and no frame is counted late.
/// </summary>
[<Fact>]
let ``every pull is answered in full, silence before the first sound included`` () =
    let output, source = pulledOn 2 ignore

    [ 0; 1; 255; 256; 257; 4800; 9600 ]
    |> List.iter (fun asked ->
        let block = Array.create (asked * 2) 99.0f
        same asked (source.Fill(Span<float32>(block)))
        same true (block |> Array.forall (fun sample -> sample = 0.0f)))

    Firing.close output |> made |> ignore

/// <summary>
/// A sound fired without being prepared, after the device has begun to pull, is heard within two turns.
/// </summary>
[<Fact>]
let ``a sound fired while the device pulls is heard within two turns`` () =
    let output, source = pulledOn 2 ignore
    let before = Array.zeroCreate<float32> 9600
    source.Fill(Span<float32>(before)) |> ignore
    output |> Firing.firePlaced (screenPoint 0.0 0.0) lasting |> made
    let after = Array.zeroCreate<float32> (2 * 3 * settings.LargestBlock)
    same (3 * settings.LargestBlock) (source.Fill(Span<float32>(after)))
    same true (after |> Array.exists (fun sample -> sample <> 0.0f))
    Firing.close output |> made |> ignore

/// <summary>
/// A device of one channel plays too, and one of a count with no standard layout is refused.
/// </summary>
[<Fact>]
let ``one channel plays and a count with no standard layout is refused`` () =
    let output, source = pulledOn 1 ignore
    output |> Firing.fire lasting |> made
    same true (pulledChannels source 1 [ 480 ] 4800 |> Array.exists (fun sample -> sample <> 0.0f))
    Firing.close output |> made |> ignore
    let device, _ = drivenDeviceOf 3
    same (Some(NoStandardLayout 3)) (match Firing.overPulled settings { Channels = device; Stated = None; Free = ignore } with Error fault -> Some fault | Ok _ -> None)

/// <summary>
/// Closing stops the device and releases it once; what is fired afterwards is refused with a typed fault.
/// </summary>
[<Fact>]
let ``a closed output has released its device and refuses a sound`` () =
    let released = ref 0
    let output, _ = pulledOn 2 (fun () -> Interlocked.Increment(&released.contents) |> ignore)
    Firing.close output |> made |> ignore
    same 1 released.Value
    same true (match output |> Firing.fire lasting with Error(FireFault.NotAdmitted _) | Error(NotDelivered AlreadyStopped) -> true | _ -> false)

/// <summary>
/// A sound that ends by itself is let go at its end: a hundred fired one after another on an output of four voices, each once the one before has ended, steal nothing and refuse nothing, and each has its release in the journal.
/// </summary>
[<Fact>]
let ``sounds that have ended leave their voices free`` () =
    let device, source = drivenDeviceOf 2
    let output = Firing.overPulled { settings with Voices = 4 } { Channels = device; Stated = None; Free = ignore } |> made
    let apart = releaseAfter lasting + 480L
    [ 0L .. 99L ] |> List.iter (fun index -> output |> Firing.fireAtFrame (index * apart) lasting |> made)
    pulledChannels (source ()).Value 2 [ 4800 ] (int (100L * apart)) |> ignore
    let journal = Firing.close output |> made
    same [] (Journal.steals journal)
    same [] (Journal.refusals journal)
    same 200 (Journal.applied journal |> List.length)

/// <summary>
/// Letting a sound go at its end is not heard: the samples are those of a voice never released up to the end of the sound, and what is left out after it is under minus eighty decibels of the sound's peak.
/// </summary>
[<Fact>]
let ``letting a sound go at its end changes nothing that is heard`` () =
    for sound in [ lasting; echoing ] do
        let definitions = Fonia.Engine.Score.definitions 48000 [ writtenOf 1 sound ] |> made
        let start = eventsOf 1 1 0L sound |> List.head
        let engine = Engine.createDelivering WithVoices 48000 4 settings.StealSeconds definitions |> made |> Engine.enter [ start ]
        let layout = layoutOf StandardLayout.stereo
        let kept = Fonia.Device.Tests.PlacedSupport.offlineSpeakers engine frames (Fonia.Device.Tests.PlacedSupport.arrangementIn layout) (Fonia.Device.Tests.PlacedSupport.stillListener 4000000L)
        let ended = offlinePlaced [ { Sound = sound; Frame = 0L; Place = None; Arguments = Map.empty } ] layout frames
        let until = 2 * int (releaseAfter sound)
        let peak = kept |> Array.map abs |> Array.max
        same true (peak > 0.0f)
        sameSamples kept[.. until - 1] ended[.. until - 1]
        let largest = Array.map2 (fun left right -> abs (left - right)) kept[until..] ended[until..] |> Array.max
        Assert.True(largest <= peak * 1e-4f, $"what is left out reaches {largest} of a peak of {peak}")
