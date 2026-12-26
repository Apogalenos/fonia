module Fonia.Play.Tests.PlacedOutputTests

open System
open System.Diagnostics
open Xunit
open Fonia
open Fonia.Music
open Fonia.Engine
open Fonia.Device
open Fonia.Output
open Fonia.Place
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PlacedOutputSupport

let private frames = 24000

let private preroll = 4000L

let private window = Region.ofSize 800.0 600.0

/// <summary>
/// A control of the reference size, so that it is placed and not pitched, in a window of 800 by 600.
/// </summary>
/// <param name="left">The left edge.</param>
/// <param name="top">The top edge.</param>
/// <returns>The control.</returns>
let private referenceAt left top =
    { Window = window
      Bounds = { Region.ofSize 64.0 64.0 with Left = left; Top = top } }

let private right = referenceAt 700.0 268.0

let private left = referenceAt 36.0 268.0

let private centre = referenceAt 368.0 268.0

let private two = layoutOf StandardLayout.stereo

/// <summary>
/// Gives an Ok result or fails the test.
/// </summary>
/// <param name="result">The result.</param>
let private ok result =
    match result with
    | Ok _ -> ()
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// An output over a driven device of the channels of a layout.
/// </summary>
/// <param name="layout">The layout.</param>
/// <returns>The output and the source the device pulls from.</returns>
let private startedOn layout =
    let device, source = drivenDeviceOf (Layout.channelCount layout)

    match Firing.overPlaced settings layout ignore device with
    | Ok output -> output, (source ()).Value
    | Error fault -> failwith $"the placed output was refused: %A{fault}"

/// <summary>
/// An output over a driven device of one channel.
/// </summary>
/// <returns>The output and the source the device pulls from.</returns>
let private startedOnOne () =
    let device, source = drivenDevice ()

    match Firing.over settings ignore device with
    | Ok output -> output, (source ()).Value
    | Error fault -> failwith $"the output was refused: %A{fault}"

/// <summary>
/// Closes an output and gives the journal.
/// </summary>
/// <param name="output">The output.</param>
/// <returns>The journal.</returns>
let private closed output =
    match Firing.close output with
    | Ok journal -> journal
    | Error fault -> failwith $"the output could not be closed: %A{fault}"

/// <summary>
/// What a control fires at a sample on a placed output gives when the device is pulled, and the output closed.
/// </summary>
/// <param name="layout">The layout.</param>
/// <param name="control">The control.</param>
/// <param name="sound">The sound.</param>
/// <returns>The interleaved samples.</returns>
let private heardFrom layout control sound =
    let output, source = startedOn layout
    output |> Firing.prepare sound |> ok
    output |> Firing.fireFromAtFrame preroll control sound |> ok
    let heard = pulledChannels source (Layout.channelCount layout) [ 128 ] frames
    closed output |> ignore
    heard

/// <summary>
/// Sounds fired at stated samples at stated places, and one with no place, onto an output of two loudspeakers give, bit for bit, the offline composition of the same events, for three patterns of device blocks.
/// </summary>
/// <param name="first">The size of the first pattern of blocks.</param>
/// <param name="second">The size of the second.</param>
[<Theory>]
[<InlineData(64, 64)>]
[<InlineData(100, 37)>]
[<InlineData(256, 1)>]
let ``sounds fired at stated samples and places equal the offline placed render of the same events`` first second =
    let place across = Some(screenPoint across 0.0)
    let none = Map.empty

    let firings =
        [ { Sound = held; Frame = preroll; Place = place 0.5; Arguments = none }
          { Sound = lasting; Frame = preroll + 300L; Place = place -0.5; Arguments = none }
          { Sound = echoing; Frame = preroll + 300L; Place = None; Arguments = none }
          { Sound = lasting; Frame = preroll + 1500L; Place = place 0.0; Arguments = none }
          { Sound = held; Frame = preroll + 4000L; Place = place -0.25; Arguments = none }
          { Sound = echoing; Frame = preroll + 4010L; Place = place 0.25; Arguments = none } ]

    let output, source = startedOn two
    firings |> List.iter (fun each -> output |> Firing.prepare each.Sound |> ok)

    firings
    |> List.iter (fun each ->
        match each.Place with
        | Some point -> output |> Firing.firePlacedAtFrame each.Frame point each.Sound |> ok
        | None -> output |> Firing.fireAtFrame each.Frame each.Sound |> ok)

    let heard = pulledChannels source 2 [ first; second ] frames
    closed output |> ignore
    sameSamples (offlinePlaced firings two frames) heard

/// <summary>
/// A control at the right of its window gives more level on the right loudspeaker than on the left, one at the left the reverse, one at the centre the same on both; each equals the offline composition at the place the position function gives it.
/// </summary>
[<Fact>]
let ``a control at the right of its window sounds louder on the right loudspeaker`` () =
    let heardAt control = heardFrom two control lasting

    let offlineAt control =
        offlinePlaced [ { Sound = lasting; Frame = preroll; Place = Some(Position.across control); Arguments = Map.empty } ] two frames

    let atRight, atLeft, atCentre = heardAt right, heardAt left, heardAt centre
    let energy channel samples = energyOf 2 channel samples
    Assert.True(energy 1 atRight > 2.0 * energy 0 atRight, "the right control is not louder on the right")
    Assert.True(energy 0 atLeft > 2.0 * energy 1 atLeft, "the left control is not louder on the left")
    sameSamples (offlineAt right) atRight
    sameSamples (offlineAt left) atLeft
    sameSamples (offlineAt centre) atCentre
    same (energy 0 atCentre) (energy 1 atCentre)

/// <summary>
/// A control and its mirror in the window give the same sound with the two loudspeakers exchanged.
/// </summary>
[<Fact>]
let ``a control and its mirror give the two loudspeakers exchanged`` () =
    let atRight, atLeft = heardFrom two right lasting, heardFrom two left lasting
    let exchanged = atRight |> Array.mapi (fun index _ -> atRight[index ^^^ 1])
    sameSamples atLeft exchanged

/// <summary>
/// On an output of one loudspeaker the place of a control changes nothing: a firing from a control at the right, the left or the centre gives, bit for bit, the samples of a firing with no place.
/// </summary>
[<Fact>]
let ``on one loudspeaker the place changes nothing`` () =
    let heardOne fire =
        let output, source = startedOnOne ()
        output |> Firing.prepare lasting |> ok
        fire output |> ok
        let heard = pulled source [ 128 ] frames
        closed output |> ignore
        heard

    let unplaced = heardOne (Firing.fireAtFrame preroll lasting)

    for control in [ right; left; centre ] do
        sameSamples unplaced (heardOne (Firing.fireFromAtFrame preroll control lasting))

    Assert.True(Array.exists (fun sample -> sample <> 0.0f) unplaced, "the sound was silent")

/// <summary>
/// A control twice as large in each direction starts the sound three hundred cents lower, by the crossings of zero.
/// </summary>
[<Fact>]
let ``a control twice as large gives the stated lower pitch`` () =
    let sine = Synth.sineNote A4
    let small = { Window = window; Bounds = Region.ofSize 64.0 64.0 }
    let large = { Window = window; Bounds = Region.ofSize 128.0 128.0 }
    same -300.0<cent> (Sizing.cents large.Bounds)
    same 0.0<cent> (Sizing.cents small.Bounds)

    let heardOne control =
        let output, source = startedOnOne ()
        output |> Firing.fireFromAtFrame preroll control sine |> ok
        let heard = pulled source [ 128 ] frames
        closed output |> ignore
        heard

    let atSmall, atLarge = heardOne small, heardOne large
    let ratio = float (crossingsOf atLarge) / float (crossingsOf atSmall)
    let expected = Math.Pow(2.0, -300.0 / 1200.0)
    Assert.True(abs (ratio - expected) < 0.03, $"the pitch ratio was {ratio}, the stated one is {expected}")

    Assert.True(Array.exists (fun sample -> sample <> 0.0f) atLarge, "the sound was silent")

/// <summary>
/// Firing more sounds than the output has voices is never refused: the engine steals, and the journal says so; the later release of a stolen instance is the one thing refused, as an instance that is not there.
/// </summary>
[<Fact>]
let ``a firing beyond the voices steals and is journalled not refused`` () =
    let outputOf sound =
        let output, source = startedOn two
        output |> Firing.prepare sound |> ok

        for index in 0..39 do
            output |> Firing.firePlacedAtFrame preroll (screenPoint (float (index - 20) / 40.0) 0.0) sound |> ok

        pulledChannels source 2 [ 256 ] 8000 |> ignore
        closed output

    let lastingJournal = outputOf lasting
    Assert.True(not (List.isEmpty (Journal.steals lastingJournal)), "no instance was stolen")
    same true (Journal.refusals lastingJournal |> List.forall (fun (_, reason) -> reason = Reason.UnknownInstance))

    let heldJournal = outputOf held
    Assert.True(not (List.isEmpty (Journal.steals heldJournal)), "no held instance was stolen")
    same true (Journal.refusals heldJournal |> List.forall (fun (_, reason) -> reason = Reason.UnknownInstance))

/// <summary>
/// A thousand placed firings of a prepared sound return within five seconds in all and are never refused, whatever the device does.
/// </summary>
[<Fact>]
let ``a thousand placed firings return within the stated bound`` () =
    let output, _ = startedOn two
    output |> Firing.prepare lasting |> ok
    let watch = Stopwatch.StartNew()
    let results = [ for index in 1..1000 -> output |> Firing.fireFrom (referenceAt (float (index % 700)) 268.0) lasting ]
    watch.Stop()
    Assert.True(watch.Elapsed < TimeSpan.FromSeconds 5.0, $"a thousand firings took {watch.Elapsed}")
    same true (results |> List.forall (fun each -> each = Ok()))
    closed output |> ignore

/// <summary>
/// The device's callback allocates nothing while placed sounds are playing.
/// </summary>
[<Fact>]
let ``the device callback allocates nothing while placed sounds play`` () =
    let output, source = startedOn two
    output |> Firing.prepare held |> ok

    for index in 0..7 do
        output |> Firing.fireFromAtFrame preroll (referenceAt (float (index * 80)) 268.0) held |> ok

    pulledChannels source 2 [ 256 ] 6000 |> ignore
    let block = Array.zeroCreate<float32> 512
    let allocated = Fonia.Tests.Allocation.bytesOverRuns 20 (fun () -> source.Fill(Span<float32>(block)) |> ignore)
    closed output |> ignore
    same 0L allocated

/// <summary>
/// The standard layout of a device is that of its channel count: one, two, four, six and eight channels have one; three, five, seven, none and nine have none.
/// </summary>
[<Fact>]
let ``the standard layout is that of the channel count`` () =
    for channels in [ 1; 2; 4; 6; 8 ] do
        match Firing.standardLayoutOf channels with
        | Some layout -> same channels (Layout.channelCount layout)
        | None -> Assert.Fail $"no layout for {channels} channels"

    for channels in [ 0; 3; 5; 7; 9 ] do
        same true (Firing.standardLayoutOf channels |> Option.isNone)

/// <summary>
/// On loudspeakers with height the place of a control has height too: a control at the top of its window equals the offline composition at the point that takes the height.
/// </summary>
[<Fact>]
let ``on loudspeakers with height the place of a control takes its height`` () =
    let layout = layoutOf StandardLayout.fivePointOneTwo
    let high = { Window = window; Bounds = { Region.ofSize 64.0 64.0 with Left = 700.0; Top = 0.0 } }
    let heard = heardFrom layout high lasting
    let at place = offlinePlaced [ { Sound = lasting; Frame = preroll; Place = Some place; Arguments = Map.empty } ] layout frames
    sameSamples (at (Position.acrossAndUp high)) heard

/// <summary>
/// An output of headphones, which a program states, plays a placed sound: both ears hear it and the right control is louder in the right ear.
/// </summary>
[<Fact>]
let ``an output of headphones plays a placed sound`` () =
    let device, source = drivenDeviceOf 2

    let output =
        match Firing.overPlaced settings Headphones ignore device with
        | Ok made -> made
        | Error fault -> failwith $"%A{fault}"

    output |> Firing.prepare lasting |> ok
    output |> Firing.fireFromAtFrame preroll right lasting |> ok
    let heard = pulledChannels (source ()).Value 2 [ 128 ] frames
    closed output |> ignore
    Assert.True(energyOf 2 1 heard > energyOf 2 0 heard, "the right ear was not the louder")
    Assert.True(energyOf 2 0 heard > 0.0, "the left ear heard nothing")

/// <summary>
/// The environment variable of a simulated device may name its channels.
/// </summary>
[<Fact>]
let ``a simulated device names its channels or has one`` () =
    let named text =
        match text with
        | Backends.SimulatedWith(rate, channels) -> Some(rate, channels)
        | _ -> None

    same (Some(48000, 2)) (named "simulated:48000:2")
    same (Some(44100, 1)) (named "simulated:44100")
    same None (named "simulated:48000:0")
    same None (named "simulated:48000:2:3")
    same None (named "real")
    same None (named null)

/// <summary>
/// An output opened over the simulated placed backend takes placed firings and closes; a device of a count with no standard layout is a typed fault unless the program states the layout.
/// </summary>
[<Fact>]
let ``an output opens over a simulated placed backend`` () =
    match Firing.openPlacedWith OutputSettings.standard None (Backends.placedSimulatedAt 48000 2) with
    | Error fault -> failwith $"%A{fault}"
    | Ok output ->
        output |> Firing.fireFrom right lasting |> ok
        closed output |> ignore

    match Firing.openPlacedWith OutputSettings.standard None (Backends.placedSimulatedAt 48000 3) with
    | Error(NoStandardLayout 3) -> ()
    | other -> failwith $"expected NoStandardLayout 3: %A{other}"

/// <summary>
/// A closed placed output refuses a placed firing with a typed fault.
/// </summary>
[<Fact>]
let ``a closed placed output refuses to fire`` () =
    let output, _ = startedOn two
    output |> Firing.prepare lasting |> ok
    closed output |> ignore
    same true (match output |> Firing.fireFrom right lasting with Error(NotDelivered AlreadyStopped) -> true | _ -> false)

/// <summary>
/// A pitched and placed firing equals, bit for bit, the offline composition of the steerable sound started with the argument the pitching function gives at the place the position function gives.
/// </summary>
[<Fact>]
let ``a pitched and placed firing equals the offline render of the steerable sound with its argument`` () =
    let sine = Synth.sineNote A4
    let large = { Window = window; Bounds = { Region.ofSize 128.0 128.0 with Left = 600.0; Top = 100.0 } }
    let steerable = Pitching.steerable sine |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let name, value = Pitching.argument (Sizing.cents large.Bounds) steerable
    let heard = heardFrom two large sine

    let expected =
        offlinePlaced
            [ { Sound = steerable.SteeredSound
                Frame = preroll
                Place = Some(Position.across large)
                Arguments = Map [ ParameterName name, float32 value ] } ]
            two
            frames

    sameSamples expected heard

/// <summary>
/// A sound made of a patch, which has no oscillator to pitch, fired from a control of another size than the reference is heard at its own pitch and at the control's place: bit for bit the offline composition with no argument.
/// </summary>
[<Fact>]
let ``a sound that cannot be pitched is heard at its own pitch from a control of any size`` () =
    let drawn =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 440.0)
        |> Sound.lasting 0.1<s>

    let wide = { Window = window; Bounds = { Region.ofSize 200.0 38.0 with Left = 560.0; Top = 268.0 } }
    same true (Sizing.cents wide.Bounds <> 0.0<cent>)
    same (Error NotPitchable) (Pitching.steerable drawn)

    let heard = heardFrom two wide drawn
    let place = Some(Position.across wide)
    sameSamples (offlinePlaced [ { Sound = drawn; Frame = preroll; Place = place; Arguments = Map.empty } ] two frames) heard
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) heard, "the sound was silent")
