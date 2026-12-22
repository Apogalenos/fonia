module Fonia.Play.Tests.LevelsTests

open System
open System.Threading
open Xunit
open Fonia
open Fonia.Device
open Fonia.Place
open Fonia.Primitives
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.FakeAlsa
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PlacedOutputSupport

/// <summary>
/// The decibels of a magnitude, never below the floor.
/// </summary>
/// <param name="magnitude">The magnitude.</param>
/// <returns>The level.</returns>
let private decibels magnitude =
    max -120.0 (20.0 * Math.Log10 magnitude)

/// <summary>
/// Fails the test when the levels are not those of the last five blocks of ten milliseconds handed to the device.
/// </summary>
/// <param name="channels">The channels of the device.</param>
/// <param name="handed">The blocks of 480 frames handed to it, newest first.</param>
/// <param name="levels">The levels read.</param>
let private measures channels handed levels =
    let window = handed |> List.truncate 5
    same channels levels.ChannelLevels.Length
    same (int64 handed.Length * 480L) (int64 levels.EndFrame)

    levels.ChannelLevels
    |> List.iteri (fun channel level ->
        let samples =
            window
            |> List.collect (fun block -> [ for frame in 0..479 -> float (Array.item (frame * channels + channel) block) ])

        let peak = samples |> List.map abs |> List.max
        let mean = samples |> List.averageBy (fun sample -> sample * sample)
        Assert.True(abs (float level.PeakLevel - decibels peak) < 0.001, $"peak of channel {channel}: {float level.PeakLevel} against {decibels peak}")

        Assert.True(
            abs (float level.RmsLevel - decibels (sqrt mean)) < 0.001,
            $"rms of channel {channel}: {float level.RmsLevel} against {decibels (sqrt mean)}"
        ))

/// <summary>
/// Asks a source for blocks of 480 frames until three blocks have followed the first that was not silent, keeping each block as the device would play it.
/// </summary>
/// <param name="fill">The source's filling of an array.</param>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The blocks, newest first.</returns>
let private handedTo fill channels =
    let rec go handed remaining turns =
        match remaining, turns with
        | 0, _ -> handed
        | _, 0 -> failwith "the player gave no sound"
        | _ ->
            let block = Array.create (480 * channels) 0.0f
            let given = fill block
            Span<float32>(block, given * channels, (480 - given) * channels).Clear()

            match remaining < 4 || Array.exists ((<>) 0.0f) block with
            | true -> go (block :: handed) (remaining - 1) turns
            | false ->
                Thread.Sleep 1
                go (block :: handed) remaining (turns - 1)

    go [] 4 20000

/// <summary>
/// An output's levels are those of what its device was handed, and the floor once it is closed.
/// </summary>
[<Fact>]
let ``an output's levels are those of what its device was handed, and the floor once it is closed`` () =
    let device, source = drivenDevice ()

    match Firing.over settings ignore device with
    | Error fault -> failwith $"%A{fault}"
    | Ok output ->
        same (Ok()) (output |> Firing.fire held |> Result.mapError (fun _ -> ()))
        let handed = handedTo (fun block -> (source ()).Value.Fill(Span<float32> block)) 1
        measures 1 handed (Firing.levels output)
        Assert.True(float (Firing.levels output).ChannelLevels[0].PeakLevel > -60.0, "nothing was heard")
        Firing.close output |> ignore

        same
            [ { PeakLevel = OutputLevels.floorLevel
                RmsLevel = OutputLevels.floorLevel } ]
            (Firing.levels output).ChannelLevels

/// <summary>
/// A placed output has a level for each of its device's channels.
/// </summary>
[<Fact>]
let ``a placed output has a level for each of its device's channels`` () =
    let device, source = drivenDeviceOf 2

    match Firing.overPlaced settings Headphones ignore device with
    | Error fault -> failwith $"%A{fault}"
    | Ok output ->
        output |> Firing.firePlaced (screenPoint 0.9 0.0) held |> ignore
        let handed = handedTo (fun block -> (source ()).Value.Fill(Span<float32> block)) 2
        let levels = Firing.levels output
        measures 2 handed levels
        Assert.True(levels.ChannelLevels[1].RmsLevel > levels.ChannelLevels[0].RmsLevel, "the right channel was not the louder")
        Firing.close output |> ignore

/// <summary>
/// A one-channel output has the level of every channel of the device it is copied to.
/// </summary>
[<Fact>]
let ``a one-channel output has the level of every channel of the device it is copied to`` () =
    let pulse = make working
    let alsa = makeAlsa alsaWorking

    match (Backends.linuxOver pulse.Calls alsa.AlsaCalls 48000 0.5f).Open automatic with
    | Error fault -> failwith $"%A{fault}"
    | Ok opened ->
        let constant =
            { new IFrameSource with
                /// <summary>Gives one half on every frame.</summary>
                /// <param name="target">The span.</param>
                /// <returns>The frames.</returns>
                member _.Fill target =
                    target.Fill 0.5f
                    target.Length }

        same (Ok()) (opened.Playing.Start constant)
        pulse.Serve.Fill(Span<float32>(Array.zeroCreate 9600)) |> ignore
        let levels = opened.Levels()
        same 2 levels.ChannelLevels.Length

        for level in levels.ChannelLevels do
            Assert.True(abs (float level.PeakLevel - decibels 0.25) < 0.001, $"{float level.PeakLevel}")
            Assert.True(abs (float level.RmsLevel - decibels 0.25) < 0.001, $"{float level.RmsLevel}")

        opened.Release()

/// <summary>
/// The simulated backend measures its device.
/// </summary>
[<Fact>]
let ``the simulated backend measures its device`` () =
    match (Backends.simulatedAt 48000).Open automatic with
    | Error fault -> failwith $"%A{fault}"
    | Ok opened ->
        same 1 (opened.Levels()).ChannelLevels.Length
        opened.Release()
