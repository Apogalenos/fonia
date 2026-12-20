module Fonia.Device.Windows.Tests.TapTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// The bytes of float32 samples, little-endian, one after another.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The bytes.</returns>
let private bytesOf samples =
    samples |> Array.map BitConverter.SingleToInt32Bits |> Array.collect BitConverter.GetBytes

/// <summary>
/// Makes a port tap that keeps the first bytes and a device on a fake whose calls are wrapped by the seam's tap, and plays three buffers through it.
/// </summary>
/// <param name="capacity">The bytes the tap keeps.</param>
/// <returns>The fake, the tap with its readers, and the device stopped.</returns>
let private played capacity =
    let fake = make [] 480 builtIn

    match Tap.make capacity with
    | Error fault -> failwith $"the tap was refused: %A{fault}"
    | Ok tapped ->
        let device = opened { fake with Calls = SeamTaps.over tapped.Tap 2 fake.Calls } automatic
        let source, _, _ = counting 100000 2
        same (Ok()) (device.Device.Start source)

        for _ in 1..3 do
            fake.Tick()

        Assert.True(fake.AwaitGiven 3)
        same (Ok()) (device.Device.Stop())
        fake, tapped

/// <summary>
/// What the port's tap kept is what the fake saw handed back: the same bytes, buffer after buffer, and nothing lost.
/// </summary>
[<Fact>]
let ``the port's tap keeps the bytes that were handed to the system`` () =
    let fake, tapped = played 100000
    let given = fake.Given()
    same (given |> List.collect (fun each -> List.ofArray (bytesOf each.Samples)) |> Array.ofList) (tapped.Captured())
    same (bytesOf (numbers 2 0 480)) (Array.sub (tapped.Captured()) 0 (480 * 8))
    same 0L (tapped.Lost())
    fake.Free()

/// <summary>
/// A port tap with less room than the stream hands over keeps what fits, counts the rest as lost, and lets the stream carry on unhurt.
/// </summary>
[<Fact>]
let ``a tap that is full keeps its capacity and counts the rest lost while the stream goes on`` () =
    let fake, tapped = played 600
    let given = fake.Given()
    same 600 (Array.length (tapped.Captured()))
    same (bytesOf (numbers 2 0 75)) (tapped.Captured())
    same (int64 (List.sumBy _.Frames given * 8 - 600)) (tapped.Lost())
    same true (List.length given >= 3)
    fake.Free()

/// <summary>
/// A tap is told one buffer at a time, with the bytes of exactly the frames given back, and a buffer given back silent is told as zeros.
/// </summary>
[<Fact>]
let ``a tap is told each buffer's bytes as it was given back, silence included`` () =
    let fake = make [] 480 builtIn
    let lengths = ref []
    let zeros = ref true

    let tap =
        { new ITap with
            /// <summary>Notes the length and whether the bytes are all zero.</summary>
            /// <param name="written">The bytes handed to the system.</param>
            member _.Observe written =
                let length = written.Length
                let silent = written.IndexOfAnyExcept(0uy) < 0

                lock lengths (fun () ->
                    lengths.Value <- length :: lengths.Value
                    zeros.Value <- zeros.Value && silent) }

    let device = opened { fake with Calls = SeamTaps.over tap 2 fake.Calls } automatic
    let source, _, _ = counting 0 2
    same (Ok()) (device.Device.Start source)

    for _ in 1..2 do
        fake.Tick()

    Assert.True(fake.AwaitGiven 2)
    same (Ok()) (device.Device.Stop())
    let given = fake.Given()
    same (given |> List.map (fun each -> each.Frames * 8)) (lock lengths (fun () -> List.rev lengths.Value))
    same [ 2; 2 ] (given |> List.truncate 2 |> List.map _.Flags)
    same true zeros.Value
    fake.Free()
