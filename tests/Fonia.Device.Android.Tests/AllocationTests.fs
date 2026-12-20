[<Xunit.Collection("allocation")>]
module Fonia.Device.Android.Tests.AllocationTests

open System
open Xunit
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem
open Fonia.Device.Android.Tests.StreamingTests

/// <summary>
/// The bytes the writing thread allocated in each of three consecutive windows of 200 writes after a warm-up of 50 writes.
/// </summary>
/// <param name="seen">The thread's allocated bytes at the start of each write, in order.</param>
/// <returns>The growth of the counter over [50, 250), [250, 450) and [450, 650), in bytes.</returns>
let private windowsOf seen =
    let window start finish = 0L + Array.item finish seen - Array.item start seen
    [ window 50 250
      window 250 450
      window 450 650 ]

/// <summary>
/// Fails the test unless the writing thread allocated nothing in the least of its three windows; when it did allocate, the failure names the windows and, as a diagnostic that asserts nothing, the writes at whose start the counter was found grown.
/// </summary>
/// <param name="label">What the trace is of, for the failure.</param>
/// <param name="seen">The thread's allocated bytes at the start of each write, in order.</param>
let private assertSteady label seen =
    Assert.True(Array.length seen > 650)
    let windows = windowsOf seen

    match List.min windows with
    | 0L -> ()
    | least ->
        let grew =
            seen
            |> Array.skip 50
            |> Array.take 601
            |> Array.pairwise
            |> Array.indexed
            |> Array.choose (fun (index, (before, after)) ->
                match after - before with
                | 0L -> None
                | bytes -> Some(index + 51, bytes))

        Assert.Fail $"{label}: windows %A{windows}, least %d{least}, writes that grew the counter (index, bytes) %A{grew}"

/// <summary>
/// The writing thread allocates nothing in steady state, in the least of three windows of 200 writes after a warm-up of 50 writes: the source's call, the padding, the packing, the write and the look at the underruns every sixteenth block, for a float stream, a 16-bit stream with dither and two channels, and a 24-bit packed mono stream.
/// </summary>
[<Fact>]
let ``the writing thread allocates nothing between writes`` () =
    [ emulator, automatic
      { emulator with StreamEncoding = Some Integer16; StreamChannels = 2 }, { automatic with AskedEncoding = EncodingOf Integer16 }
      { emulator with StreamEncoding = Some Integer24Packed; StreamChannels = 1 }, { automatic with AskedEncoding = EncodingOf Integer24Packed } ]
    |> List.iter (fun (facts, request) ->
        let fake = takingAll { facts with FramesPerBurst = 64 } 200000
        let stream = opened fake request
        let source, _ = ramp 1024.0f facts.StreamChannels 40
        same (Ok()) (stream.Device.Start source)
        Assert.True(eventually (fun () -> fake.Writes() > 700))
        same (Ok()) (stream.Device.Stop())
        assertSteady $"%A{facts.StreamEncoding}" (fake.AllocatedAtWrite()))

/// <summary>
/// The writing thread allocates nothing through the tap either, in the least of three windows of 200 writes after a warm-up of 50 writes.
/// </summary>
[<Fact>]
let ``the tap allocates nothing on a write`` () =
    let facts = { emulator with FramesPerBurst = 64 }
    let fake = takingAll facts 200000
    let tap, tapped = Tap.over (200000 * 8) fake.Calls
    let stream = AaudioDevice.openWith tapped automatic |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let source, _ = ramp 1024.0f 2 64
    playUntil stream fake source (800 * 64 * 8)
    assertSteady "the tap" (tap.AllocatedAtWrite())
