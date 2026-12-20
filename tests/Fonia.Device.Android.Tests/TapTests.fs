module Fonia.Device.Android.Tests.TapTests

open System
open Xunit
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem
open Fonia.Device.Android.Tests.StreamingTests

/// <summary>
/// What the tap keeps is what the system took, byte for byte and in order, and what the source gave in the granted format: the last managed point equals the stream.
/// </summary>
[<Fact>]
let ``the tap keeps the bytes the system took`` () =
    let facts = { emulator with FramesPerBurst = 37 }
    let fake = make facts [] (fun index frames -> min frames (1 + index % 5 * 9)) 5000
    let tap, tapped = Tap.over (5000 * 8) fake.Calls
    let stream = AaudioDevice.openWith tapped automatic |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    playUntil stream fake source (1500 * 8)
    let kept = tap.Taken()
    same (fake.Heard()) kept
    same (floatBytes 2 (kept.Length / 8)) kept
    Assert.False(tap.Overflowed())

/// <summary>
/// A tap with less room than the stream needs keeps what fits, says that it overflowed, and keeps the rest of the stream out without failing the write.
/// </summary>
[<Fact>]
let ``a tap without room says so and the stream goes on`` () =
    let facts = { emulator with FramesPerBurst = 10 }
    let fake = takingAll facts 5000
    let tap, tapped = Tap.over 200 fake.Calls
    let stream = AaudioDevice.openWith tapped automatic |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    playUntil stream fake source (1000 * 8)
    Assert.True(tap.Overflowed())
    same (fake.Heard() |> Array.truncate (tap.Taken()).Length) (tap.Taken())
    Assert.True((tap.Taken()).Length <= 200)
