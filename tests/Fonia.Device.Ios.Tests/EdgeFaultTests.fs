module Fonia.Device.Ios.Tests.EdgeFaultTests

open System
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// A source that gives the number one for every sample of its first calls, then throws, and counts its calls.
/// </summary>
/// <param name="good">The calls that succeed before the first that throws.</param>
/// <returns>The source and the number of calls so far.</returns>
let private breakingAfter good =
    let calls = ref 0

    { new IFrameSource with
        /// <summary>Fills the block with ones, or throws.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames given.</returns>
        member _.Fill target =
            match Interlocked.Increment(&calls.contents) > good with
            | true -> raise (InvalidOperationException "the source broke")
            | false ->
                target.Fill 1.0f
                target.Length / 2 },
    (fun () -> Volatile.Read(&calls.contents))

let private fault = "InvalidOperationException", "the source broke"

/// <summary>
/// A source that throws on the system's thread is stopped at the callback's edge by the one handler the macOS backend has: the block is silence, the call returns success, the device is faulted, the port and the account tell it once, and the source is not called again.
/// </summary>
[<Fact>]
let ``a source that throws gives silence, one event, a faulted device and no further call`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = breakingAfter 0
    same (Ok()) (device.Device.Start source)
    let status, samples, silent = ask fake 2 8
    same 0 status
    same (Array.zeroCreate 16) samples
    same true silent
    same (Faulted fault) (device.Device.State())
    same [ CallbackFaulted fault ] (device.Device.TakeEvents())
    same [ CallbackThrew fault ] (device.TakeEvents())
    let _, later, laterSilent = ask fake 2 8
    same (Array.zeroCreate 16) later
    same true laterSilent
    same 1 (calls ())
    same [] (device.Device.TakeEvents())
    same [] (device.TakeEvents())
    same (Error(DeviceFaulted fault)) (device.Device.Start source)
    same (Error(DeviceFaulted fault)) (device.Device.Stop())
    same (Faulted fault) (device.Device.State())
    same 1 (fake.Log() |> List.filter ((=) "Stop") |> List.length)
    same [] (device.Close())
    same Gone (device.Device.State())

/// <summary>
/// Blocks given before the source threw are heard as given; the block that threw and every later one are silent.
/// </summary>
[<Fact>]
let ``a source that throws after good blocks keeps them and then goes silent`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = breakingAfter 2
    same (Ok()) (device.Device.Start source)
    let _, first, _ = ask fake 2 4
    let _, second, _ = ask fake 2 4
    same (Array.create 8 1.0f) first
    same (Array.create 8 1.0f) second
    same Started (device.Device.State())
    let _, third, thirdSilent = ask fake 2 4
    same (Array.zeroCreate 8) third
    same true thirdSilent
    same (Faulted fault) (device.Device.State())
    same 3 (calls ())
    same [ CallbackFaulted fault ] (device.Device.TakeEvents())

/// <summary>
/// A device that was interrupted and then faulted is not run again by the end of the interruption: a fault is the first thing that ended it.
/// </summary>
[<Fact>]
let ``a faulted device is not resumed by the end of an interruption`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = breakingAfter 0
    same (Ok()) (device.Device.Start source)
    ask fake 2 4 |> ignore
    fake.Announce SessionInterruptionBegan
    fake.Announce(SessionInterruptionEnded true)
    same (Faulted fault) (device.Device.State())
    same 1 (fake.Log() |> List.filter ((=) "Start") |> List.length)
    same 1 (calls ())
