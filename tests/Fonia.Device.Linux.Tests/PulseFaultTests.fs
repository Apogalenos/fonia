module Fonia.Device.Linux.Tests.PulseFaultTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.PulsePlayingTests

let private fault = "InvalidOperationException", "the source broke"

/// <summary>
/// A source that counts its calls, writes a one and throws.
/// </summary>
/// <param name="calls">The count of calls.</param>
/// <returns>The source.</returns>
let private throwingSource calls =
    { new IFrameSource with
        /// <summary>Writes a one, counts the call and throws.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>Never.</returns>
        member _.Fill target =
            target[0] <- 1.0f
            calls.contents <- calls.contents + 1
            raise (InvalidOperationException "the source broke") }

/// <summary>
/// A source that throws on the library's thread does not end the process: the pull answers silence, the device is faulted with the exception's type and message, and the event is told once.
/// </summary>
[<Fact>]
let ``a source that throws in the callback leaves the device faulted and tells the event once`` () =
    let fake, device = opened working ServerDefault
    let calls = ref 0
    same (Ok()) (device.Port.Start(throwingSource calls))

    let answered, buffer = served fake 10
    same 0 answered
    same (Array.zeroCreate<float32> 20) buffer
    same (Faulted fault) (device.Port.State())
    same [ CallbackFaulted fault ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())
    same 1 calls.Value

/// <summary>
/// After the fault the source is not called again and every block is silence.
/// </summary>
[<Fact>]
let ``after the fault the source is not called again and every block is silence`` () =
    let fake, device = opened working ServerDefault
    let calls = ref 0
    device.Port.Start(throwingSource calls) |> ignore
    served fake 10 |> ignore

    let second = served fake 10
    let third = served fake 10

    same (0, Array.zeroCreate<float32> 20) second
    same (0, Array.zeroCreate<float32> 20) third
    same 1 calls.Value
    same [ CallbackFaulted fault ] (device.Port.TakeEvents())

/// <summary>
/// A faulted device stops once, releasing its stream, and answers the fault of the source to every stop and start after.
/// </summary>
[<Fact>]
let ``a faulted device releases its stream at the stop and answers the fault to every call after`` () =
    let fake, device = opened working ServerDefault
    let calls = ref 0
    device.Port.Start(throwingSource calls) |> ignore
    served fake 10 |> ignore

    same (Error(DeviceFaulted fault)) (device.Port.Stop())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())
    same (Faulted fault) (device.Port.State())
    same (Error(DeviceFaulted fault)) (device.Port.Stop())
    same (Error(DeviceFaulted fault)) (device.Port.Start(throwingSource calls))
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())
    same None (device.Buffer())

/// <summary>
/// Closing a faulted device that was not stopped releases its stream and disconnects.
/// </summary>
[<Fact>]
let ``closing a faulted device releases its stream and disconnects`` () =
    let fake, device = opened working ServerDefault
    let calls = ref 0
    device.Port.Start(throwingSource calls) |> ignore
    served fake 10 |> ignore

    same (Ok()) (device.Close())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close"; "disconnect" ] (fake.Log())

/// <summary>
/// A source that throws while the stream is still being made, as when the stream becomes ready, leaves the start answering Ok and the device faulted, with its stream held for the stop.
/// </summary>
[<Fact>]
let ``a source that throws while the stream is being made leaves the start Ok and the device faulted with its stream held`` () =
    let fake, device = opened { working with PullsWhileOpening = true } ServerDefault
    let calls = ref 0

    same (Ok()) (device.Port.Start(throwingSource calls))
    same (Faulted fault) (device.Port.State())
    same [ CallbackFaulted fault ] (device.Port.TakeEvents())
    same (Error(DeviceFaulted fault)) (device.Port.Stop())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())
    same 1 calls.Value

/// <summary>
/// A server that is lost after the fault makes the device gone, as it does for any device that holds a stream, with the removal told once.
/// </summary>
[<Fact>]
let ``a server lost after the fault makes the device gone and tells the removal once`` () =
    let fake, device = opened working ServerDefault
    let calls = ref 0
    device.Port.Start(throwingSource calls) |> ignore
    served fake 10 |> ignore

    fake.Raise(ContextFailed ConnectionTerminated)

    same Gone (device.Port.State())
    same [ CallbackFaulted fault; DeviceRemoved ] (device.Port.TakeEvents())
