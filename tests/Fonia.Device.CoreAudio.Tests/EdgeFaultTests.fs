module Fonia.Device.CoreAudio.Tests.EdgeFaultTests

open System
open System.Diagnostics
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// A source that gives its frames and throws at the call the test names.
/// </summary>
/// <param name="failAt">The call that throws, counting from one.</param>
/// <returns>The source and the number of calls so far.</returns>
let private throwing failAt =
    let calls = ref 0

    { new IFrameSource with
        /// <summary>Gives ones, and throws at the call named.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames given.</returns>
        member _.Fill target =
            calls.Value <- calls.Value + 1

            match calls.Value = failAt with
            | true -> invalidOp "the source of the test throws"
            | false ->
                target.Fill 1.0f
                target.Length / 2 },
    (fun () -> calls.Value)

/// <summary>
/// An exception from the source never leaves the callback: the call answers success with a silent buffer, the exception is an event with its type and message, the device is faulted and not gone, the source is not asked again, and a stop does not wait for the call that threw and says the device is faulted.
/// </summary>
[<Fact>]
let ``an exception from the source is stopped at the edge and the device is faulted`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, calls = throwing 3
    let source2, _ = throwing 99
    same (Ok()) (device.Port.Start source)
    same (0, List.replicate 8 1.0f) (let status, samples, _ = ask fake 2 4 in status, List.ofArray samples)
    ask fake 2 4 |> ignore
    let status, samples, flagged = ask fake 2 4
    same 0 status
    same (List.replicate 8 0.0f) (List.ofArray samples)
    same true flagged
    let fault = "InvalidOperationException", "the source of the test throws"
    same (Faulted fault) (device.Port.State())
    same [ SystemEvent.CallbackFaulted fault ] (device.TakeEvents())
    same [ Fonia.Device.DeviceEvent.CallbackFaulted fault ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())
    let afterwards, silent, _ = ask fake 2 4
    same 0 afterwards
    same (List.replicate 8 0.0f) (List.ofArray silent)
    same 3 (calls ())
    let clock = Stopwatch.StartNew()
    same (Error(DeviceFaulted fault)) (device.Port.Stop())
    same true (clock.ElapsedMilliseconds < 500L)
    same (Faulted fault) (device.Port.State())
    same (Error(DeviceFaulted fault)) (device.Port.Stop())
    same (Error(DeviceFaulted fault)) (device.Port.Start source2)
    same [] (device.Close())
