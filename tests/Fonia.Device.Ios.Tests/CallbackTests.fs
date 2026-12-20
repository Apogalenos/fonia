module Fonia.Device.Ios.Tests.CallbackTests

open Xunit
open Fonia.Device
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// The callback hands the source's frames to the lent buffer, whatever the block length: zero, one, odd, the period of 512, one more and one less, and a length that is a multiple of no vector width.
/// </summary>
[<Fact>]
let ``the callback gives the source's samples for every block length`` () =
    for frames in [ 0; 1; 7; 511; 512; 513; 557; 558; 1500 ] do
        let fake = make [] simulator hardware44100
        let device = (opened fake automatic).Device
        let source, _ = counting 100000 2
        same (Ok()) (device.Start source)
        let status, samples, silent = ask fake 2 frames
        same 0 status
        same (Array.init (frames * 2) (fun index -> float32 (index + 1))) samples
        same (frames = 0) silent

/// <summary>
/// A source with fewer frames than asked is padded with silence, and a source that is empty flags the block silent.
/// </summary>
[<Fact>]
let ``a source that gives less is padded with silence`` () =
    let fake = make [] simulator hardware44100
    let device = (opened fake automatic).Device
    let source, _ = counting 3 2
    same (Ok()) (device.Start source)
    let _, samples, silent = ask fake 2 8
    same [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.0f |] samples
    same false silent
    let _, again, silentAgain = ask fake 2 4
    same (Array.zeroCreate 8) again
    same true silentAgain

/// <summary>
/// Until it is started, and after it is stopped, the device answers silence and does not ask the source.
/// </summary>
[<Fact>]
let ``a device that is not running answers silence and does not call the source`` () =
    let fake = make [] simulator hardware44100
    let device = (opened fake automatic).Device
    let source, calls = counting 100 2
    let _, before, flaggedBefore = ask fake 2 16
    same (Array.zeroCreate 32) before
    same true flaggedBefore
    same (Ok()) (device.Start source)
    ask fake 2 16 |> ignore
    same 1 (calls ())
    same (Ok()) (device.Stop())
    let _, after, flaggedAfter = ask fake 2 16
    same (Array.zeroCreate 32) after
    same true flaggedAfter
    same 1 (calls ())

/// <summary>
/// The callback is the shared one: a list of another shape is made silent, never read past its end.
/// </summary>
[<Fact>]
let ``a list of buffers of another shape is answered with silence`` () =
    let fake = make [] simulator hardware44100
    let device = (opened fake automatic).Device
    let source, calls = counting 100 2
    same (Ok()) (device.Start source)
    let status, samples, silent = ask fake 1 16
    same 0 status
    same (Array.zeroCreate 16) samples
    same true silent
    same 0 (calls ())
