module Fonia.Device.Linux.Tests.AlsaTests

open System
open System.Threading
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// Opens a device on a fake, or fails the test.
/// </summary>
/// <param name="script">What the fake answers.</param>
/// <returns>The fake and the device.</returns>
let alsaOpened script =
    let fake = makeAlsa script

    match Alsa.openDevice fake.AlsaCalls "plughw" 48000 (TargetMilliseconds 40) automatic with
    | Ok device -> fake, device
    | Error fault ->
        Assert.Fail $"%A{fault}"
        failwith "unreachable"

/// <summary>
/// Waits until a condition holds, up to five seconds.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Unit.</returns>
let until condition =
    SpinWait.SpinUntil((fun () -> condition ()), 5000) |> ignore

/// <summary>
/// The counting sequence of float32 samples a sequence source gives.
/// </summary>
/// <param name="count">How many samples.</param>
/// <returns>One, two, and so on up to the count.</returns>
let expectedSequence count = Array.init count (fun index -> float32 (index + 1))

/// <summary>
/// Opening probes the named device and grants 48000 hertz, two channels and float32.
/// </summary>
[<Fact>]
let ``opening probes the named device and grants 48000 hertz, two channels and float32`` () =
    let fake, device = alsaOpened alsaWorking
    let granted = device.AlsaPort.Granted

    same [ "probe:plughw" ] (fake.Log())
    same capabilities device.AlsaCapabilities
    same 48000 granted.GrantedRate
    same 2 granted.GrantedChannels
    same FloatingPoint32 granted.GrantedEncoding
    same Stopped (device.AlsaPort.State())

/// <summary>
/// A library that is absent or a device that is not there is the failure of the probe.
/// </summary>
/// <param name="kind">The value the case gives.</param>
[<Theory>]
[<InlineData("absent")>]
[<InlineData("nodevice")>]
let ``a library that is absent or a device that is not there is the failure of the probe`` kind =
    let failure =
        match kind with
        | "absent" -> { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaLibraryAbsent "libasound.so.2" }
        | _ -> alsaFailing ProbeDevice NoSuchFile

    let fake = makeAlsa { alsaWorking with ProbeAnswer = Error failure }

    same (Error(AlsaCouldNotOpen failure)) (Alsa.openDevice fake.AlsaCalls "default" 48000 ServerDefault automatic |> Result.map (fun _ -> ()))

/// <summary>
/// Starting opens the device with the grant's rate and channels and the sizes asked, and stopping drops and closes it.
/// </summary>
[<Fact>]
let ``starting opens the device with the grant's rate and channels and the sizes asked, and stopping drops and closes it`` () =
    let fake, device = alsaOpened alsaWorking
    let source, _ = sequenceSource 100

    same (Ok()) (device.AlsaPort.Start source)
    same Started (device.AlsaPort.State())
    same (Some(480, 1920)) (device.AlsaSizes())
    same (Ok()) (device.AlsaPort.Stop())
    same Stopped (device.AlsaPort.State())
    same [ "probe:plughw"; "open:plughw:48000/2/480/1920"; "drop"; "close" ] (fake.Log())

    same
        [ { PcmRate = 48000; PcmChannels = 2; PeriodAsked = Some 480; BufferAsked = Some 1920 } ]
        (fake.Asks())

/// <summary>
/// A device can be started again after it was stopped and a second start is already started.
/// </summary>
[<Fact>]
let ``a device can be started again after it was stopped and a second start is already started`` () =
    let fake, device = alsaOpened alsaWorking
    let source, _ = sequenceSource 100

    same (Ok()) (device.AlsaPort.Start source)
    same (Error AlreadyStarted) (device.AlsaPort.Start source)
    same (Ok()) (device.AlsaPort.Stop())
    same (Error NotStarted) (device.AlsaPort.Stop())
    same (Ok()) (device.AlsaPort.Start source)
    same 2 (fake.Asks() |> List.length)
    device.AlsaPort.Stop() |> ignore

/// <summary>
/// The device receives the source's samples in order across the periods and silence after them.
/// </summary>
[<Fact>]
let ``the device receives the source's samples in order across the periods and silence after them`` () =
    let fake, device = alsaOpened alsaWorking
    let source, calls = sequenceSource 3000
    device.AlsaPort.Start source |> ignore
    until (fun () -> (fake.Heard()).Length >= 4800)
    device.AlsaPort.Stop() |> ignore
    let heard = fake.Heard()

    same (expectedSequence 3000 |> Array.map bitsOf) (heard |> Array.take 3000 |> Array.map bitsOf)
    same true (heard |> Array.skip 3000 |> Array.forall (fun sample -> bitsOf sample = 0))
    same true (calls () >= 4)
    same true (device.AlsaUnderruns() >= 1L)

/// <summary>
/// A source that fills every period counts no underrun.
/// </summary>
[<Fact>]
let ``a source that fills every period counts no underrun`` () =
    let fake, device = alsaOpened alsaWorking
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> (fake.Heard()).Length >= 4800)
    device.AlsaPort.Stop() |> ignore

    same 0L (device.AlsaUnderruns())

/// <summary>
/// An underrun of the device is recovered, written again from the same place, and is an event.
/// </summary>
[<Fact>]
let ``an underrun of the device is recovered, written again from the same place, and is an event`` () =
    let fake, device = alsaOpened { alsaWorking with Steps = [ TakeAll; TakeAll; Fail -32; TakeAll ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> (fake.Heard()).Length >= 4800)
    device.AlsaPort.Stop() |> ignore
    let heard = fake.Heard()

    same (expectedSequence 4800 |> Array.map bitsOf) (heard |> Array.take 4800 |> Array.map bitsOf)
    same [ PcmRecovered BrokenPipe ] (device.AlsaEvents())
    same true (fake.Log() |> List.contains "recover:-32")

/// <summary>
/// An interrupted or not ready write is written again without a recovery.
/// </summary>
[<Fact>]
let ``an interrupted or not ready write is written again without a recovery`` () =
    let fake, device = alsaOpened { alsaWorking with Steps = [ Fail -4; Fail -11; TakeAll ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> (fake.Heard()).Length >= 1920)
    device.AlsaPort.Stop() |> ignore
    let heard = fake.Heard()

    same (expectedSequence 1920 |> Array.map bitsOf) (heard |> Array.take 1920 |> Array.map bitsOf)
    same [] (device.AlsaEvents())
    same false (fake.Log() |> List.exists (fun line -> line.StartsWith "recover"))

/// <summary>
/// A write that takes part of a period continues from where it stopped.
/// </summary>
[<Fact>]
let ``a write that takes part of a period continues from where it stopped`` () =
    let fake, device = alsaOpened { alsaWorking with Steps = [ TakeFrames 100; TakeFrames 1; TakeFrames 300 ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> (fake.Heard()).Length >= 4800)
    device.AlsaPort.Stop() |> ignore
    let heard = fake.Heard()

    same (expectedSequence 4800 |> Array.map bitsOf) (heard |> Array.take 4800 |> Array.map bitsOf)

/// <summary>
/// A device that is gone is an event, the device is gone, and stop releases it and answers device gone.
/// </summary>
[<Fact>]
let ``a device that is gone is an event, the device is gone, and stop releases it and answers device gone`` () =
    let fake, device = alsaOpened { alsaWorking with Steps = [ TakeAll; Fail -19 ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = Gone)

    same Gone (device.AlsaPort.State())
    same [ PcmLost NoSuchDevice ] (device.AlsaEvents())
    same (Error DeviceGone) (device.AlsaPort.Stop())
    same true (fake.Log() |> List.contains "close")
    same (Error DeviceGone) (device.AlsaPort.Start source)

/// <summary>
/// A recovery that fails is a device gone.
/// </summary>
[<Fact>]
let ``a recovery that fails is a device gone`` () =
    let fake, device = alsaOpened { alsaWorking with Steps = [ Fail -32 ]; RecoverAnswer = -5 }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = Gone)

    same Gone (device.AlsaPort.State())
    same [ PcmLost IoError ] (device.AlsaEvents())
    ignore fake

/// <summary>
/// A device that gave another rate is a refused format, released, and stays stopped.
/// </summary>
[<Fact>]
let ``a device that gave another rate is a refused format, released, and stays stopped`` () =
    let fake, device = alsaOpened { alsaWorking with GivenOverride = Some(44100, 2, 480, 1920) }
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.AlsaPort.Granted)) (device.AlsaPort.Start source)
    same Stopped (device.AlsaPort.State())
    same [ "probe:plughw"; "open:plughw:48000/2/480/1920"; "close" ] (fake.Log())

/// <summary>
/// A device that gave another channel count is a refused format.
/// </summary>
[<Fact>]
let ``a device that gave another channel count is a refused format`` () =
    let _, device = alsaOpened { alsaWorking with GivenOverride = Some(48000, 1, 480, 1920) }
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.AlsaPort.Granted)) (device.AlsaPort.Start source)

/// <summary>
/// A device that cannot be opened is device gone with the failure as an event.
/// </summary>
[<Fact>]
let ``a device that cannot be opened is device gone with the failure as an event`` () =
    let failure = alsaFailing OpenPcm DeviceBusy
    let _, device = alsaOpened { alsaWorking with OpenAnswer = Error failure }
    let source, _ = sequenceSource 100

    same (Error(SystemRefused { Call = "snd_pcm_open"; Code = -16 })) (device.AlsaPort.Start source)
    same Stopped (device.AlsaPort.State())
    same [ PcmStartRefused failure ] (device.AlsaEvents())

/// <summary>
/// A device that is invalid when opened is a refused format.
/// </summary>
[<Fact>]
let ``a device that is invalid when opened is a refused format`` () =
    let _, device = alsaOpened { alsaWorking with OpenAnswer = Error(alsaFailing OpenPcm InvalidArgument) }
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.AlsaPort.Granted)) (device.AlsaPort.Start source)
    same Stopped (device.AlsaPort.State())

/// <summary>
/// The source is not called after stop has returned.
/// </summary>
[<Fact>]
let ``the source is not called after stop has returned`` () =
    let _, device = alsaOpened alsaWorking
    let source, calls = sequenceSource Int32.MaxValue
    device.AlsaPort.Start source |> ignore
    until (fun () -> calls () > 20)
    same (Ok()) (device.AlsaPort.Stop())
    let atStop = calls ()
    Thread.Sleep 100

    same atStop (calls ())

/// <summary>
/// A failure to close at stop is an event and the device is gone.
/// </summary>
[<Fact>]
let ``a failure to close at stop is an event and the device is gone`` () =
    let failure = alsaFailing ClosePcm PcmBadState
    let _, device = alsaOpened { alsaWorking with CloseAnswer = Error failure }
    let source, _ = sequenceSource 100
    device.AlsaPort.Start source |> ignore

    same (Error(SystemRefused { Call = "snd_pcm_close"; Code = -77 })) (device.AlsaPort.Stop())
    same Gone (device.AlsaPort.State())
    same [ PcmStopRefused failure ] (device.AlsaEvents())

/// <summary>
/// Closing stops what plays, and a second close is nothing to do.
/// </summary>
[<Fact>]
let ``closing stops what plays, and a second close is nothing to do`` () =
    let fake, device = alsaOpened alsaWorking
    let source, _ = sequenceSource 100
    device.AlsaPort.Start source |> ignore

    same (Ok()) (device.AlsaClose())
    same (Ok()) (device.AlsaClose())
    same 1 (fake.Log() |> List.filter (fun line -> line = "close") |> List.length)
    same Gone (device.AlsaPort.State())
