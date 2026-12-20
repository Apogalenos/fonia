module Fonia.Device.Android.Tests.MappingTests

open System
open Xunit
open FsCheck.Xunit
open Fonia.Device
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// A status goes back to the code it was read from, for every code the table names and every other one.
/// </summary>
/// <param name="code">A result code.</param>
/// <returns>Whether the round trip gives the code.</returns>
[<Property>]
let ``a status keeps the code it was read from`` code = Status.code (Status.ofCode code) = code

/// <summary>
/// The codes of the header are given by name and by number.
/// </summary>
[<Fact>]
let ``the codes of the header read and write as the table says`` () =
    same -899 (Status.code Disconnected)
    same -889 (Status.code Unavailable)
    same -883 (Status.code InvalidFormat)
    same -881 (Status.code NoService)
    same Disconnected (Status.ofCode -899)

/// <summary>
/// A refusal of a call keeps the name of the library's function and its code; a lost stream or service is the device gone; an absent library is absent with its name; a refused format is the format refused with the grant.
/// </summary>
[<Fact>]
let ``a refused call is told with its function's name and its code`` () =
    let granted = Offer.grant automatic emulator FloatingPoint32
    let failed call outcome = AaudioDevice.faultOf granted { FailedCall = call; Outcome = outcome }

    same (SystemRefused { Call = "AAudioStream_requestStart"; Code = -889 }) (failed StartStream (Returned Unavailable))
    same (SystemRefused { Call = "AAudioStream_requestStop"; Code = -896 }) (failed StopStream (Returned Internal))
    same (SystemRefused { Call = "AAudioStream_close"; Code = -12345 }) (failed CloseStream (Returned(Unlisted -12345)))
    same (SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = -887 }) (failed OpenStream (Returned NoMemory))
    same DeviceGone (failed StartStream (Returned Disconnected))
    same DeviceGone (failed StartStream (Returned NoService))
    same (SystemAbsent "libaaudio.so") (failed OpenStream (LibraryAbsent "libaaudio.so"))
    same (FormatRefused granted) (failed StartStream (Returned InvalidRate))

/// <summary>
/// A refusal on the AudioTrack route keeps the name of the class's member that was called, not a function of AAudio's library.
/// </summary>
[<Fact>]
let ``a refused call of the AudioTrack route is told with the name of the member called and its code`` () =
    let granted = Offer.grant automatic emulator FloatingPoint32
    let failed call outcome = AaudioDevice.faultOf granted { FailedCall = call; Outcome = outcome }

    same (SystemRefused { Call = "AudioTrack.play"; Code = -895 }) (failed PlayTrack (Returned InvalidState))
    same (SystemRefused { Call = "AudioTrack.pause"; Code = -892 }) (failed PauseTrack (Returned InvalidHandle))
    same (SystemRefused { Call = "AudioTrack.release"; Code = -892 }) (failed ReleaseTrack (Returned InvalidHandle))
    same (SystemRefused { Call = "AudioTrack.Builder.build"; Code = -887 }) (failed BuildTrack (Returned NoMemory))
    same (SystemRefused { Call = "AudioTrack.getMinBufferSize"; Code = -889 }) (failed MinimumBuffer (Returned Unavailable))

/// <summary>
/// A stream that could not be opened is told as the port tells it: a format the system or the library refuses with the pure grant over the offer the caller names, the rest as a call's fault.
/// </summary>
[<Fact>]
let ``a stream that could not be opened is told as the port tells it`` () =
    let offered = Offer.destination emulator FloatingPoint32
    let request = { automatic with AskedRate = RateOf 44100 }
    let expected = FormatRefused(Request.grant request offered)
    let failed outcome = SystemFailed { FailedCall = OpenStream; Outcome = outcome }

    same expected (AaudioDevice.faultOfOpening offered request (failed (Returned InvalidRate)))
    same expected (AaudioDevice.faultOfOpening offered request (EncodingNotUsable { emulator with StreamEncoding = None }))
    same (SystemAbsent "libaaudio.so") (AaudioDevice.faultOfOpening offered request (failed (LibraryAbsent "libaaudio.so")))
    same (SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = -888 }) (AaudioDevice.faultOfOpening offered request (failed (Returned NoFreeHandles)))
    same DeviceGone (AaudioDevice.faultOfOpening offered request (failed (Returned NoService)))

/// <summary>
/// When neither route can open a stream the fault is one absence naming both, or the first route that was present and refused.
/// </summary>
[<Fact>]
let ``the fault of two routes that could not open is one absence or the first refusal`` () =
    let offered = Offer.destination emulator FloatingPoint32
    let failed outcome = SystemFailed { FailedCall = OpenStream; Outcome = outcome }
    let told aaudio track = Selection.faultOf offered automatic { AaudioFault = failed aaudio; TrackFault = failed track }

    same (SystemAbsent "libaaudio.so; AudioTrack") (told (LibraryAbsent "libaaudio.so") (LibraryAbsent "AudioTrack"))
    same (SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = -889 }) (told (Returned Unavailable) (LibraryAbsent "AudioTrack"))
    same (SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = -887 }) (told (LibraryAbsent "libaaudio.so") (Returned NoMemory))
    same (SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = -889 }) (told (Returned Unavailable) (Returned NoMemory))

/// <summary>
/// The figures of the latency in frames, in the order they were made, and their whole at the stream's rate.
/// </summary>
/// <param name="answer">The latency answer.</param>
/// <returns>The figures and the whole, or nothing when none is reported.</returns>
let private figuresOf answer =
    match answer with
    | LatencyReported latency -> Some(Latency.figures latency, Latency.frames 48000 latency)
    | LatencyNotReported
    | LatencyNotYetKnown -> None

/// <summary>
/// An open stream reports the buffer in use and the frames the device takes at a time, in frames, before it is started and while it runs.
/// </summary>
[<Fact>]
let ``an open stream reports its buffer and its burst in frames`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16; BufferSize = 48 } 100000
    let stream = opened fake automatic
    let expected = Some([ { Covers = Covers.Buffer; Amount = InFrames 48 }; { Covers = Device; Amount = InFrames 16 } ], 64)
    same expected (figuresOf (stream.Device.Latency()))
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    same expected (figuresOf (stream.Device.Latency()))
    same (Ok()) (stream.Device.Stop())
    same [] (stream.Close())
    same None (figuresOf (stream.Device.Latency()))

/// <summary>
/// A buffer the tuning has grown is the buffer the latency reports.
/// </summary>
[<Fact>]
let ``a buffer that has grown is the one the latency reports`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16; BufferSize = 32; BufferCapacity = 128 } 100000
    let calls = { fake.Calls with UnderrunCount = fun _ -> if fake.Writes() > 2 then 1 else 0 }

    let stream =
        match AaudioDevice.openWith calls automatic with
        | Ok stream -> stream
        | Error fault -> failwith $"opening failed: %A{fault}"

    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> stream.TakeEvents() |> List.exists (fun event -> event = BufferGrown 48)))
    same (Some([ { Covers = Covers.Buffer; Amount = InFrames 48 }; { Covers = Device; Amount = InFrames 16 } ], 64)) (figuresOf (stream.Device.Latency()))
    same (Ok()) (stream.Device.Stop())

/// <summary>
/// A source that throws is a faulted device: the state and the answers of start and stop carry the type and the message, the port's event once.
/// </summary>
[<Fact>]
let ``a source that throws makes the device faulted with its type and message`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16 } 1000
    let stream = opened fake automatic

    let breaking =
        { new IFrameSource with
            /// <summary>Breaks the contract of the port.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Never.</returns>
            member _.Fill _ = raise (InvalidOperationException "the source broke") }

    let fault = "InvalidOperationException", "the source broke"
    same (Ok()) (stream.Device.Start breaking)
    Assert.True(eventually (fun () -> stream.Device.State() = Faulted fault))
    same [ CallbackFaulted fault ] (stream.Device.TakeEvents())
    same [] (stream.Device.TakeEvents())
    same (Error(DeviceFaulted fault)) (stream.Device.Stop())
    same (Error(DeviceFaulted fault)) (stream.Device.Start breaking)
    same [] (stream.Close())

/// <summary>
/// A start the system refuses as a disconnect makes the device gone and says so once; any other refusal keeps the call and its code and leaves the device stopped.
/// </summary>
[<Fact>]
let ``a start the system refuses is gone for a disconnect and a refusal otherwise`` () =
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    let lost = opened (make emulator [ "start", Returned Disconnected ] (fun _ frames -> frames) 100) automatic
    same (Error DeviceGone) (lost.Device.Start source)
    same Gone (lost.Device.State())
    same [ DeviceRemoved ] (lost.Device.TakeEvents())
    let refused = opened (make emulator [ "start", Returned Unavailable ] (fun _ frames -> frames) 100) automatic
    same (Error(SystemRefused { Call = "AAudioStream_requestStart"; Code = -889 })) (refused.Device.Start source)
    same Stopped (refused.Device.State())
    same [] (refused.Device.TakeEvents())
