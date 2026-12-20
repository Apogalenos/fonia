module Fonia.Device.Windows.Tests.KitTests

open System
open System.IO
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem
open Fonia.WindowsKit

/// <summary>
/// Windows 11 reports version 10 and starts at build 22000; the builds either side of it are told apart, and another major version is named by its number.
/// </summary>
[<Fact>]
let ``a windows is named by its major version and build`` () =
    same "Windows 11" (Facts.windowsName 10 22631)
    same "Windows 11" (Facts.windowsName 10 22000)
    same "Windows 10" (Facts.windowsName 10 21999)
    same "Windows 10" (Facts.windowsName 10 19045)
    same "a Windows of version 6" (Facts.windowsName 6 7601)

/// <summary>
/// The facts of a machine whose endpoint was read say the channels, the rate and the period in milliseconds, worked out by hand from the reading.
/// </summary>
[<Fact>]
let ``the facts of a machine say the device's format and period`` () =
    let lines = Facts.lines "Microsoft Windows 10.0.22631" "Arm64" ".NET 10.0.0" true 10 22631 (Ok builtIn)
    same "computer: Microsoft Windows 10.0.22631" lines[0]
    same "Windows: Windows 11, build 22631" lines[1]
    same "this program: Arm64, .NET 10.0.0" lines[2]
    same "default output device: {0.0.0.00000000}.{aaaa0001-0000-0000-0000-000000000001}" lines[3]
    same "default format: 2 channels at 48000 Hz, 32 bit container, 32 valid bits, IeeeFloat" lines[4]
    same "default period: 10.00 ms, minimum 3.00 ms" lines[5]
    same 6 (List.length lines)

/// <summary>
/// A machine that is not Windows is said so, and a missing library or any other refusal of the read is one line that names it.
/// </summary>
[<Fact>]
let ``the facts say why the device could not be read for every outcome`` () =
    let absent = Error { FailedCall = ReadEndpoint; Outcome = LibraryAbsent }
    let refused = Error { FailedCall = ReadEndpoint; Outcome = Returned DeviceInvalidated }
    same [ "default output device: not read, the library ole32.dll is not on this computer (library absent)" ] (Facts.endpointLines absent)

    for outcome in [ Returned DeviceInvalidated; Win32Error 5 ] do
        let lines = Facts.endpointLines (Error { FailedCall = ReadEndpoint; Outcome = outcome })
        same 1 (List.length lines)
        Assert.Contains("IMMDeviceEnumerator::GetDefaultAudioEndpoint", lines[0])

    same 1 (List.length (Facts.endpointLines refused))
    let elsewhere = Facts.lines "macOS" "X64" ".NET" false 26 2 absent
    same "Windows: this computer is not running Windows" elsewhere[1]

/// <summary>
/// Each ending has its exit code and one line that names the file to send back, except a command that was not understood, which says its usage.
/// </summary>
[<Fact>]
let ``every ending has an exit code and one plain line`` () =
    let endings =
        [ Finished, 0
          Differed, 1
          Stopped "x", 1
          Absent "ole32.dll", 2
          Unwritable("a.txt", "denied"), 3
          Misused "usage", 64
          Crashed "boom", 70 ]

    for ending, code in endings do
        same code (Ending.exitCode ending)
        let line = Ending.plainLine "probe-output.txt" ending
        Assert.DoesNotContain('\n', line)

        match ending with
        | Misused _ -> same "usage" line
        | Finished
        | Differed
        | Stopped _
        | Absent _
        | Unwritable _
        | Crashed _ -> ()

    Assert.Contains("went well", Ending.plainLine "play-output.txt" Finished)
    Assert.Contains("play-output.txt", Ending.plainLine "play-output.txt" Finished)
    Assert.Contains("probe-output.txt", Ending.plainLine "probe-output.txt" (Stopped "x"))
    Assert.Contains("probe-output.txt", Ending.plainLine "probe-output.txt" (Absent "ole32.dll"))

/// <summary>
/// The command line is the mode and optionally a file; anything else is the usage text.
/// </summary>
[<Fact>]
let ``the command line is a mode and an optional file`` () =
    same (Ok { Kit.Mode = Kit.ProbeOnly; Kit.File = "probe-output.txt" }) (Kit.parse [| "probe" |])
    same (Ok { Kit.Mode = Kit.PlayAndCapture; Kit.File = "play-output.txt" }) (Kit.parse [| "play" |])
    same (Ok { Kit.Mode = Kit.ProbeOnly; Kit.File = "x.txt" }) (Kit.parse [| "probe"; "x.txt" |])
    same (Ok { Kit.Mode = Kit.PlayAndCapture; Kit.File = "y.txt" }) (Kit.parse [| "play"; "y.txt" |])

    for arguments in [ [||]; [| "dance" |]; [| "probe"; "a"; "b" |]; [| "" |]; [| "PLAY" |] ] do
        same (Error Kit.usage) (Kit.parse arguments)

/// <summary>
/// A path in a folder that does not exist is a typed ending with the path and a reason, with no exception, and the line says where the file could not be written.
/// </summary>
[<Fact>]
let ``a file that cannot be written is an ending, not an exception`` () =
    let said = ref []
    let missing = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"), "out.txt")
    let code = Kit.main [| "probe"; missing |] (fun line -> said.Value <- line :: said.Value)
    same 3 code
    same 1 (List.length said.Value)
    Assert.Contains(missing, said.Value[0])

/// <summary>
/// A command that is not understood says the usage and exits with 64 without making any file.
/// </summary>
[<Fact>]
let ``a command that is not understood says the usage`` () =
    let said = ref []
    same 64 (Kit.main [| "dance" |] (fun line -> said.Value <- line :: said.Value))
    same [ Kit.usage ] said.Value

/// <summary>
/// On a machine that is not Windows the program, in either mode, answers that the library is absent as a value: exit 2, the report file says so, and one plain line names the file; on Windows the probe runs for real and plays nothing.
/// </summary>
[<Fact>]
let ``on every path a missing library is an answer and never an exception`` () =
    for mode in [ "probe"; "play" ] do
        let file = Path.Combine(Path.GetTempPath(), $"fonia-kit-{Guid.NewGuid():N}-{mode}.txt")
        let said = ref []

        match OperatingSystem.IsWindows(), mode with
        | true, "play" -> ()
        | true, _ ->
            let code = Kit.main [| mode; file |] (fun line -> said.Value <- line :: said.Value)
            Assert.True(code = 0 || code = 1)
        | false, _ ->
            let code = Kit.main [| mode; file |] (fun line -> said.Value <- line :: said.Value)
            same 2 code
            let report = File.ReadAllText file
            Assert.Contains("(library absent)", report)
            Assert.Contains("ole32.dll", report)
            Assert.Contains("NOTHING WAS TRIED", report)
            same 1 (List.length said.Value)
            Assert.Contains(file, said.Value[0])

        File.Delete file

/// <summary>
/// The bytes of float32 samples read back are the samples, to the bit.
/// </summary>
[<Fact>]
let ``samples are read back from their bytes`` () =
    let bytes = [ 1.0f; -2.5f; 0.0f ] |> List.toArray |> Array.collect BitConverter.GetBytes
    same [| 1.0f; -2.5f; 0.0f |] (Playing.samplesOf bytes)
    same [||] (Playing.samplesOf [||])
    same [| 1.0f |] (Playing.samplesOf (Array.append (BitConverter.GetBytes 1.0f) [| 7uy; 7uy |]))

/// <summary>
/// The first difference is found by the bits: equal arrays have none, a changed sample is found at its index, and the zeros of different signs differ.
/// </summary>
[<Fact>]
let ``the first difference is found by the bits`` () =
    same None (Playing.firstDifference [||] [||])
    same None (Playing.firstDifference [| 1.0f; 2.0f |] [| 1.0f; 2.0f |])
    same (Some 1) (Playing.firstDifference [| 1.0f; 2.0f; 3.0f |] [| 1.0f; 2.5f; 3.0f |])
    same (Some 0) (Playing.firstDifference [| 0.0f |] [| -0.0f |])
    same None (Playing.firstDifference [| 1.0f; 2.0f; 3.0f |] [| 1.0f; 2.0f |])
    same (Some 1) (Playing.firstDifference [| 1.0f; 2.0f; 3.0f |] [| 1.0f; 5.0f |])
    same None (Playing.firstDifference [| 1.0f |] [||])

/// <summary>
/// The played length is three quarters of a second at any rate.
/// </summary>
[<Fact>]
let ``the length played is three quarters of a second`` () =
    same 36000 (Playing.lengthSamples 48000)
    same 33075 (Playing.lengthSamples 44100)
    same 0 (Playing.lengthSamples 0)

/// <summary>
/// A source of one channel spread over a buffer of two: each sample is scaled by the gain and copied to both channels, the frames the inner source did not give are zero, and the whole buffer counts as given.
/// </summary>
[<Fact>]
let ``a mono source is spread to every channel with its gain and the rest is silence`` () =
    let inner =
        { new IFrameSource with
            /// <summary>Gives 1, 2 and 3 and no more.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                target[0] <- 1.0f
                target[1] <- 2.0f
                target[2] <- 3.0f
                3 }

    let fills = { Playing.Ticks = Array.zeroCreate 4; Playing.Allocated = Array.zeroCreate 4; Playing.Count = [| 0 |] }
    let spread = Playing.spreadOver 2 0.5f fills { Playing.Source = inner }
    let target = Array.create 10 9.0f
    same 5 (spread.Fill(Span<float32>(target)))
    same [| 0.5f; 0.5f; 1.0f; 1.0f; 1.5f; 1.5f; 0.0f; 0.0f; 0.0f; 0.0f |] target
    same 1 fills.Count[0]

/// <summary>
/// The device the player is started on has one channel whatever the endpoint has, and the rest of what it says is the endpoint's.
/// </summary>
[<Fact>]
let ``the device over a wide device has one channel`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let fills = { Playing.Ticks = Array.zeroCreate 4; Playing.Allocated = Array.zeroCreate 4; Playing.Count = [| 0 |] }
    let narrow = Playing.monoOver 2 0.1f fills { Playing.Device = device.Device }
    same 1 narrow.Granted.GrantedChannels
    same 2 device.Device.Granted.GrantedChannels
    same device.Device.Granted.GrantedRate narrow.Granted.GrantedRate
    same (Ok()) (device.Close() |> List.isEmpty |> fun closed -> if closed then Ok() else Error())
    fake.Free()

/// <summary>
/// The text of a status code is its decimal, its hexadecimal and its name, and plain success has the name S_OK.
/// </summary>
[<Fact>]
let ``a code is described in decimal, hexadecimal and by name`` () =
    same "code 0 (0x00000000) S_OK" (Probe.describe 0)
    Assert.StartsWith("code -2004287484 (0x88890004) ", Probe.describe (int 0x88890004u))

/// <summary>
/// Native memory the probe lends is zeroed, holds the bytes written, and is freed after the work.
/// </summary>
[<Fact>]
let ``the native cells are zeroed and carry the bytes written`` () =
    same [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |] (Probe.withCells 8 (fun memory -> Array.init 8 (fun index -> Marshal.ReadByte(memory, index))))
    same [| 1uy; 2uy; 3uy |] (Probe.withBytes [| 1uy; 2uy; 3uy |] (fun memory -> Array.init 3 (fun index -> Marshal.ReadByte(memory, index))))

/// <summary>
/// A mix format written out in native memory is read back by the probe as the same fields, and a damaged one stops the probe with a typed text.
/// </summary>
[<Fact>]
let ``the probe reads a mix format from native memory`` () =
    let bytes = MixFormat.toBytes stereoMix

    match Probe.withBytes bytes (Probe.readFormat "mix format") with
    | Ok format -> same stereoMix format
    | Error text -> Assert.Fail text

    let damaged = Array.copy bytes
    damaged[16] <- 0uy

    match Probe.withBytes damaged (Probe.readFormat "mix format") with
    | Ok format -> Assert.Fail $"a damaged format was read: %A{format}"
    | Error text -> Assert.StartsWith("STOP: ", text)

/// <summary>
/// Over the fake of the system the play-and-capture function plays the reference score, and the bytes it tapped at the seam equal the offline render bit for bit, at a peak that does not pass 0.09 of full scale.
/// </summary>
/// <remarks>The ring holds more than the whole score and is filled before the device starts, so the source can never starve whatever the machine's load: with the real ring of 8192 frames and a fake that takes a buffer every millisecond, or even every 15 or 40, the render thread did not keep up on a machine at a load average of 18, the ring starved and the tap differed from the render by the silence the ring gave.</remarks>
[<Fact>]
let ``the tap equals the offline render over the fake and the peak is quiet`` () =
    let fake = make [] 480 builtIn
    let finished = ref false

    let ticker =
        Thread(
            (fun () ->
                while not (Volatile.Read(&finished.contents)) do
                    fake.Tick()
                    Thread.Sleep 1),
            IsBackground = true
        )

    ticker.Start()
    let result = Playing.playOver fake.Calls { Playing.PatienceMilliseconds = 60000; Playing.RingFrames = 65536 } automatic
    Volatile.Write(&finished.contents, true)
    ticker.Join()

    match result with
    | Error text -> Assert.Fail text
    | Ok(lines, wentWell) ->
        Assert.True(wentWell, String.Join("\n", lines))
        Assert.StartsWith("TAP EQUALS THE RENDER: 72000 samples (36000 frames, 2 channels) bit for bit", List.last lines)

    let peak = fake.Given() |> List.collect (fun given -> List.ofArray given.Samples) |> List.fold (fun most sample -> max most (abs sample)) 0.0f
    Assert.InRange(peak, 0.01f, 0.09f)
    fake.Free()

/// <summary>
/// When the system's read fails the play-and-capture function answers a text and plays nothing.
/// </summary>
[<Fact>]
let ``play and capture says why when the endpoint cannot be read`` () =
    let fake = make [ "Read", LibraryAbsent ] 480 builtIn

    match Playing.playOver fake.Calls { Playing.PatienceMilliseconds = 60000; Playing.RingFrames = 65536 } automatic with
    | Ok _ -> Assert.Fail "nothing could have been played"
    | Error text -> Assert.StartsWith("the endpoint could not be read", text)

    same [ "Read!" ] (fake.Log())
    fake.Free()

/// <summary>
/// A scripted person at a console: the lines said, the answers to each wait for Enter in order (false once the console is closed), and a folder.
/// </summary>
/// <param name="folder">The folder of the program.</param>
/// <param name="answers">The answers to the waits, in order.</param>
/// <returns>The terminal and the lines it was told, newest first.</returns>
let private scripted folder answers =
    let said = ref []
    let waiting = ref answers

    let pause () =
        match waiting.Value with
        | next :: rest ->
            waiting.Value <- rest
            next
        | [] -> false

    { Kit.Say = fun line -> said.Value <- line :: said.Value
      Kit.Pause = pause
      Kit.Folder = folder },
    said

/// <summary>
/// A fresh folder.
/// </summary>
/// <returns>Its path.</returns>
let private freshFolder () =
    let folder = Path.Combine(Path.GetTempPath(), $"fonia-guided-{Guid.NewGuid():N}")
    Directory.CreateDirectory(path = folder) |> ignore
    folder

/// <summary>
/// With no argument the whole run is chosen, with any argument the command as before.
/// </summary>
[<Fact>]
let ``no argument means the whole guided run and an argument means the command`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder [ false; false ]
    let ran = ref []

    let run { Kit.Mode = mode } =
        ran.Value <- mode :: ran.Value
        Finished

    same 0 (Kit.start [||] terminal run)
    same [ Kit.ProbeOnly ] ran.Value
    said.Value <- []
    same 64 (Kit.start [| "dance" |] terminal run)
    same [ Kit.usage ] said.Value
    same [ Kit.ProbeOnly ] ran.Value
    Directory.Delete(folder, true)

/// <summary>
/// Both files are written beside the program and not in the current directory; the tune is offered with the words the program was asked to show; every part has its plain line; the window waits for Enter at the end, so the person has the time to read.
/// </summary>
[<Fact>]
let ``a good run writes both files beside the program and waits for Enter at the end`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder [ true; true ]
    let files = ref []

    let run { Kit.File = file } =
        files.Value <- file :: files.Value
        Finished

    same 0 (Kit.guided terminal run)
    same [ Path.Combine(folder, "play-output.txt"); Path.Combine(folder, "probe-output.txt") ] files.Value
    let lines = List.rev said.Value
    Assert.Contains("Press Enter to play a short quiet tune (under one second), or close this window to skip", lines)
    same "Press Enter to close" (List.last lines)
    Assert.Equal(2, lines |> List.filter (fun line -> line.StartsWith "Part 1," || line.StartsWith "Part 2,") |> List.length)
    Assert.Contains(lines, fun line -> line.StartsWith "Part 1," && line.Contains "probe-output.txt" && line.Contains "went well")
    Assert.Contains(lines, fun line -> line.StartsWith "Part 2," && line.Contains "play-output.txt" && line.Contains "went well")
    Directory.Delete(folder, true)

/// <summary>
/// Closing the window at the question skips the tune and the run says so; a console already closed never plays.
/// </summary>
[<Fact>]
let ``a closed console skips the tune and says so`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder []
    let ran = ref 0

    let run _ =
        ran.Value <- ran.Value + 1
        Finished

    same 0 (Kit.guided terminal run)
    same 1 ran.Value
    Assert.Contains(said.Value, fun line -> line.StartsWith "Part 2," && line.Contains "skipped")
    Directory.Delete(folder, true)

/// <summary>
/// A computer with no sound system gets no offer of a tune, a plain line that says so, and still waits for Enter.
/// </summary>
[<Fact>]
let ``an absent sound system is said plainly and the window still waits`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder [ true ]
    let code = Kit.guided terminal (fun _ -> Absent "ole32.dll")
    same 2 code
    let lines = List.rev said.Value
    Assert.DoesNotContain("Press Enter to play a short quiet tune (under one second), or close this window to skip", lines)
    Assert.Contains(lines, fun line -> line.Contains "no Windows sound system")
    same "Press Enter to close" (List.last lines)
    Directory.Delete(folder, true)

/// <summary>
/// A folder that cannot be written to is said in the first part, no tune is offered, and the window waits.
/// </summary>
[<Fact>]
let ``an unwritable folder is an ending and the window waits`` () =
    let missing = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"))
    let terminal, said = scripted missing [ true ]
    let code = Kit.guided terminal Kit.reporting
    same 3 code
    let lines = List.rev said.Value
    Assert.Contains(lines, fun line -> line.Contains "could not be written")
    Assert.False(Directory.Exists missing)
    same "Press Enter to close" (List.last lines)

/// <summary>
/// An exception nobody named never closes the window: the text is on the screen and at the end of the file, and the plain line says so.
/// </summary>
[<Fact>]
let ``an unexpected failure is reported on the screen and in the file and the window waits`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder [ true ]

    let run { Kit.File = file } =
        File.WriteAllText(file, "partial report")
        raise (InvalidOperationException "surprise")

    let code = Kit.guided terminal run
    same 70 code
    let written = File.ReadAllText(Path.Combine(folder, "probe-output.txt"))
    Assert.StartsWith("partial report", written)
    Assert.Contains("InvalidOperationException: surprise", written)
    let lines = List.rev said.Value
    Assert.Contains(lines, fun line -> line.Contains "InvalidOperationException: surprise")
    Assert.Contains(lines, fun line -> line.StartsWith "Part 1," && line.Contains "did not expect")
    same "Press Enter to close" (List.last lines)
    Directory.Delete(folder, true)

/// <summary>
/// The whole program here with no argument: on this machine the real calls answer that the library is absent (on Windows the probe really runs), the file is beside the folder given, and the wait for Enter comes last.
/// </summary>
[<Fact>]
let ``the guided run over the real calls writes its file in the given folder`` () =
    let folder = freshFolder ()
    let terminal, said = scripted folder [ true; true ]
    let code = Kit.start [||] terminal Kit.reporting
    let report = File.ReadAllText(Path.Combine(folder, "probe-output.txt"))

    match OperatingSystem.IsWindows() with
    | true -> Assert.True(code = 0 || code = 1)
    | false ->
        same 2 code
        Assert.Contains("(library absent)", report)
        Assert.Contains(said.Value, fun line -> line.Contains "no Windows sound system")

    same "Press Enter to close" (List.head said.Value)
    Directory.Delete(folder, true)
