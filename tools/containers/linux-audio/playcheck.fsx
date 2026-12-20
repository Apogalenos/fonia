#r "/src/src/Fonia.Device.Linux/bin/Release/net10.0/Fonia.Primitives.dll"
#r "/src/src/Fonia.Device.Linux/bin/Release/net10.0/Fonia.Place.dll"
#r "/src/src/Fonia.Device.Linux/bin/Release/net10.0/Fonia.Output.dll"
#r "/src/src/Fonia.Device.Linux/bin/Release/net10.0/Fonia.Device.dll"
#r "/src/src/Fonia.Device.Linux/bin/Release/net10.0/Fonia.Device.Linux.dll"

open System
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Threading
open Fonia.Output
open Fonia.Device
open Fonia.Device.Linux

let outputFolder = Environment.GetEnvironmentVariable "FONIA_OUT"
let referencePath = "/src/tests/vectors/hashes/score-chord"
let repetitions = 4
let silentFrames = 24000

/// <summary>Reads the little-endian float32 samples of a file.</summary>
/// <param name="path">The file.</param>
/// <returns>The samples.</returns>
let samplesOf path =
    let bytes = File.ReadAllBytes path
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, index * 4))

/// <summary>The bits of a sample, so that two samples are compared as they are.</summary>
/// <param name="sample">The sample.</param>
/// <returns>Its bits.</returns>
let bitsOf sample = BitConverter.SingleToInt32Bits sample

/// <summary>The index of the first sample that is not positive zero.</summary>
/// <param name="samples">The samples.</param>
/// <returns>The index, or minus one.</returns>
let firstSound samples =
    samples |> Array.tryFindIndex (fun sample -> bitsOf sample <> 0) |> Option.defaultValue -1

/// <summary>What the callback thread's allocation counter read at the start of each call of the source, and on which thread.</summary>
type Tally =
    {
        /// The bytes the thread had allocated, at the start of each call.
        Allocated: int64[]
        /// The managed thread of each call.
        Threads: int[]
        /// The number of calls.
        Calls: int ref
    }

/// <summary>A source that gives the frames of an interleaved array, then nothing, tallies the allocation of the thread that calls it, and counts the frames it gave.</summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="stream">The interleaved samples.</param>
/// <returns>The source, the frames given so far and the tally.</returns>
let sourceOf channels stream =
    let position = ref 0

    let tally =
        {
            Allocated = Array.zeroCreate 100000
            Threads = Array.zeroCreate 100000
            Calls = ref 0
        }

    let source =
        { new IFrameSource with
            /// <summary>Copies the next frames of the array.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The whole frames copied.</returns>
            member _.Fill target =
                let call = tally.Calls.Value
                tally.Allocated[call % 100000] <- GC.GetAllocatedBytesForCurrentThread()
                tally.Threads[call % 100000] <- Environment.CurrentManagedThreadId
                tally.Calls.Value <- call + 1
                let samples = min target.Length (Array.length stream - position.Value) / channels * channels
                Span<float32>(stream, position.Value, samples).CopyTo target
                position.Value <- position.Value + samples
                samples / channels }

    source, (fun () -> position.Value / channels), tally

/// <summary>Prints what the tally says of the callback thread: how many calls, on how many threads, and the bytes allocated between calls after the first hundred.</summary>
/// <param name="label">The name for the report.</param>
/// <param name="tally">The tally.</param>
/// <returns>Unit.</returns>
let reportAllocation label tally =
    let calls = min tally.Calls.Value 100000
    let threads = tally.Threads |> Array.take calls |> Array.distinct
    let steady = Array.sub tally.Allocated 100 (calls - 101)
    let deltas = Array.pairwise steady |> Array.map (fun (before, after) -> after - before)
    printfn "[%s] source called %d times on managed thread(s) %A (the main thread is %d)" label tally.Calls.Value threads Environment.CurrentManagedThreadId
    printfn "[%s] bytes allocated on the callback thread between calls, after the first 100 calls: total %d, largest %d, calls with any %d of %d" label (Array.sum deltas) (Array.max deltas) (deltas |> Array.filter (fun d -> d <> 0L) |> Array.length) deltas.Length

/// <summary>Compares what was heard with the reference from the first sound of each, and prints how far they agree.</summary>
/// <param name="label">What was played through.</param>
/// <param name="reference">The interleaved samples played.</param>
/// <param name="heard">The interleaved samples the system received.</param>
/// <returns>Zero when every sample of the reference from its first sound on is in what was heard bit for bit, otherwise one.</returns>
let compare label reference heard =
    let wanted = firstSound reference
    let got = firstSound heard
    printfn "[%s] reference %d samples, heard %d samples, first sound at %d (reference) and %d (heard)" label (Array.length reference) (Array.length heard) wanted got

    match got >= 0 && (Array.length heard) - got >= (Array.length reference) - wanted with
    | false ->
        printfn "[%s] the reference from its first sound on does not fit in what was heard" label
        1
    | true ->
        let expected = Array.sub reference wanted (Array.length reference - wanted)
        let window = Array.sub heard got (Array.length expected)
        let differing = Array.zip expected window |> Array.filter (fun (e, h) -> bitsOf e <> bitsOf h)
        let largest = differing |> Array.fold (fun worst (e, h) -> max worst (abs (float e - float h))) 0.0
        let before = Array.sub heard 0 got
        let after = Array.sub heard (got + (Array.length expected)) (Array.length heard - got - (Array.length expected))
        let silent samples = samples |> Array.forall (fun sample -> bitsOf sample = 0)
        printfn "[%s] differing samples %d of %d, largest difference %g" label (Array.length differing) (Array.length expected) largest
        printfn "[%s] leading silence in the reference %d samples, in what was heard %d samples (%d fewer); all zero bits: %b" label wanted got (wanted - got) (silent before)
        printfn "[%s] after the reference: %d samples, all zero bits: %b" label (Array.length after) (silent after)

        match (Array.length differing) with
        | 0 ->
            printfn "[%s] EXACT: every sample from the first sound on equal bit for bit" label
            0
        | _ ->
            printfn "[%s] NOT EXACT" label
            1

/// <summary>The reference the check plays: silence, then the stored score repeated, in the channels of the grant.</summary>
/// <param name="score">The stored mono samples.</param>
/// <param name="channels">The channels of the grant.</param>
/// <returns>The interleaved samples.</returns>
let referenceOf score channels =
    let silence = silentFrames * channels

    Array.init (silence + repetitions * Array.length score * channels) (fun index ->
        match index < silence with
        | true -> 0.0f
        | false -> score[(index - silence) / channels % Array.length score])

/// <summary>Asks a playing device for its latency until the system has answered, and prints what it reports; the figures are asserted only to be positive and finite.</summary>
/// <param name="label">The name for the report.</param>
/// <param name="rate">The granted rate in hertz.</param>
/// <param name="required">Whether the system must report a latency for the check to pass.</param>
/// <param name="latency">Asks the device for its latency.</param>
/// <returns>Zero when what was reported is positive and finite, and was reported where it is required; otherwise one.</returns>
let reportLatency label rate required latency =
    let deadline = DateTime.UtcNow.AddSeconds 3.0
    let mutable answer = latency ()

    while answer = LatencyNotYetKnown && DateTime.UtcNow < deadline do
        Thread.Sleep 20
        answer <- latency ()

    match answer with
    | LatencyReported reported ->
        let figures = Latency.figures reported

        let sound =
            figures
            |> List.forall (fun figure ->
                match figure.Amount with
                | InFrames frames -> frames > 0
                | InSeconds seconds -> seconds > 0.0 && Double.IsFinite seconds)

        printfn "[%s] latency reported: %A; %d frames at %d Hz (%.2f ms); positive and finite: %b" label figures (Latency.frames rate reported) rate (1000.0 * float (Latency.frames rate reported) / float rate) sound
        (match sound with | true -> 0 | false -> 1)
    | other ->
        printfn "[%s] latency: %A (a report is required here: %b)" label other required
        (match required with | true -> 1 | false -> 0)

/// <summary>Plays a reference through a port until the source has given it all, stops the port, and reports what the callback thread did.</summary>
/// <param name="label">The name for the report.</param>
/// <param name="channels">The channels of the grant.</param>
/// <param name="rate">The granted rate in hertz.</param>
/// <param name="requiresLatency">Whether the system must report a latency.</param>
/// <param name="latency">Asks the device for its latency.</param>
/// <param name="start">Starts the device with a source.</param>
/// <param name="stop">Stops the device.</param>
/// <param name="state">Tells what the device is doing.</param>
/// <param name="reference">The interleaved samples to play.</param>
/// <returns>The tally of the source's calls and the code of the latency check.</returns>
let playThrough label channels rate requiresLatency latency start stop state reference =
    let source, framesGiven, tally = sourceOf channels reference
    let started = start source
    printfn "[%s] start: %A" label started
    let deadline = DateTime.UtcNow.AddSeconds 20.0

    while framesGiven () < (Array.length reference) / channels / 2 && DateTime.UtcNow < deadline do
        Thread.Sleep 10

    let latencyCode = reportLatency label rate requiresLatency latency

    while framesGiven () < (Array.length reference) / channels && DateTime.UtcNow < deadline do
        Thread.Sleep 10

    Thread.Sleep 500
    let stopped = stop ()
    let atStop = framesGiven ()
    Thread.Sleep 300
    printfn "[%s] stop: %A; frames given %d of %d; after stop returned the source gave %d more; state %A" label stopped atStop (Array.length reference / channels) (framesGiven () - atStop) (state ())
    tally, latencyCode

/// <summary>Plays the reference through the PulseAudio backend while recording the sink's monitor, and compares.</summary>
/// <param name="label">The name for the report.</param>
/// <returns>The exit code.</returns>
let playPulse label =
    let score = samplesOf (referencePath + ".samples")
    let expectedHash = (File.ReadAllText(referencePath + ".sha256")).Trim()
    let actualHash = Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(referencePath + ".samples"))).ToLowerInvariant()
    printfn "[%s] stored score hash %s, file hash %s" label expectedHash actualHash

    match Pulse.openDevice PulseSystem.calls (TargetMilliseconds 40) (Request.automatic 1UL) with
    | Error fault ->
        printfn "[%s] could not open: %A" label fault
        2
    | Ok device ->
        let granted = device.Port.Granted
        printfn "[%s] server %s %s protocol %d, sink %s %d Hz %d channels; granted %d Hz %d channels %A" label device.Report.ReportedServer.ServerName device.Report.ReportedServer.ServerVersion device.Report.ReportedServer.ProtocolVersion device.Report.ReportedSink.SinkName device.Report.ReportedSink.SinkRate device.Report.ReportedSink.SinkChannels granted.GrantedRate granted.GrantedChannels granted.GrantedEncoding
        let reference = referenceOf score granted.GrantedChannels
        let capture = Path.Combine(outputFolder, $"{label}-capture.raw")
        let info = ProcessStartInfo("parec", $"--raw -d {device.Report.ReportedSink.SinkName}.monitor --format=float32le --rate={granted.GrantedRate} --channels={granted.GrantedChannels} --latency-msec=20 {capture}")
        use recorder = Process.Start info
        let waiting = DateTime.UtcNow.AddSeconds 15.0

        while (not (File.Exists capture) || FileInfo(capture).Length < 9600L) && DateTime.UtcNow < waiting do
            Thread.Sleep 50

        printfn "[%s] the recorder delivers: %b" label (File.Exists capture && FileInfo(capture).Length >= 9600L)
        let tally, latencyCode = playThrough label granted.GrantedChannels granted.GrantedRate true device.Port.Latency device.Port.Start device.Port.Stop device.Port.State reference
        printfn "[%s] buffer granted %A; underruns %d; events %A" label (device.Buffer()) (device.Underruns()) (device.Events())
        device.Close() |> printfn "[%s] close: %A" label
        Thread.Sleep 1500
        recorder.Kill()
        recorder.WaitForExit()
        reportAllocation label tally
        max latencyCode (compare label reference (samplesOf capture))

/// <summary>Starts the PulseAudio backend on a source that throws at its third call, on libpulse's own thread, and reports whether the process lived and what the port said.</summary>
/// <param name="label">The name for the report.</param>
/// <returns>Zero when the process is alive, the device is Faulted with the exception's type and message, the event came once, the source was called three times and no more, and stop answers the fault; otherwise one.</returns>
let faultPulse label =
    match Pulse.openDevice PulseSystem.calls (TargetMilliseconds 40) (Request.automatic 1UL) with
    | Error fault ->
        printfn "[%s] could not open: %A" label fault
        2
    | Ok device ->
        let calls = ref 0

        let source =
            { new IFrameSource with
                /// <summary>Counts the call, gives silence twice and throws at the third.</summary>
                /// <param name="target">The span lent.</param>
                /// <returns>The frames given.</returns>
                member _.Fill target =
                    calls.Value <- calls.Value + 1

                    match calls.Value with
                    | 3 -> raise (InvalidOperationException "the source broke")
                    | _ ->
                        target.Clear()
                        target.Length / device.Port.Granted.GrantedChannels }

        printfn "[%s] start: %A" label (device.Port.Start source)
        let deadline = DateTime.UtcNow.AddSeconds 10.0

        while (match device.Port.State() with | Faulted _ -> false | _ -> true) && DateTime.UtcNow < deadline do
            Thread.Sleep 10

        Thread.Sleep 500
        let state = device.Port.State()
        let first = device.Port.TakeEvents()
        let second = device.Port.TakeEvents()
        let stopped = device.Port.Stop()
        printfn "[%s] SURVIVED: the process is alive; state %A; events %A then %A; source called %d times; stop %A" label state first second calls.Value stopped
        device.Close() |> printfn "[%s] close: %A" label
        let fault = "InvalidOperationException", "the source broke"

        match state = Faulted fault && first = [ CallbackFaulted fault ] && List.isEmpty second && calls.Value = 3 && stopped = Error(DeviceFaulted fault) with
        | true -> 0
        | false -> 1

/// <summary>Plays the reference through the ALSA backend into a device that writes what it is handed to a file, and compares.</summary>
/// <param name="label">The name for the report.</param>
/// <param name="name">The ALSA device.</param>
/// <param name="viaSelector">Whether to open through the selector that tries the PulseAudio client interface first.</param>
/// <returns>The exit code.</returns>
let playAlsa label name viaSelector =
    let score = samplesOf (referencePath + ".samples")
    let file = Path.Combine(outputFolder, "alsa.raw")
    File.Delete file

    let opened =
        match viaSelector with
        | true ->
            match Linux.openDevice PulseSystem.calls AlsaSystem.calls name 48000 (TargetMilliseconds 40) (Request.automatic 1UL) with
            | Ok backend ->
                printfn "[%s] the selector chose %s" label (match backend with | OnPulse _ -> "PulseAudio" | OnAlsa _ -> "ALSA")
                Ok(Linux.port backend, (fun () -> Linux.close backend |> ignore))
            | Error nothing -> Error $"%A{nothing}"
        | false ->
            match Alsa.openDevice AlsaSystem.calls name 48000 (TargetMilliseconds 40) (Request.automatic 1UL) with
            | Ok device -> Ok(device.AlsaPort, (fun () -> device.AlsaClose() |> ignore))
            | Error fault -> Error $"%A{fault}"

    match opened with
    | Error text ->
        printfn "[%s] could not open: %s" label text
        2
    | Ok(port, release) ->
        printfn "[%s] granted %A" label port.Granted
        let reference = referenceOf score port.Granted.GrantedChannels
        let tally, latencyCode = playThrough label port.Granted.GrantedChannels port.Granted.GrantedRate false port.Latency port.Start port.Stop port.State reference
        release ()
        reportAllocation label tally
        max latencyCode (compare label reference (samplesOf file))

/// <summary>Opens both interfaces for real where the libraries may be absent and prints what each says.</summary>
/// <returns>Zero.</returns>
let reportAbsence () =
    printfn "pulse: %A" (Pulse.openDevice PulseSystem.calls ServerDefault (Request.automatic 1UL) |> Result.map (fun _ -> ()))
    printfn "alsa: %A" (Alsa.openDevice AlsaSystem.calls "default" 48000 ServerDefault (Request.automatic 1UL) |> Result.map (fun _ -> ()))

    match Linux.openDevice PulseSystem.calls AlsaSystem.calls "default" 48000 ServerDefault (Request.automatic 1UL) with
    | Error nothing -> printfn "the port's fault: %A" (Linux.faultOf "default" nothing)
    | Ok _ -> printfn "the selector opened a device"

    0

match fsi.CommandLineArgs |> Array.skip 1 |> List.ofArray with
| [ "absent" ] -> exit (reportAbsence ())
| [ "pulse"; label ] -> exit (playPulse label)
| [ "fault"; label ] -> exit (faultPulse label)
| [ "alsa"; label; name ] -> exit (playAlsa label name false)
| [ "selector"; label; name ] -> exit (playAlsa label name true)
| other -> printfn "usage: playcheck.fsx (pulse <label> | alsa <label> <device> | selector <label> <device>); got %A" other
