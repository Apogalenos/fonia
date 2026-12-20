namespace Fonia.AndroidProbe

open System
open System.Diagnostics
open System.Runtime.InteropServices
open System.Threading
open Android.Media
open Android.Util
open Microsoft.FSharp.NativeInterop
open Fonia.AndroidProbe.Native

/// <summary>
/// What the probe asks of a stream, as numbers of the NDK's header; zero is the system's choice.
/// </summary>
type Asked =
    {
        /// The sample rate, or zero.
        AskRate: int
        /// The channel count, or zero.
        AskChannels: int
        /// The sample format (1 integer 16, 2 float, 3 integer 24 packed, 4 integer 32), or zero.
        AskFormat: int
        /// The performance mode (10 none, 11 power saving, 12 low latency).
        AskPerformance: int
        /// The sharing mode (0 exclusive, 1 shared).
        AskSharing: int
        /// The data callback's function pointer, or zero for a stream written to by the caller.
        AskData: nativeint
        /// The error callback's function pointer, or zero.
        AskError: nativeint
        /// The buffer capacity in frames, or zero.
        AskCapacity: int
        /// The frames of each data callback, or zero.
        AskPerCallback: int
    }

module Probe =

    let tag = "FoniaProbe"

    /// <summary>
    /// Writes one line to the system log under the probe's tag.
    /// </summary>
    /// <param name="format">The format of the line.</param>
    let say format = Printf.kprintf (fun line -> Log.Info(tag, line) |> ignore) format

    let unspecified =
        {
            AskRate = 0
            AskChannels = 0
            AskFormat = 0
            AskPerformance = 12
            AskSharing = 1
            AskData = 0n
            AskError = 0n
            AskCapacity = 0
            AskPerCallback = 0
        }

    /// <summary>
    /// The text the library gives for a result code.
    /// </summary>
    /// <param name="code">The result.</param>
    /// <returns>The text.</returns>
    let resultText code =
        Marshal.PtrToStringUTF8(AAudio_convertResultToText code)

    /// <summary>
    /// The name of a sample format code.
    /// </summary>
    /// <param name="code">The code.</param>
    /// <returns>The name.</returns>
    let formatName code =
        match code with
        | 0 -> "unspecified"
        | 1 -> "pcm-i16"
        | 2 -> "pcm-float"
        | 3 -> "pcm-i24-packed"
        | 4 -> "pcm-i32"
        | other -> $"code-{other}"

    /// <summary>
    /// The size in bytes of one sample of a format code.
    /// </summary>
    /// <param name="code">The code.</param>
    /// <returns>The bytes, four for an unknown code.</returns>
    let sampleBytes code =
        match code with
        | 1 -> 2
        | 3 -> 3
        | _ -> 4

    /// <summary>
    /// The name of a performance mode code.
    /// </summary>
    /// <param name="code">The code.</param>
    /// <returns>The name.</returns>
    let performanceName code =
        match code with
        | 10 -> "none"
        | 11 -> "power-saving"
        | 12 -> "low-latency"
        | other -> $"code-{other}"

    /// <summary>
    /// The name of a sharing mode code.
    /// </summary>
    /// <param name="code">The code.</param>
    /// <returns>The name.</returns>
    let sharingName code =
        match code with
        | 0 -> "exclusive"
        | 1 -> "shared"
        | other -> $"code-{other}"

    /// <summary>
    /// Builds and opens an output stream from what is asked.
    /// </summary>
    /// <param name="asked">What is asked.</param>
    /// <returns>The stream, or the result code of the first call that failed.</returns>
    let openStream asked =
        let mutable builder = 0n

        match AAudio_createStreamBuilder (&builder) with
        | 0 ->
            AAudioStreamBuilder_setDirection (builder, 0)
            AAudioStreamBuilder_setSampleRate (builder, asked.AskRate)
            AAudioStreamBuilder_setChannelCount (builder, asked.AskChannels)
            AAudioStreamBuilder_setFormat (builder, asked.AskFormat)
            AAudioStreamBuilder_setSharingMode (builder, asked.AskSharing)
            AAudioStreamBuilder_setPerformanceMode (builder, asked.AskPerformance)
            AAudioStreamBuilder_setBufferCapacityInFrames (builder, asked.AskCapacity)
            AAudioStreamBuilder_setFramesPerDataCallback (builder, asked.AskPerCallback)

            match asked.AskData with
            | 0n -> ()
            | pointer ->
                AAudioStreamBuilder_setDataCallback (builder, pointer, 0n)
                AAudioStreamBuilder_setErrorCallback (builder, asked.AskError, 0n)

            let mutable stream = 0n
            let code = AAudioStreamBuilder_openStream (builder, &stream)
            AAudioStreamBuilder_delete builder |> ignore

            match code with
            | 0 -> Ok stream
            | failure -> Error failure
        | failure -> Error failure

    /// <summary>
    /// What a stream says it was granted, as one line.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>The line.</returns>
    let granted stream =
        $"rate={AAudioStream_getSampleRate stream} channels={AAudioStream_getChannelCount stream} format={formatName (AAudioStream_getFormat stream)} framesPerBurst={AAudioStream_getFramesPerBurst stream} bufferSize={AAudioStream_getBufferSizeInFrames stream} bufferCapacity={AAudioStream_getBufferCapacityInFrames stream} framesPerDataCallback={AAudioStream_getFramesPerDataCallback stream} performance={performanceName (AAudioStream_getPerformanceMode stream)} sharing={sharingName (AAudioStream_getSharingMode stream)} deviceId={AAudioStream_getDeviceId stream} state={AAudioStream_getState stream}"

    /// <summary>
    /// The bytes of one frame of a stream in the format it was granted.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>The bytes.</returns>
    let frameBytes stream =
        AAudioStream_getChannelCount stream * sampleBytes (AAudioStream_getFormat stream)

    /// <summary>
    /// Microseconds in a count of stopwatch ticks.
    /// </summary>
    /// <param name="ticks">The ticks.</param>
    /// <returns>The microseconds.</returns>
    let micro ticks = float ticks * 1e6 / float Stopwatch.Frequency

    /// <summary>
    /// The least, median, 99th percentile and greatest of values, as text.
    /// </summary>
    /// <param name="values">The values, sorted.</param>
    /// <returns>The text.</returns>
    let spread values =
        match Array.length values with
        | 0 -> "none"
        | count ->
            $"min {Array.item 0 values:F0} median {Array.item (count / 2) values:F0} p99 {Array.item (count * 99 / 100) values:F0} max {Array.last values:F0}"

    /// <summary>
    /// The distinct values and how many times each occurs, as text.
    /// </summary>
    /// <param name="values">The values.</param>
    /// <returns>The text.</returns>
    let tally values =
        values
        |> Array.countBy id
        |> Array.sortBy fst
        |> Array.truncate 12
        |> Array.map (fun (value, count) -> $"{value} x{count}")
        |> String.concat ", "

    /// <summary>
    /// Waits until a stream is in a state or the seconds have passed, running a step between looks.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <param name="states">The states that end the wait.</param>
    /// <param name="seconds">The longest wait.</param>
    /// <param name="step">What to do between two looks.</param>
    let waitFor stream states seconds step =
        let deadline = Stopwatch.GetTimestamp() + int64 seconds * Stopwatch.Frequency

        let rec look () =
            match List.contains (AAudioStream_getState stream) states, Stopwatch.GetTimestamp() > deadline with
            | true, _
            | _, true -> ()
            | false, false ->
                step ()
                Thread.Sleep 20
                look ()

        look ()

    /// <summary>
    /// Prints what the runtime and the system report, and whether the library and its exports resolve.
    /// </summary>
    /// <param name="property">The audio manager's property of a name.</param>
    /// <param name="feature">Whether the device has the feature of a name.</param>
    let environment property feature =
        say "runtime: framework=%s clr=%O architecture=%O os=%s" RuntimeInformation.FrameworkDescription Environment.Version RuntimeInformation.ProcessArchitecture RuntimeInformation.OSDescription
        say "runtime: monoRuntimeTypePresent=%b" (not (isNull (Type.GetType "Mono.RuntimeStructs")))
        say "system: api=%O release=%s model=%s abis=%s" Android.OS.Build.VERSION.SdkInt Android.OS.Build.VERSION.Release Android.OS.Build.Model (String.Join(",", Android.OS.Build.SupportedAbis))
        say "audioManager: outputSampleRate=%s framesPerBuffer=%s lowLatencyFeature=%b proFeature=%b" (property AudioManager.PropertyOutputSampleRate) (property AudioManager.PropertyOutputFramesPerBuffer) (feature "android.hardware.audio.low_latency") (feature "android.hardware.audio.pro")

        [ "aaudio"; "libaaudio.so"; "libfonia_absent.so" ]
        |> List.iter (fun name ->
            match NativeLibrary.TryLoad name with
            | true, handle ->
                let resolved = [ "AAudio_createStreamBuilder"; "AAudioStream_write"; "AAudioStreamBuilder_setDataCallback"; "AAudioStream_getXRunCount"; "AAudio_noSuchFunctionOfOurs" ] |> List.map (fun export -> $"{export}={fst (NativeLibrary.TryGetExport(handle, export))}")
                say "load: %s loaded; exports %s" name (String.Join("; ", resolved))
            | false, _ -> say "load: %s did not load" name)

    /// <summary>
    /// Calls the two declarations made to fail and prints the type of each exception.
    /// </summary>
    let failures () =
        let attempt name call =
            try
                say "failure: %s returned %d" name (call ())
            with
            | :? DllNotFoundException as failure -> say "failure: %s raised DllNotFoundException: %s" name failure.Message
            | :? EntryPointNotFoundException as failure -> say "failure: %s raised EntryPointNotFoundException: %s" name failure.Message

        attempt "absent library" (fun () -> FoniaNoSuchFunction 1)
        attempt "absent export" (fun () -> AAudio_noSuchFunctionOfOurs 1)

    /// <summary>
    /// Opens streams with different requests, prints each grant and closes each without starting it.
    /// </summary>
    let grants () =
        [ "nothing asked, low latency, shared", unspecified
          "performance none", { unspecified with AskPerformance = 10 }
          "performance power saving", { unspecified with AskPerformance = 11 }
          "exclusive", { unspecified with AskSharing = 0 }
          "format float", { unspecified with AskFormat = 2 }
          "format i16", { unspecified with AskFormat = 1 }
          "format i24 packed", { unspecified with AskFormat = 3 }
          "format i32", { unspecified with AskFormat = 4 }
          "rate 44100", { unspecified with AskRate = 44100 }
          "rate 48000", { unspecified with AskRate = 48000 }
          "rate 96000", { unspecified with AskRate = 96000 }
          "rate 192000", { unspecified with AskRate = 192000 }
          "rate 8000", { unspecified with AskRate = 8000 }
          "channels 1", { unspecified with AskChannels = 1 }
          "channels 2", { unspecified with AskChannels = 2 }
          "channels 6", { unspecified with AskChannels = 6 }
          "capacity 4096", { unspecified with AskCapacity = 4096 } ]
        |> List.iter (fun (label, asked) ->
            match openStream asked with
            | Ok stream ->
                say "grant [%s]: %s" label (granted stream)
                AAudioStream_close stream |> ignore
            | Error code -> say "grant [%s]: refused %d %s" label code (resultText code))

    let ballast = lazy (Array.init 400000 (fun index -> box index))

    /// <summary>
    /// Runs one stream whose data callback is a native-to-managed call, and prints what the callback saw.
    /// </summary>
    /// <param name="label">The route's name.</param>
    /// <param name="data">The data callback's function pointer.</param>
    /// <param name="error">The error callback's function pointer.</param>
    /// <param name="target">The callbacks after which the callback stops the stream.</param>
    /// <param name="throwAt">The callback that raises, or minus one.</param>
    /// <param name="collecting">Whether the main thread forces full collections while the stream runs.</param>
    let callbackRun label data error target throwAt collecting =
        match openStream { unspecified with AskData = data; AskError = error } with
        | Error code -> say "%s: refused %d %s" label code (resultText code)
        | Ok stream ->
            Callbacks.reset target throwAt (frameBytes stream)
            say "%s: opened %s" label (granted stream)
            let before = GC.GetTotalAllocatedBytes false
            let asked = Stopwatch.GetTimestamp()
            let started = AAudioStream_requestStart stream
            say "%s: requestStart returned %d (%s)" label started (resultText started)

            waitFor stream [ 10; 13 ] 25 (fun () ->
                match collecting with
                | true -> GC.Collect(2, GCCollectionMode.Forced, true)
                | false -> ())

            let count = Callbacks.control.[0]
            let gaps = Array.init (max 0 (count - 1)) (fun i -> micro (Callbacks.stamps.[i + 1] - Callbacks.stamps.[i])) |> Array.sort
            let growth = Array.init (max 0 (count - 1)) (fun i -> Callbacks.allocations.[i + 1] - Callbacks.allocations.[i])
            let ids = Array.sub Callbacks.managedThreads 0 count |> Array.distinct
            let frames = Array.sub Callbacks.framesAsked 0 count

            say "%s: callbacks=%d finalState=%d errorCalls=%d lastError=%d xruns=%d" label count (AAudioStream_getState stream) Callbacks.control.[5] Callbacks.control.[4] (AAudioStream_getXRunCount stream)
            say "%s: firstCallbackAfterStartRequest=%.0f us managedThreadIds=%s mainThreadId=%d" label (match count with 0 -> nan | _ -> micro (Callbacks.stamps.[0] - asked)) (String.Join(",", ids)) Environment.CurrentManagedThreadId
            say "%s: framesAsked %s" label (tally frames)
            say "%s: gaps between callbacks (us) %s; collections forced=%b" label (spread gaps) collecting
            say "%s: thread allocation between consecutive callbacks (bytes) %s; first callback's own thread total %d" label (tally growth) (match count with 0 -> 0L | _ -> Callbacks.allocations.[0])
            say "%s: process allocation during the stream %d bytes (all threads, includes the probe's own work)" label (GC.GetTotalAllocatedBytes false - before)
            AAudioStream_requestStop stream |> ignore
            AAudioStream_close stream |> ignore

    /// <summary>
    /// The line of the process's memory map that holds an address.
    /// </summary>
    /// <param name="pointer">The address.</param>
    /// <returns>The map's line, or a note that no mapping holds it.</returns>
    let mappingOf pointer =
        let target = pointer |> NativePtr.ofNativeInt<byte> |> NativePtr.toNativeInt |> uint64

        IO.File.ReadAllLines "/proc/self/maps"
        |> Array.tryFind (fun line ->
            let range = line.Substring(0, line.IndexOf ' ').Split '-'
            Convert.ToUInt64(range.[0], 16) <= target && target < Convert.ToUInt64(range.[1], 16))
        |> Option.defaultValue "no mapping holds it"

    /// <summary>
    /// Runs the same callback run through the pointer of an unmanaged-callable method and through a delegate's pointer.
    /// </summary>
    /// <param name="route">Which route: pointer or delegate.</param>
    /// <param name="throwAt">The callback that raises, or minus one.</param>
    let callbacks route throwAt =
        ballast.Force() |> ignore

        let data, error =
            match route with
            | "pointer" -> Callbacks.pointerOf "dataByPointer", Callbacks.pointerOf "errorByPointer"
            | _ -> Callbacks.delegatePointers ()

        say "route %s: dataPointer=0x%x errorPointer=0x%x" route data error
        say "route %s: data pointer lies in: %s" route (mappingOf data)
        say "route %s: unmanagedCallersOnly attribute present on the method: %b" route (Callbacks.isUnmanagedCallable "dataByPointer")
        callbackRun $"{route}, quiet" data error 600 throwAt false

        match throwAt with
        | -1 -> callbackRun $"{route}, full collections forced" data error 600 -1 true
        | _ -> ()

    /// <summary>
    /// Opens a stream with no callback, writes silence into it with the blocking call and prints what the calls cost.
    /// </summary>
    let blockingWrite () =
        match openStream unspecified with
        | Error code -> say "write: refused %d %s" code (resultText code)
        | Ok stream ->
            say "write: opened %s" (granted stream)
            let burst = AAudioStream_getFramesPerBurst stream
            let sized = AAudioStream_setBufferSizeInFrames (stream, burst * 2)
            say "write: setBufferSizeInFrames(%d) returned %d" (burst * 2) sized
            let silence = NativeMemory.AllocZeroed(unativeint (burst * frameBytes stream)) |> NativePtr.ofVoidPtr<byte> |> NativePtr.toNativeInt
            AAudioStream_requestStart stream |> ignore
            waitFor stream [ 4 ] 5 ignore
            let calls = 400
            let durations = Array.zeroCreate<float> calls
            let written = Array.zeroCreate<int> calls
            let grown = Array.zeroCreate<int64> calls
            let began = Stopwatch.GetTimestamp()

            for call in 0 .. calls - 1 do
                let allocated = GC.GetAllocatedBytesForCurrentThread()
                let at = Stopwatch.GetTimestamp()
                written.[call] <- AAudioStream_write (stream, silence, burst, 1000000000L)
                durations.[call] <- micro (Stopwatch.GetTimestamp() - at)
                grown.[call] <- GC.GetAllocatedBytesForCurrentThread() - allocated

            let elapsed = micro (Stopwatch.GetTimestamp() - began) / 1e6
            let promised = float (calls * burst) / float (AAudioStream_getSampleRate stream)
            say "write: %d blocking calls of %d frames; framesAccepted %s" calls burst (tally written)
            say "write: call durations (us) %s" (spread (Array.sort durations))
            say "write: thread allocation per call (bytes) %s" (tally grown)
            say "write: wall %.3f s for %.3f s of audio; xruns=%d framesWritten=%d" elapsed promised (AAudioStream_getXRunCount stream) (AAudioStream_getFramesWritten stream)
            let immediate = Array.init 5 (fun _ -> AAudioStream_write (stream, silence, burst, 0L))
            say "write: five calls with a zero timeout accepted %s frames" (String.Join(",", immediate))
            AAudioStream_requestStop stream |> ignore
            waitFor stream [ 10; 13 ] 5 ignore
            AAudioStream_close stream |> ignore
            NativeMemory.Free(NativePtr.toVoidPtr (NativePtr.ofNativeInt<byte> silence))

    /// <summary>
    /// Asks what an AudioTrack would be given, writes silence through its blocking call and prints what the calls cost.
    /// </summary>
    let audioTrack () =
        let native = AudioTrack.GetNativeOutputSampleRate Android.Media.Stream.Music
        let minimum = AudioTrack.GetMinBufferSize(native, ChannelOut.Stereo, Encoding.PcmFloat)
        say "track: nativeOutputSampleRate=%d minBufferSize(float, stereo)=%d bytes" native minimum
        let format = (new AudioFormat.Builder()).SetEncoding(Encoding.PcmFloat).SetSampleRate(native).SetChannelMask(ChannelOut.Stereo).Build()
        let attributes = (new AudioAttributes.Builder()).SetUsage(AudioUsageKind.Media).SetContentType(AudioContentType.Music).Build()

        use track =
            (new AudioTrack.Builder())
                .SetAudioAttributes(attributes)
                .SetAudioFormat(format)
                .SetBufferSizeInBytes(minimum)
                .SetTransferMode(AudioTrackMode.Stream)
                .SetPerformanceMode(AudioTrackPerformanceMode.LowLatency)
                .Build()

        say "track: sampleRate=%d channelCount=%d encoding=%O bufferSizeInFrames=%d performanceMode=%O state=%O" track.SampleRate track.ChannelCount track.AudioFormat track.BufferSizeInFrames track.PerformanceMode track.State
        let block = Array.zeroCreate<float32> (track.ChannelCount * 256)
        track.Play()
        let calls = 400
        let durations = Array.zeroCreate<float> calls
        let written = Array.zeroCreate<int> calls
        let grown = Array.zeroCreate<int64> calls
        let began = Stopwatch.GetTimestamp()

        for call in 0 .. calls - 1 do
            let allocated = GC.GetAllocatedBytesForCurrentThread()
            let at = Stopwatch.GetTimestamp()
            written.[call] <- track.Write(block, 0, block.Length, WriteMode.Blocking)
            durations.[call] <- micro (Stopwatch.GetTimestamp() - at)
            grown.[call] <- GC.GetAllocatedBytesForCurrentThread() - allocated

        let elapsed = micro (Stopwatch.GetTimestamp() - began) / 1e6
        say "track: %d blocking Write calls of %d floats; accepted %s" calls block.Length (tally written)
        say "track: call durations (us) %s" (spread (Array.sort durations))
        say "track: thread allocation per Write call (bytes) %s" (tally grown)
        say "track: wall %.3f s for %.3f s of audio; underrunCount=%d" elapsed (float (calls * 256) / float track.SampleRate) track.UnderrunCount
        track.Stop()

    /// <summary>
    /// Runs the probe's parts named by a mode.
    /// </summary>
    /// <param name="property">The audio manager's property of a name.</param>
    /// <param name="feature">Whether the device has the feature of a name.</param>
    /// <param name="mode">The mode: describe, pointer, delegate, throw-pointer, throw-delegate, write, track or all.</param>
    let run property feature mode =
        say "probe: mode=%s load=%s" mode (try IO.File.ReadAllText "/proc/loadavg" with | :? IO.IOException -> "unreadable" | :? UnauthorizedAccessException -> "unreadable")

        match mode with
        | "describe" ->
            environment property feature
            failures ()
            grants ()
        | "pointer" -> callbacks "pointer" -1
        | "delegate" -> callbacks "delegate" -1
        | "throw-pointer" -> callbacks "pointer" 2
        | "throw-delegate" -> callbacks "delegate" 2
        | "write" -> blockingWrite ()
        | "track" -> audioTrack ()
        | _ ->
            environment property feature
            failures ()
            grants ()
            callbacks "pointer" -1
            callbacks "delegate" -1
            blockingWrite ()
            audioTrack ()

        say "probe: done mode=%s" mode
