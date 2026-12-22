namespace Fonia.Device.Android

open System
open System.Runtime.InteropServices
open System.Threading
open Microsoft.FSharp.NativeInterop

module Interop =

    [<DllImport("aaudio")>]
    extern int private AAudio_createStreamBuilder(nativeint& builder)

    [<DllImport("aaudio")>]
    extern int private AAudioStreamBuilder_openStream(nativeint builder, nativeint& stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStreamBuilder_delete(nativeint builder)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setDirection(nativeint builder, int direction)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setSampleRate(nativeint builder, int rate)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setChannelCount(nativeint builder, int channels)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setFormat(nativeint builder, int format)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setSharingMode(nativeint builder, int mode)

    [<DllImport("aaudio")>]
    extern void private AAudioStreamBuilder_setPerformanceMode(nativeint builder, int mode)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_close(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_requestStart(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_requestStop(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getState(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_waitForStateChange(nativeint stream, int inputState, int& nextState, int64 timeoutNanoseconds)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getSampleRate(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getChannelCount(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getFormat(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getFramesPerBurst(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getBufferSizeInFrames(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getBufferCapacityInFrames(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getPerformanceMode(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getSharingMode(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_getXRunCount(nativeint stream)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_setBufferSizeInFrames(nativeint stream, int frames)

    [<DllImport("aaudio")>]
    extern int private AAudioStream_write(nativeint stream, nativeint buffer, int frames, int64 timeoutNanoseconds)

    [<DllImport("libc", EntryPoint = "gettid")>]
    extern int private threadIdentifier()

    [<DllImport("libc", EntryPoint = "setpriority")>]
    extern int private setPriority(int which, int who, int priority)

    let library = "aaudio"

    /// <summary>
    /// Runs a call of the library and turns the two exceptions that a library that is not there or lacks an export raises into the failure of the call.
    /// </summary>
    /// <param name="call">The call the failure names.</param>
    /// <param name="action">The calls of the library.</param>
    /// <returns>What the action gave, or the failure.</returns>
    /// <remarks>
    /// One case for each exception type the runtime documents for a declaration that cannot be bound; any other exception is a defect and propagates.
    /// </remarks>
    let private guarded call action =
        try
            action ()
        with
        | :? DllNotFoundException -> Error { FailedCall = call; Outcome = LibraryAbsent library }
        | :? EntryPointNotFoundException as failure -> Error { FailedCall = call; Outcome = ExportAbsent failure.Message }

    /// <summary>
    /// The result of a call that answers a code: success for zero, the failure with the status of the code otherwise.
    /// </summary>
    /// <param name="call">The call the failure names.</param>
    /// <param name="code">The code the library answered.</param>
    /// <returns>Unit, or the failure.</returns>
    let private checkedCode call code =
        match code with
        | 0 -> Ok()
        | refused -> Error { FailedCall = call; Outcome = Returned(Status.ofCode refused) }

    /// <summary>
    /// Builds and opens an output stream.
    /// </summary>
    /// <param name="ask">What is asked.</param>
    /// <returns>The stream, or the failure; the builder is deleted whatever came.</returns>
    let private openStream ask =
        let struct (rate, channels, format, performance) = Codes.asked ask
        let mutable builder = 0n

        match AAudio_createStreamBuilder (&builder) |> checkedCode OpenStream with
        | Error failure -> Error failure
        | Ok() ->
            AAudioStreamBuilder_setDirection (builder, 0)
            AAudioStreamBuilder_setSampleRate (builder, rate)
            AAudioStreamBuilder_setChannelCount (builder, channels)
            AAudioStreamBuilder_setFormat (builder, format)
            AAudioStreamBuilder_setSharingMode (builder, 1)
            AAudioStreamBuilder_setPerformanceMode (builder, performance)
            let mutable stream = 0n
            let opened = AAudioStreamBuilder_openStream (builder, &stream) |> checkedCode OpenStream
            AAudioStreamBuilder_delete builder |> ignore
            opened |> Result.map (fun () -> stream)

    /// <summary>
    /// Reads what an open stream was granted.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>The facts.</returns>
    let private read stream =
        {
            StreamRate = AAudioStream_getSampleRate stream
            StreamChannels = AAudioStream_getChannelCount stream
            StreamEncoding = Codes.encodingOf (AAudioStream_getFormat stream)
            FramesPerBurst = AAudioStream_getFramesPerBurst stream
            BufferSize = AAudioStream_getBufferSizeInFrames stream
            BufferCapacity = AAudioStream_getBufferCapacityInFrames stream
            StreamPerformance = Codes.performanceOf (AAudioStream_getPerformanceMode stream)
            StreamSharing = Codes.sharingOf (AAudioStream_getSharingMode stream)
        }

    /// <summary>
    /// Writes frames of a buffer to the stream, pinning the array for the call.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <param name="bytes">The buffer.</param>
    /// <param name="offset">The byte at which the frames begin.</param>
    /// <param name="frames">The frames to write.</param>
    /// <param name="timeout">The longest wait in nanoseconds.</param>
    /// <returns>The frames taken, or a negative result code.</returns>
    let private write stream (bytes: byte[]) offset frames timeout =
        use pinned = fixed &bytes[offset]
        AAudioStream_write (stream, NativePtr.toNativeInt pinned, frames, timeout)

    /// <summary>
    /// Waits until a stream has left a state, for at most the nanoseconds given.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <param name="state">The state it is in.</param>
    /// <param name="timeout">The longest wait.</param>
    /// <returns>The state it is in afterwards.</returns>
    /// <remarks>
    /// Only this call moves a stream that is written to by its caller from stopping to stopped (found in the emulator: polling the state alone never leaves stopping).
    /// </remarks>
    let private awaitChange stream state timeout =
        let mutable next = state
        AAudioStream_waitForStateChange (stream, state, &next, timeout) |> ignore
        next

    /// <summary>
    /// Asks the stream to stop and waits until it has, for at most two seconds.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>Unit, or the failure; a stream that is still not stopped after the wait is a timeout.</returns>
    let private stop stream =
        match AAudioStream_requestStop stream |> checkedCode StopStream with
        | Error failure -> Error failure
        | Ok() ->
            let deadline = DateTime.UtcNow.AddSeconds 2.0

            let rec wait state =
                match state, DateTime.UtcNow > deadline with
                | 10, _
                | 13, _ -> Ok()
                | _, true -> Error { FailedCall = StopStream; Outcome = Returned TimedOut }
                | _, false -> wait (awaitChange stream state 20000000L)

            wait (AAudioStream_getState stream)

    /// <summary>
    /// Whether the AAudio library can be loaded: loading it opens no stream and plays nothing.
    /// </summary>
    /// <returns>True when the library is present.</returns>
    let present () =
        let mutable handle = 0n

        match NativeLibrary.TryLoad(library, &handle) with
        | false -> false
        | true ->
            NativeLibrary.Free handle
            true

    /// <summary>
    /// Raises the calling thread to the system's urgent audio priority, as the platform's own thread-priority call does.
    /// </summary>
    /// <remarks>
    /// Best effort: an answer of failure is not reported, since a stream plays without it.
    /// </remarks>
    let prioritise () =
        setPriority (0, threadIdentifier (), -19) |> ignore

    let description =
        { Presence =
            fun () ->
                match present () with
                | true -> Ok()
                | false -> Error { FailedCall = OpenStream; Outcome = LibraryAbsent library } }

    let real =
        {
            Open = fun ask -> guarded OpenStream (fun () -> openStream ask)
            Read = read
            Start = fun stream -> guarded StartStream (fun () -> AAudioStream_requestStart stream |> checkedCode StartStream)
            Write = write
            Stop = fun stream -> guarded StopStream (fun () -> stop stream)
            UnderrunCount = AAudioStream_getXRunCount
            Resize = fun stream size -> AAudioStream_setBufferSizeInFrames (stream, size)
            Close = fun stream -> guarded CloseStream (fun () -> AAudioStream_close stream |> checkedCode CloseStream)
            Prioritise = prioritise
        }
