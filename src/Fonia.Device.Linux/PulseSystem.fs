namespace Fonia.Device.Linux

open System
open System.Runtime.InteropServices
open System.Threading
open Fonia.Device

/// <summary>
/// The shape of the context's state callback of libpulse: the context and the user data.
/// </summary>
type ContextNotify = delegate of nativeint * nativeint -> unit

/// <summary>
/// The shape of the callback of a server information request: the context, the information and the user data.
/// </summary>
type ServerInfoCallback = delegate of nativeint * nativeint * nativeint -> unit

/// <summary>
/// The shape of the callback of a sink information request: the context, the information, the end-of-list flag and the user data.
/// </summary>
type SinkInfoCallback = delegate of nativeint * nativeint * int * nativeint -> unit

/// <summary>
/// The shape of a stream's notification callback: the stream and the user data.
/// </summary>
type StreamNotify = delegate of nativeint * nativeint -> unit

/// <summary>
/// The shape of a stream's write callback: the stream, the bytes the server can take and the user data.
/// </summary>
type StreamRequest = delegate of nativeint * unativeint * nativeint -> unit

module PulseSystem =

    [<Literal>]
    let private library = "libpulse.so.0"

    [<DllImport(library)>]
    extern nativeint pa_threaded_mainloop_new()

    [<DllImport(library)>]
    extern nativeint pa_threaded_mainloop_get_api(nativeint loop)

    [<DllImport(library)>]
    extern int pa_threaded_mainloop_start(nativeint loop)

    [<DllImport(library)>]
    extern void pa_threaded_mainloop_stop(nativeint loop)

    [<DllImport(library)>]
    extern void pa_threaded_mainloop_free(nativeint loop)

    [<DllImport(library)>]
    extern void pa_threaded_mainloop_lock(nativeint loop)

    [<DllImport(library)>]
    extern void pa_threaded_mainloop_unlock(nativeint loop)

    [<DllImport(library)>]
    extern nativeint pa_context_new(nativeint api, nativeint name)

    [<DllImport(library)>]
    extern void pa_context_set_state_callback(nativeint context, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern int pa_context_connect(nativeint context, nativeint server, int flags, nativeint spawn)

    [<DllImport(library)>]
    extern int pa_context_get_state(nativeint context)

    [<DllImport(library)>]
    extern int pa_context_errno(nativeint context)

    [<DllImport(library)>]
    extern uint32 pa_context_get_server_protocol_version(nativeint context)

    [<DllImport(library)>]
    extern nativeint pa_context_get_server_info(nativeint context, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern nativeint pa_context_get_sink_info_by_name(nativeint context, nativeint name, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern nativeint pa_proplist_gets(nativeint properties, nativeint key)

    [<DllImport(library)>]
    extern void pa_context_disconnect(nativeint context)

    [<DllImport(library)>]
    extern void pa_context_unref(nativeint context)

    [<DllImport(library)>]
    extern void pa_operation_unref(nativeint operation)

    [<DllImport(library)>]
    extern nativeint pa_stream_new(nativeint context, nativeint name, nativeint spec, nativeint map)

    [<DllImport(library)>]
    extern nativeint pa_stream_get_context(nativeint stream)

    [<DllImport(library)>]
    extern void pa_stream_set_state_callback(nativeint stream, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern void pa_stream_set_write_callback(nativeint stream, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern void pa_stream_set_underflow_callback(nativeint stream, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern void pa_stream_set_moved_callback(nativeint stream, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern void pa_stream_set_suspended_callback(nativeint stream, nativeint callback, nativeint data)

    [<DllImport(library)>]
    extern int pa_stream_connect_playback(nativeint stream, nativeint device, nativeint attributes, int flags, nativeint volume, nativeint sync)

    [<DllImport(library)>]
    extern int pa_stream_get_state(nativeint stream)

    [<DllImport(library)>]
    extern int pa_stream_get_latency(nativeint stream, uint64& microseconds, int& negative)

    [<DllImport(library)>]
    extern nativeint pa_stream_get_buffer_attr(nativeint stream)

    [<DllImport(library)>]
    extern nativeint pa_stream_get_sample_spec(nativeint stream)

    [<DllImport(library)>]
    extern nativeint pa_stream_get_device_name(nativeint stream)

    [<DllImport(library)>]
    extern int pa_stream_is_suspended(nativeint stream)

    [<DllImport(library)>]
    extern int pa_stream_begin_write(nativeint stream, nativeint& data, unativeint& bytes)

    [<DllImport(library)>]
    extern int pa_stream_cancel_write(nativeint stream)

    [<DllImport(library)>]
    extern int pa_stream_write(nativeint stream, nativeint data, unativeint bytes, nativeint release, int64 offset, int seek)

    [<DllImport(library)>]
    extern int pa_stream_disconnect(nativeint stream)

    [<DllImport(library)>]
    extern void pa_stream_unref(nativeint stream)

    let private waitMilliseconds = 5000

    let private float32le = 5

    let private noRemap = 0x10 ||| 0x20

    let private fixAll = 0x40 ||| 0x80 ||| 0x100

    let private adjustLatency = 0x2000

    let private timingUpdates = 0x2 ||| 0x8

    let private noAutospawn = 2

    /// <summary>
    /// Reads a zero-terminated UTF-8 string the library owns.
    /// </summary>
    /// <param name="pointer">The address, or zero.</param>
    /// <returns>The text, empty for a null pointer.</returns>
    let private textOf pointer =
        match pointer with
        | 0n -> ""
        | _ -> Marshal.PtrToStringUTF8 pointer

    /// <summary>
    /// Reads a zero-terminated UTF-8 string the library owns, or nothing when it states none.
    /// </summary>
    /// <param name="pointer">The address, or zero.</param>
    /// <returns>The text, or nothing for a null pointer.</returns>
    let private optionalTextOf pointer =
        match pointer with
        | 0n -> None
        | _ -> Some(textOf pointer)

    /// <summary>
    /// Reads one property of a proplist the library owns.
    /// </summary>
    /// <param name="properties">The proplist, or zero.</param>
    /// <param name="key">The property's key.</param>
    /// <returns>The property's value, or nothing when the proplist has none.</returns>
    let private propertyOf properties key =
        match properties with
        | 0n -> None
        | _ ->
            let name = Marshal.StringToCoTaskMemUTF8 key

            try
                match pa_proplist_gets(properties, name) with
                | 0n -> None
                | value -> Some(textOf value)
            finally
                Marshal.FreeCoTaskMem name

    /// <summary>
    /// The failure a call came to, from the context's last error.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <param name="context">The context.</param>
    /// <returns>The failure.</returns>
    let private failedWith call context =
        match PulseStatus.ofCode (pa_context_errno context) with
        | Some status -> { FailedCall = call; Outcome = Returned status }
        | None -> { FailedCall = call; Outcome = Unreadable "the call failed and the context reports no error" }

    /// <summary>
    /// Runs a body holding the main loop's lock.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="body">What to do.</param>
    /// <returns>What the body returned.</returns>
    let private locked connection body =
        pa_threaded_mainloop_lock connection.Loop

        try
            body ()
        finally
            pa_threaded_mainloop_unlock connection.Loop

    /// <summary>
    /// Runs a call that needs the library, turning an absent library or a missing entry into a typed failure.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="body">What to do.</param>
    /// <returns>What the body returned, or the failure.</returns>
    let private guarded call body =
        let mutable handle = 0n

        match NativeLibrary.TryLoad(library, &handle) with
        | false -> Error { FailedCall = call; Outcome = LibraryAbsent library }
        | true ->
            NativeLibrary.Free handle

            try
                body ()
            with
            | :? DllNotFoundException -> Error { FailedCall = call; Outcome = LibraryAbsent library }
            | :? EntryPointNotFoundException -> Error { FailedCall = call; Outcome = LibraryAbsent library }

    /// <summary>
    /// Ends a main loop that was made, whatever became of its context.
    /// </summary>
    /// <param name="loop">The main loop.</param>
    /// <param name="context">The context, or zero.</param>
    /// <returns>Unit.</returns>
    let private teardown loop context =
        pa_threaded_mainloop_lock loop
        pa_context_set_state_callback (context, 0n, 0n)
        pa_context_disconnect context
        pa_context_unref context
        pa_threaded_mainloop_unlock loop
        pa_threaded_mainloop_stop loop
        pa_threaded_mainloop_free loop

    /// <summary>
    /// Makes a main loop and a context and waits until the context is ready.
    /// </summary>
    /// <param name="onEvent">What is told of the connection from then on.</param>
    /// <returns>The connection, or the failure.</returns>
    let private connectServer onEvent =
        guarded Connect (fun () ->
            let loop = pa_threaded_mainloop_new ()
            let name = Marshal.StringToCoTaskMemUTF8 "Fonia"
            let context = pa_context_new (pa_threaded_mainloop_get_api loop, name)
            Marshal.FreeCoTaskMem name
            use settled = new ManualResetEventSlim(false)
            let verdict = ref None

            let notify =
                ContextNotify(fun changed _ ->
                    match pa_context_get_state changed with
                    | 4 -> settled.Set()
                    | 5 ->
                        let status = defaultArg (PulseStatus.ofCode (pa_context_errno changed)) ConnectionTerminated
                        Volatile.Write(&verdict.contents, Some status)
                        onEvent (ContextFailed status)
                        settled.Set()
                    | 6 ->
                        onEvent ContextTerminated
                        settled.Set()
                    | _ -> ())

            pa_context_set_state_callback (context, Marshal.GetFunctionPointerForDelegate<ContextNotify> notify, 0n)
            pa_threaded_mainloop_start loop |> ignore
            pa_threaded_mainloop_lock loop
            let asked = pa_context_connect (context, 0n, noAutospawn, 0n)
            let refused = failedWith Connect context
            pa_threaded_mainloop_unlock loop

            match asked < 0 with
            | true ->
                teardown loop context
                Error refused
            | false ->
                match settled.Wait waitMilliseconds, Volatile.Read(&verdict.contents), pa_context_get_state context with
                | true, None, 4 ->
                    Ok
                        {
                            Loop = loop
                            Context = context
                            ConnectionHolds = notify
                            Notify = onEvent
                        }
                | true, Some status, _ ->
                    teardown loop context
                    Error { FailedCall = Connect; Outcome = Returned status }
                | true, None, _ ->
                    teardown loop context
                    Error { FailedCall = Connect; Outcome = Returned ConnectionTerminated }
                | false, _, _ ->
                    teardown loop context
                    Error { FailedCall = Connect; Outcome = NoAnswer })

    /// <summary>
    /// Reads the server's name, version, protocol and default sink.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <returns>What the server says, or the failure.</returns>
    let private readServerInfo connection =
        guarded ReadServer (fun () ->
            use arrived = new ManualResetEventSlim(false)
            let reading = ref None

            let callback =
                ServerInfoCallback(fun _ info _ ->
                    Volatile.Write(
                        &reading.contents,
                        Some
                            {
                                ServerName = textOf (Marshal.ReadIntPtr(info, 24))
                                ServerVersion = textOf (Marshal.ReadIntPtr(info, 16))
                                ProtocolVersion = int (pa_context_get_server_protocol_version connection.Context)
                                DefaultSinkName = textOf (Marshal.ReadIntPtr(info, 48))
                            }
                    )

                    arrived.Set())

            let asked =
                locked connection (fun () ->
                    match pa_context_get_server_info (connection.Context, Marshal.GetFunctionPointerForDelegate<ServerInfoCallback> callback, 0n) with
                    | 0n -> Error(failedWith ReadServer connection.Context)
                    | operation ->
                        pa_operation_unref operation
                        Ok())

            match asked, arrived.Wait waitMilliseconds, Volatile.Read(&reading.contents) with
            | Error failure, _, _ -> Error failure
            | Ok(), true, Some server -> Ok server
            | Ok(), true, None -> Error { FailedCall = ReadServer; Outcome = Unreadable "no server information" }
            | Ok(), false, _ ->
                GC.KeepAlive callback
                Error { FailedCall = ReadServer; Outcome = NoAnswer })

    /// <summary>
    /// Reads a sink by name, the default sink for an empty name.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="sink">The name.</param>
    /// <returns>What the server says of the sink, or the failure.</returns>
    let private readSinkInfo connection sink =
        guarded ReadSink (fun () ->
            use arrived = new ManualResetEventSlim(false)
            let reading = ref None
            let name = if sink = "" then 0n else Marshal.StringToCoTaskMemUTF8 sink

            let callback =
                SinkInfoCallback(fun _ info last _ ->
                    match last with
                    | 0 ->
                        Volatile.Write(
                            &reading.contents,
                            Some
                                {
                                    SinkName = textOf (Marshal.ReadIntPtr(info, 0))
                                    SinkRate = Marshal.ReadInt32(info, 28)
                                    SinkChannels = int (Marshal.ReadByte(info, 32))
                                }
                        )
                    | _ -> arrived.Set())

            let asked =
                locked connection (fun () ->
                    match pa_context_get_sink_info_by_name (connection.Context, name, Marshal.GetFunctionPointerForDelegate<SinkInfoCallback> callback, 0n) with
                    | 0n -> Error(failedWith ReadSink connection.Context)
                    | operation ->
                        pa_operation_unref operation
                        Ok())

            let answered = (match asked with | Ok() -> arrived.Wait waitMilliseconds | Error _ -> true)

            match name with
            | 0n -> ()
            | owned -> Marshal.FreeCoTaskMem owned

            match asked, answered, Volatile.Read(&reading.contents) with
            | Error failure, _, _ -> Error failure
            | Ok(), true, Some found -> Ok found
            | Ok(), true, None -> Error(failedWith ReadSink connection.Context)
            | Ok(), false, _ ->
                GC.KeepAlive callback
                Error { FailedCall = ReadSink; Outcome = NoAnswer })

    /// <summary>
    /// Reads a sink by name with its description, sample format and properties, the default sink for an empty name.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="sink">The name.</param>
    /// <returns>What the server says of the sink, nothing when it has no such sink, or the failure.</returns>
    /// <remarks>The properties are read at `pa_sink_info`'s proplist offset, 344 on the 64-bit layout of libpulse 16 confirmed by the Linux probe.</remarks>
    let private readSinkDetails connection sink =
        guarded ReadSink (fun () ->
            use arrived = new ManualResetEventSlim(false)
            let reading = ref None
            let name = if sink = "" then 0n else Marshal.StringToCoTaskMemUTF8 sink

            let detailsOf info =
                let properties = Marshal.ReadIntPtr(info, 344)

                {
                    DescribedName = optionalTextOf (Marshal.ReadIntPtr(info, 0))
                    DescribedDescription = optionalTextOf (Marshal.ReadIntPtr(info, 16))
                    DescribedFormat = Marshal.ReadInt32(info, 24)
                    DescribedRate = Marshal.ReadInt32(info, 28)
                    DescribedChannels = int (Marshal.ReadByte(info, 32))
                    DescribedDeviceDescription = propertyOf properties "device.description"
                    DescribedDeviceVendor = propertyOf properties "device.vendor.name"
                    DescribedDeviceBus = propertyOf properties "device.bus"
                    DescribedDeviceFormFactor = propertyOf properties "device.form_factor"
                    DescribedAlsaCard = propertyOf properties "alsa.card"
                }

            let callback =
                SinkInfoCallback(fun _ info last _ ->
                    match last with
                    | 0 -> Volatile.Write(&reading.contents, Some(detailsOf info))
                    | _ -> arrived.Set())

            let asked =
                locked connection (fun () ->
                    match pa_context_get_sink_info_by_name (connection.Context, name, Marshal.GetFunctionPointerForDelegate<SinkInfoCallback> callback, 0n) with
                    | 0n -> Error(failedWith ReadSink connection.Context)
                    | operation ->
                        pa_operation_unref operation
                        Ok())

            let answered =
                match asked with
                | Ok() -> arrived.Wait waitMilliseconds
                | Error _ -> true

            GC.KeepAlive callback

            match name with
            | 0n -> ()
            | owned -> Marshal.FreeCoTaskMem owned

            match asked, answered, Volatile.Read(&reading.contents) with
            | Error failure, _, _ -> Error failure
            | Ok(), true, Some found -> Ok(Some found)
            | Ok(), true, None -> Ok None
            | Ok(), false, _ -> Error { FailedCall = ReadSink; Outcome = NoAnswer })

    /// <summary>
    /// The body of the write callback: takes the server's buffer, has the pull fill whole frames of it, and hands it back.
    /// </summary>
    /// <param name="fill">Has the pull fill the samples at an address, and answers the frames it gave.</param>
    /// <param name="channels">The channels of a frame.</param>
    /// <param name="stream">The stream.</param>
    /// <param name="requested">The bytes the server can take.</param>
    /// <returns>Unit.</returns>
    /// <remarks>
    /// It runs on the main loop's thread with the lock held, so it takes no lock and allocates nothing. The pull it calls is the guarded one (`Pull.guarded`), which stops every exception of the source: an exception thrown from a callback of native code ends the process (PITFALLS T-043).
    /// </remarks>
    let private serve fill channels stream requested =
        let mutable data = 0n
        let mutable bytes = requested

        match pa_stream_begin_write (stream, &data, &bytes), data with
        | 0, 0n -> ()
        | 0, buffer ->
            let frameBytes = unativeint (channels * 4)
            let whole = bytes / frameBytes * frameBytes

            match whole with
            | 0un -> pa_stream_cancel_write stream |> ignore
            | _ ->
                fill buffer (int (whole / 4un)) |> ignore
                pa_stream_write (stream, buffer, whole, 0n, 0L, 0) |> ignore
        | _ -> ()

    /// <summary>
    /// Makes a playback stream of float32 at the asked rate and channels, that takes the sink's own, and waits until it is ready.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="ask">What the stream is asked for.</param>
    /// <param name="fill">Has the pull fill the samples at an address, and answers the frames it gave.</param>
    /// <returns>The stream and what it was granted, or the failure.</returns>
    let private openPlayback connection ask fill =
        guarded OpenStream (fun () ->
            use settled = new ManualResetEventSlim(false)
            let channels = ask.StreamChannels
            let spec = Marshal.AllocHGlobal 12
            Marshal.WriteInt32(spec, 0, float32le)
            Marshal.WriteInt32(spec, 4, ask.StreamRate)
            Marshal.WriteByte(spec, 8, byte channels)
            let attributes = Marshal.AllocHGlobal 20
            let unset = -1
            Marshal.WriteInt32(attributes, 0, unset)
            Marshal.WriteInt32(attributes, 4, defaultArg ask.StreamBuffer.TargetBytes unset)
            Marshal.WriteInt32(attributes, 8, unset)
            Marshal.WriteInt32(attributes, 12, defaultArg ask.StreamBuffer.MinRequestBytes unset)
            Marshal.WriteInt32(attributes, 16, unset)

            let flags =
                match ask.StreamBuffer.TargetBytes with
                | Some _ -> fixAll ||| noRemap ||| adjustLatency ||| timingUpdates
                | None -> fixAll ||| noRemap ||| timingUpdates

            let name = Marshal.StringToCoTaskMemUTF8 "Fonia playback"
            let stream = locked connection (fun () -> pa_stream_new (connection.Context, name, spec, 0n))
            Marshal.FreeCoTaskMem name
            Marshal.FreeHGlobal spec

            match stream with
            | 0n ->
                Marshal.FreeHGlobal attributes
                Error(failedWith OpenStream connection.Context)
            | _ ->
                let onState =
                    StreamNotify(fun changed _ ->
                        match pa_stream_get_state changed with
                        | 2 -> settled.Set()
                        | 3 ->
                            match PulseStatus.ofCode (pa_context_errno (pa_stream_get_context changed)) with
                            | Some Killed -> connection.Notify StreamKilled
                            | Some status -> connection.Notify(StreamFailed status)
                            | None -> connection.Notify(StreamFailed Internal)

                            settled.Set()
                        | 4 ->
                            connection.Notify StreamTerminated
                            settled.Set()
                        | _ -> ())

                let onWrite = StreamRequest(fun played requested _ -> serve fill channels played requested)
                let onUnderflow = StreamNotify(fun _ _ -> connection.Notify StreamUnderflow)
                let onMoved = StreamNotify(fun moved _ -> connection.Notify(StreamMoved(textOf (pa_stream_get_device_name moved))))

                let onSuspended =
                    StreamNotify(fun suspended _ ->
                        match pa_stream_is_suspended suspended with
                        | 0 -> connection.Notify StreamResumed
                        | _ -> connection.Notify StreamSuspended)

                let connected =
                    locked connection (fun () ->
                        pa_stream_set_state_callback (stream, Marshal.GetFunctionPointerForDelegate<StreamNotify> onState, 0n)
                        pa_stream_set_underflow_callback (stream, Marshal.GetFunctionPointerForDelegate<StreamNotify> onUnderflow, 0n)
                        pa_stream_set_moved_callback (stream, Marshal.GetFunctionPointerForDelegate<StreamNotify> onMoved, 0n)
                        pa_stream_set_suspended_callback (stream, Marshal.GetFunctionPointerForDelegate<StreamNotify> onSuspended, 0n)
                        pa_stream_set_write_callback (stream, Marshal.GetFunctionPointerForDelegate<StreamRequest> onWrite, 0n)

                        match pa_stream_connect_playback (stream, 0n, attributes, flags, 0n, 0n) with
                        | 0 -> Ok()
                        | _ -> Error(failedWith OpenStream connection.Context))

                Marshal.FreeHGlobal attributes
                let holds = box [| box onState; box onWrite; box onUnderflow; box onMoved; box onSuspended |]

                let discard failure =
                    locked connection (fun () ->
                        pa_stream_set_state_callback (stream, 0n, 0n)
                        pa_stream_set_write_callback (stream, 0n, 0n)
                        pa_stream_disconnect stream |> ignore
                        pa_stream_unref stream)

                    Error failure

                match connected, settled.Wait waitMilliseconds with
                | Error failure, _ -> discard failure
                | Ok(), false -> discard { FailedCall = OpenStream; Outcome = NoAnswer }
                | Ok(), true ->
                    locked connection (fun () ->
                        match pa_stream_get_state stream with
                        | 2 ->
                            let granted = pa_stream_get_sample_spec stream
                            let given = pa_stream_get_buffer_attr stream

                            Ok
                                {
                                    Stream = stream
                                    StreamDevice = textOf (pa_stream_get_device_name stream)
                                    SpecRate = Marshal.ReadInt32(granted, 4)
                                    SpecChannels = int (Marshal.ReadByte(granted, 8))
                                    StreamGranted =
                                        {
                                            MaxLength = Marshal.ReadInt32(given, 0)
                                            TargetLength = Marshal.ReadInt32(given, 4)
                                            PreBuffer = Marshal.ReadInt32(given, 8)
                                            MinRequest = Marshal.ReadInt32(given, 12)
                                        }
                                    Holds = holds
                                }
                        | _ ->
                            pa_stream_set_state_callback (stream, 0n, 0n)
                            pa_stream_set_write_callback (stream, 0n, 0n)
                            let failure = failedWith OpenStream connection.Context
                            pa_stream_unref stream
                            Error failure))

    /// <summary>
    /// Silences and releases a stream: with the main loop's lock held no callback is running, and none is set when the lock is let go.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="stream">The stream.</param>
    /// <returns>Unit, or the failure of the disconnection.</returns>
    let private closePlayback connection stream =
        guarded CloseStream (fun () ->
            locked connection (fun () ->
                pa_stream_set_write_callback (stream, 0n, 0n)
                pa_stream_set_state_callback (stream, 0n, 0n)
                pa_stream_set_underflow_callback (stream, 0n, 0n)
                pa_stream_set_moved_callback (stream, 0n, 0n)
                pa_stream_set_suspended_callback (stream, 0n, 0n)
                let disconnected = pa_stream_disconnect stream
                let failure = failedWith CloseStream connection.Context
                pa_stream_unref stream

                match disconnected with
                | 0 -> Ok()
                | _ -> Error failure))

    /// <summary>
    /// Disconnects the context and ends the main loop.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <returns>Unit, or the failure.</returns>
    let private disconnectServer connection =
        guarded Disconnect (fun () ->
            teardown connection.Loop connection.Context
            Ok())

    /// <summary>
    /// Reads what the server says of its default sink for describing the output, opening no stream.
    /// </summary>
    /// <returns>What the server says, nothing when it has no default sink, or the failure.</returns>
    /// <remarks>The connection is disconnected and its main loop freed after the read.</remarks>
    let describeServer () =
        guarded ReadSink (fun () ->
            match connectServer ignore with
            | Error failure -> Error failure
            | Ok connection ->
                let reading =
                    readServerInfo connection
                    |> Result.bind (fun server -> readSinkDetails connection server.DefaultSinkName)

                disconnectServer connection |> ignore
                reading)

    /// <summary>
    /// Reads the latency the library computes for a stream, while the device still holds the stream.
    /// </summary>
    /// <param name="connection">The connection.</param>
    /// <param name="stream">The stream.</param>
    /// <param name="holds">Says whether the device still holds the stream; asked with the main loop's lock held, where no release can run.</param>
    /// <returns>What the server said, or the failure.</returns>
    /// <remarks>
    /// The library answers that it has no data until the server has sent the stream's first timing information, which is `NoTimingYet`, not a failure. A latency the library marks negative is given as a negative number.
    /// </remarks>
    let private readLatency connection stream holds =
        guarded ReadLatency (fun () ->
            locked connection (fun () ->
                match holds () with
                | false -> Ok StreamReleased
                | true ->
                    let mutable microseconds = 0UL
                    let mutable negative = 0

                    match pa_stream_get_latency (stream.Stream, &microseconds, &negative) with
                    | 0 ->
                        match negative with
                        | 0 -> Ok(Microseconds(int64 (min microseconds 4611686018427387903UL)))
                        | _ -> Ok(Microseconds(-(int64 (min microseconds 4611686018427387903UL))))
                    | _ ->
                        match PulseStatus.ofCode (pa_context_errno connection.Context) with
                        | Some NoData -> Ok NoTimingYet
                        | Some status -> Error { FailedCall = ReadLatency; Outcome = Returned status }
                        | None -> Error { FailedCall = ReadLatency; Outcome = Unreadable "the call failed and the context reports no error" }))

    let calls =
        {
            ConnectServer = connectServer
            ReadServerInfo = readServerInfo
            ReadSinkInfo = readSinkInfo
            OpenPlayback =
                fun connection ask pull ->
                    openPlayback connection ask (fun address samples -> pull.Fill(Span<float32>(address.ToPointer(), samples)))
            ClosePlayback = closePlayback
            DisconnectServer = disconnectServer
            ReadStreamLatency = readLatency
            Urgency = UrgencySystem.urgency
        }
