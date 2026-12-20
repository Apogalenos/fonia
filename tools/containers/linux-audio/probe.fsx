open System
open System.Runtime.InteropServices
open System.Threading

[<Literal>]
let pulse = "libpulse.so.0"

[<Literal>]
let alsa = "libasound.so.2"

/// <summary>The shape of the context's state callback of the PulseAudio client library: the context and the user data.</summary>
type NotifyCallback = delegate of nativeint * nativeint -> unit
/// <summary>The shape of the callback of a server information request: the context, the information and the user data.</summary>
type ServerInfoCallback = delegate of nativeint * nativeint * nativeint -> unit
/// <summary>The shape of the callback of a sink information request: the context, the information, the end-of-list flag and the user data.</summary>
type SinkInfoCallback = delegate of nativeint * nativeint * int * nativeint -> unit
/// <summary>The shape of a stream's notification callback: the stream and the user data.</summary>
type StreamNotifyCallback = delegate of nativeint * nativeint -> unit

[<DllImport(pulse)>]
extern nativeint pa_get_library_version()

[<DllImport(pulse)>]
extern nativeint pa_threaded_mainloop_new()

[<DllImport(pulse)>]
extern nativeint pa_threaded_mainloop_get_api(nativeint loop)

[<DllImport(pulse)>]
extern int pa_threaded_mainloop_start(nativeint loop)

[<DllImport(pulse)>]
extern void pa_threaded_mainloop_stop(nativeint loop)

[<DllImport(pulse)>]
extern void pa_threaded_mainloop_free(nativeint loop)

[<DllImport(pulse)>]
extern void pa_threaded_mainloop_lock(nativeint loop)

[<DllImport(pulse)>]
extern void pa_threaded_mainloop_unlock(nativeint loop)

[<DllImport(pulse)>]
extern nativeint pa_context_new(nativeint api, nativeint name)

[<DllImport(pulse)>]
extern void pa_context_set_state_callback(nativeint context, nativeint callback, nativeint data)

[<DllImport(pulse)>]
extern int pa_context_connect(nativeint context, nativeint server, int flags, nativeint spawn)

[<DllImport(pulse)>]
extern int pa_context_get_state(nativeint context)

[<DllImport(pulse)>]
extern int pa_context_errno(nativeint context)

[<DllImport(pulse)>]
extern uint32 pa_context_get_protocol_version(nativeint context)

[<DllImport(pulse)>]
extern uint32 pa_context_get_server_protocol_version(nativeint context)

[<DllImport(pulse)>]
extern nativeint pa_context_get_server_info(nativeint context, nativeint callback, nativeint data)

[<DllImport(pulse)>]
extern nativeint pa_context_get_sink_info_by_name(nativeint context, nativeint name, nativeint callback, nativeint data)

[<DllImport(pulse)>]
extern void pa_context_disconnect(nativeint context)

[<DllImport(pulse)>]
extern void pa_context_unref(nativeint context)

[<DllImport(pulse)>]
extern void pa_operation_unref(nativeint operation)

[<DllImport(pulse)>]
extern nativeint pa_strerror(int error)

[<DllImport(pulse)>]
extern nativeint pa_stream_new(nativeint context, nativeint name, nativeint spec, nativeint map)

[<DllImport(pulse)>]
extern void pa_stream_set_state_callback(nativeint stream, nativeint callback, nativeint data)

[<DllImport(pulse)>]
extern int pa_stream_connect_playback(nativeint stream, nativeint device, nativeint attributes, int flags, nativeint volume, nativeint sync)

[<DllImport(pulse)>]
extern int pa_stream_get_state(nativeint stream)

[<DllImport(pulse)>]
extern nativeint pa_stream_get_buffer_attr(nativeint stream)

[<DllImport(pulse)>]
extern nativeint pa_stream_get_sample_spec(nativeint stream)

[<DllImport(pulse)>]
extern nativeint pa_stream_get_device_name(nativeint stream)

[<DllImport(pulse)>]
extern int pa_stream_is_corked(nativeint stream)

[<DllImport(pulse)>]
extern int pa_stream_disconnect(nativeint stream)

[<DllImport(pulse)>]
extern void pa_stream_unref(nativeint stream)

[<DllImport(alsa)>]
extern nativeint snd_asoundlib_version()

[<DllImport(alsa)>]
extern int snd_pcm_open(nativeint& pcm, string name, int stream, int mode)

[<DllImport(alsa)>]
extern int snd_pcm_close(nativeint pcm)

[<DllImport(alsa)>]
extern nativeint snd_strerror(int error)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_malloc(nativeint& parameters)

[<DllImport(alsa)>]
extern void snd_pcm_hw_params_free(nativeint parameters)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_any(nativeint pcm, nativeint parameters)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_rate_min(nativeint parameters, uint32& value, int& direction)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_rate_max(nativeint parameters, uint32& value, int& direction)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_channels_min(nativeint parameters, uint32& value)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_channels_max(nativeint parameters, uint32& value)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_test_format(nativeint pcm, nativeint parameters, int format)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_access(nativeint pcm, nativeint parameters, int access)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_format(nativeint pcm, nativeint parameters, int format)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_channels(nativeint pcm, nativeint parameters, uint32 channels)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_rate_near(nativeint pcm, nativeint parameters, uint32& rate, int& direction)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_period_size_near(nativeint pcm, nativeint parameters, uint64& frames, int& direction)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_set_buffer_size_near(nativeint pcm, nativeint parameters, uint64& frames)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params(nativeint pcm, nativeint parameters)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_period_size(nativeint parameters, uint64& frames, int& direction)

[<DllImport(alsa)>]
extern int snd_pcm_hw_params_get_buffer_size(nativeint parameters, uint64& frames)

/// <summary>Reads a zero-terminated UTF-8 string a library owns.</summary>
/// <param name="pointer">The address, or zero.</param>
/// <returns>The text, or "(null)".</returns>
let text pointer =
    match pointer with
    | 0n -> "(null)"
    | _ -> Marshal.PtrToStringUTF8 pointer

/// <summary>The name of a PulseAudio sample format.</summary>
/// <param name="code">The enumeration's value.</param>
/// <returns>The name.</returns>
let formatName code =
    match code with
    | 0 -> "U8"
    | 3 -> "S16LE"
    | 5 -> "FLOAT32LE"
    | 7 -> "S32LE"
    | other -> $"format {other}"

/// <summary>Prints a PulseAudio sample specification at an address.</summary>
/// <param name="pointer">The address of the specification: format, rate, channels.</param>
/// <returns>The line.</returns>
let spec pointer =
    $"{formatName (Marshal.ReadInt32(pointer, 0))} {Marshal.ReadInt32(pointer, 4)} Hz {Marshal.ReadByte(pointer, 8)} channels"

/// <summary>Prints the five buffer attributes at an address.</summary>
/// <param name="pointer">The address of the structure of five unsigned 32-bit numbers.</param>
/// <returns>The line.</returns>
let attributes pointer =
    let field index = uint32 (Marshal.ReadInt32(pointer, index * 4))

    $"maxlength {field 0} tlength {field 1} prebuf {field 2} minreq {field 3} fragsize {field 4} (bytes; 4294967295 is unset)"

/// <summary>Runs a body holding the main loop's lock.</summary>
/// <param name="loop">The main loop.</param>
/// <param name="body">What to do.</param>
/// <returns>What the body returned.</returns>
let locked loop body =
    pa_threaded_mainloop_lock loop

    try
        body ()
    finally
        pa_threaded_mainloop_unlock loop

/// <summary>Probes the PulseAudio client interface against whatever server answers.</summary>
/// <returns>Unit; prints what the server reports.</returns>
let probePulse () =
    printfn "libpulse version %s" (text (pa_get_library_version ()))
    let loop = pa_threaded_mainloop_new ()
    let ready = new ManualResetEventSlim(false)
    let failed = ref false
    let context = pa_context_new (pa_threaded_mainloop_get_api loop, Marshal.StringToCoTaskMemUTF8 "fonia-probe")

    let onState =
        NotifyCallback(fun ctx _ ->
            match pa_context_get_state ctx with
            | 4 -> ready.Set()
            | 5
            | 6 ->
                failed.Value <- true
                ready.Set()
            | _ -> ())

    pa_context_set_state_callback (context, Marshal.GetFunctionPointerForDelegate onState, 0n)
    pa_threaded_mainloop_lock loop
    let connected = pa_context_connect (context, 0n, 0, 0n)
    pa_threaded_mainloop_unlock loop
    printfn "connect returned %d" connected
    pa_threaded_mainloop_start loop |> ignore

    match ready.Wait 5000, failed.Value with
    | true, false ->
        printfn "protocol versions: client %d server %d" (pa_context_get_protocol_version context) (pa_context_get_server_protocol_version context)
        let sinkName = ref 0n
        let got = new ManualResetEventSlim(false)

        let onServer =
            ServerInfoCallback(fun _ info _ ->
                printfn "server name %s version %s" (text (Marshal.ReadIntPtr(info, 24))) (text (Marshal.ReadIntPtr(info, 16)))
                printfn "server user %s host %s" (text (Marshal.ReadIntPtr(info, 0))) (text (Marshal.ReadIntPtr(info, 8)))
                printfn "server default sample specification: %s" (spec (info + 32n))
                printfn "default sink %s default source %s" (text (Marshal.ReadIntPtr(info, 48))) (text (Marshal.ReadIntPtr(info, 56)))
                sinkName.Value <- Marshal.StringToCoTaskMemUTF8(text (Marshal.ReadIntPtr(info, 48)))
                got.Set())

        locked loop (fun () -> pa_operation_unref (pa_context_get_server_info (context, Marshal.GetFunctionPointerForDelegate onServer, 0n)))
        got.Wait 5000 |> ignore
        let sinkGot = new ManualResetEventSlim(false)

        let onSink =
            SinkInfoCallback(fun _ info eol _ ->
                match eol with
                | 0 ->
                    printfn "sink %s: %s" (text (Marshal.ReadIntPtr(info, 0))) (text (Marshal.ReadIntPtr(info, 16)))
                    printfn "sink sample specification: %s" (spec (info + 24n))
                    printfn "sink channel map channels %d" (Marshal.ReadByte(info, 36))
                    printfn "sink monitor source %s" (text (Marshal.ReadIntPtr(info, 312)))
                    printfn "sink latency %d us, configured latency %d us" (Marshal.ReadInt64(info, 320)) (Marshal.ReadInt64(info, 352))
                    printfn "sink driver %s flags 0x%x state %d" (text (Marshal.ReadIntPtr(info, 328))) (Marshal.ReadInt32(info, 336)) (Marshal.ReadInt32(info, 364))
                    printfn "sink volume channels %d first value %d (65536 is 100 per cent) mute %d" (Marshal.ReadByte(info, 172)) (Marshal.ReadInt32(info, 176)) (Marshal.ReadInt32(info, 304))
                | _ -> sinkGot.Set())

        locked loop (fun () -> pa_operation_unref (pa_context_get_sink_info_by_name (context, sinkName.Value, Marshal.GetFunctionPointerForDelegate onSink, 0n)))
        sinkGot.Wait 5000 |> ignore

        let probeStream label rate attributesRequested flags =
            let sampleSpec = Marshal.AllocHGlobal 12
            Marshal.WriteInt32(sampleSpec, 0, 5)
            Marshal.WriteInt32(sampleSpec, 4, rate)
            Marshal.WriteByte(sampleSpec, 8, 2uy)
            let stateChanged = new ManualResetEventSlim(false)

            let onStream =
                StreamNotifyCallback(fun stream _ ->
                    match pa_stream_get_state stream with
                    | 2
                    | 3
                    | 4 -> stateChanged.Set()
                    | _ -> ())

            let stream = locked loop (fun () -> pa_stream_new (context, Marshal.StringToCoTaskMemUTF8 "fonia-probe-stream", sampleSpec, 0n))
            locked loop (fun () -> pa_stream_set_state_callback (stream, Marshal.GetFunctionPointerForDelegate onStream, 0n))
            let requested = Marshal.AllocHGlobal 20
            attributesRequested |> List.iteri (fun index value -> Marshal.WriteInt32(requested, index * 4, value))
            let connect = locked loop (fun () -> pa_stream_connect_playback (stream, 0n, requested, flags, 0n, 0n))
            printfn "[%s] connect_playback returned %d; waiting for the stream" label connect
            stateChanged.Wait 5000 |> ignore

            locked loop (fun () ->
                match pa_stream_get_state stream with
                | 2 ->
                    printfn "[%s] stream state 2, device %s, corked %d" label (text (pa_stream_get_device_name stream)) (pa_stream_is_corked stream)
                    printfn "[%s] stream sample specification: %s" label (spec (pa_stream_get_sample_spec stream))
                    printfn "[%s] requested attributes: %s" label (attributes requested)
                    printfn "[%s] granted attributes:   %s" label (attributes (pa_stream_get_buffer_attr stream))
                | state -> printfn "[%s] stream state %d, context error %d: %s" label state (pa_context_errno context) (text (pa_strerror (pa_context_errno context)))

                pa_stream_disconnect stream |> ignore
                pa_stream_unref stream)

        probeStream "defaults, 48000 Hz, corked" 48000 [ -1; -1; -1; -1; -1 ] 0x1
        probeStream "defaults, 44100 Hz, corked" 44100 [ -1; -1; -1; -1; -1 ] 0x1
        probeStream "20 ms target, adjust latency, 48000 Hz, corked" 48000 [ -1; 7680; -1; 960; -1 ] (0x1 ||| 0x2000)
        probeStream "20 ms target, no adjust, 48000 Hz, corked" 48000 [ -1; 7680; -1; 960; -1 ] 0x1
        probeStream "fix rate and format, 96000 Hz asked, corked" 96000 [ -1; -1; -1; -1; -1 ] (0x1 ||| 0x80 ||| 0x40 ||| 0x100)
    | _, _ ->
        let code = pa_context_errno context
        printfn "no server: context error %d: %s" code (text (pa_strerror code))

    locked loop (fun () -> pa_context_disconnect context)
    pa_threaded_mainloop_stop loop
    pa_context_unref context
    pa_threaded_mainloop_free loop

/// <summary>The message of an ALSA return value.</summary>
/// <param name="code">The value: negative for an error, otherwise success.</param>
/// <returns>The text.</returns>
let alsaMessage code =
    match code < 0 with
    | true -> $"{code}: {text (snd_strerror code)}"
    | false -> $"{code}: success"

/// <summary>Probes one ALSA device by name: what it accepts and what it grants for a request.</summary>
/// <param name="name">The device name.</param>
/// <returns>Unit; prints.</returns>
let probeAlsa name =
    let mutable pcm = 0n
    let opened = snd_pcm_open (&pcm, name, 0, 0)
    printfn "[alsa %s] open: %s" name (alsaMessage opened)

    match opened with
    | 0 ->
        let mutable parameters = 0n
        snd_pcm_hw_params_malloc &parameters |> ignore
        printfn "[alsa %s] hw_params_any: %s" name (alsaMessage (snd_pcm_hw_params_any (pcm, parameters)))
        let mutable low = 0u
        let mutable high = 0u
        let mutable direction = 0
        snd_pcm_hw_params_get_rate_min (parameters, &low, &direction) |> ignore
        snd_pcm_hw_params_get_rate_max (parameters, &high, &direction) |> ignore
        printfn "[alsa %s] rates %d to %d" name low high
        snd_pcm_hw_params_get_channels_min (parameters, &low) |> ignore
        snd_pcm_hw_params_get_channels_max (parameters, &high) |> ignore
        printfn "[alsa %s] channels %d to %d" name low high
        printfn "[alsa %s] test FLOAT_LE (14): %s; S16_LE (2): %s; S32_LE (10): %s" name (alsaMessage (snd_pcm_hw_params_test_format (pcm, parameters, 14))) (alsaMessage (snd_pcm_hw_params_test_format (pcm, parameters, 2))) (alsaMessage (snd_pcm_hw_params_test_format (pcm, parameters, 10)))
        printfn "[alsa %s] set access interleaved: %s" name (alsaMessage (snd_pcm_hw_params_set_access (pcm, parameters, 3)))
        printfn "[alsa %s] set format FLOAT_LE: %s" name (alsaMessage (snd_pcm_hw_params_set_format (pcm, parameters, 14)))
        printfn "[alsa %s] set channels 2: %s" name (alsaMessage (snd_pcm_hw_params_set_channels (pcm, parameters, 2u)))
        let mutable rate = 48000u
        printfn "[alsa %s] set rate near 48000: %s, granted %d" name (alsaMessage (snd_pcm_hw_params_set_rate_near (pcm, parameters, &rate, &direction))) rate
        let mutable period = 480UL
        printfn "[alsa %s] set period near 480: %s, granted %d" name (alsaMessage (snd_pcm_hw_params_set_period_size_near (pcm, parameters, &period, &direction))) period
        let mutable buffer = 1920UL
        printfn "[alsa %s] set buffer near 1920: %s, granted %d" name (alsaMessage (snd_pcm_hw_params_set_buffer_size_near (pcm, parameters, &buffer))) buffer
        printfn "[alsa %s] hw_params: %s" name (alsaMessage (snd_pcm_hw_params (pcm, parameters)))
        snd_pcm_hw_params_get_period_size (parameters, &period, &direction) |> ignore
        snd_pcm_hw_params_get_buffer_size (parameters, &buffer) |> ignore
        printfn "[alsa %s] final period %d frames, buffer %d frames" name period buffer
        snd_pcm_hw_params_free parameters
        snd_pcm_close pcm |> ignore
    | _ -> ()

printfn "=== probe of the PulseAudio client interface ==="
probePulse ()
printfn "=== probe of ALSA ==="
printfn "libasound version %s" (text (snd_asoundlib_version ()))

for name in fsi.CommandLineArgs |> Array.skip 1 do
    probeAlsa name
