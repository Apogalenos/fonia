namespace Fonia.Device.Linux

open System
open System.Runtime.InteropServices

module AlsaSystem =

    [<Literal>]
    let private library = "libasound.so.2"

    [<DllImport(library)>]
    extern int snd_pcm_open(nativeint& pcm, string name, int stream, int mode)

    [<DllImport(library)>]
    extern int snd_pcm_close(nativeint pcm)

    [<DllImport(library)>]
    extern int snd_pcm_prepare(nativeint pcm)

    [<DllImport(library)>]
    extern int snd_pcm_drop(nativeint pcm)

    [<DllImport(library)>]
    extern int64 snd_pcm_writei(nativeint pcm, nativeint buffer, unativeint frames)

    [<DllImport(library)>]
    extern int snd_pcm_recover(nativeint pcm, int error, int silent)

    [<DllImport(library)>]
    extern int snd_pcm_delay(nativeint pcm, int64& frames)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_malloc(nativeint& parameters)

    [<DllImport(library)>]
    extern void snd_pcm_hw_params_free(nativeint parameters)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_any(nativeint pcm, nativeint parameters)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_get_rate_min(nativeint parameters, uint32& value, int& direction)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_get_rate_max(nativeint parameters, uint32& value, int& direction)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_get_channels_max(nativeint parameters, uint32& value)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_access(nativeint pcm, nativeint parameters, int access)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_format(nativeint pcm, nativeint parameters, int format)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_channels(nativeint pcm, nativeint parameters, uint32 channels)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_rate_near(nativeint pcm, nativeint parameters, uint32& rate, int& direction)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_period_size_near(nativeint pcm, nativeint parameters, uint64& frames, int& direction)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_set_buffer_size_near(nativeint pcm, nativeint parameters, uint64& frames)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params(nativeint pcm, nativeint parameters)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_get_period_size(nativeint parameters, uint64& frames, int& direction)

    [<DllImport(library)>]
    extern int snd_pcm_hw_params_get_buffer_size(nativeint parameters, uint64& frames)

    let private playback = 0

    let private interleaved = 3

    let private float32le = 14

    /// <summary>
    /// The failure of a call that answered a negative number.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <param name="code">The number.</param>
    /// <returns>The failure.</returns>
    let private failed call code =
        match AlsaStatus.ofCode code with
        | Some status -> { FailedAlsaCall = call; AlsaOutcome = AlsaReturned status }
        | None -> { FailedAlsaCall = call; AlsaOutcome = AlsaReturned(UnrecognisedError code) }

    /// <summary>
    /// Runs a call that needs the library, turning an absent library or a missing entry into a typed failure.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="body">What to do.</param>
    /// <returns>What the body returned, or the failure.</returns>
    let private guarded call body =
        let mutable handle = 0n

        match NativeLibrary.TryLoad(library, &handle) with
        | false -> Error { FailedAlsaCall = call; AlsaOutcome = AlsaLibraryAbsent library }
        | true ->
            NativeLibrary.Free handle

            try
                body ()
            with
            | :? DllNotFoundException -> Error { FailedAlsaCall = call; AlsaOutcome = AlsaLibraryAbsent library }
            | :? EntryPointNotFoundException -> Error { FailedAlsaCall = call; AlsaOutcome = AlsaLibraryAbsent library }

    /// <summary>
    /// Opens a device by name for playback in blocking mode and runs a body on it, closing it afterwards unless the body keeps it.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="name">The device.</param>
    /// <param name="body">What to do with the open device; it answers a result and whether the device stays open.</param>
    /// <returns>What the body answered, or the failure of the opening.</returns>
    let private withDevice call name body =
        let mutable pcm = 0n

        match snd_pcm_open (&pcm, name, playback, 0) with
        | code when code < 0 -> Error(failed call code)
        | _ ->
            match body pcm with
            | Ok(value, true) -> Ok value
            | Ok(value, false) ->
                snd_pcm_close pcm |> ignore
                Ok value
            | Error failure ->
                snd_pcm_close pcm |> ignore
                Error failure

    /// <summary>
    /// Runs a body on freshly allocated hardware parameters and frees them.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="body">What to do.</param>
    /// <returns>What the body answered, or the failure of the allocation.</returns>
    let private withParameters call body =
        let mutable parameters = 0n

        match snd_pcm_hw_params_malloc &parameters with
        | code when code < 0 -> Error(failed call code)
        | _ ->
            let answer = body parameters
            snd_pcm_hw_params_free parameters
            answer

    /// <summary>
    /// Opens a device, reads what it takes and closes it.
    /// </summary>
    /// <param name="name">The device.</param>
    /// <returns>What it takes, or the failure.</returns>
    let private probe name =
        guarded ProbeDevice (fun () ->
            withDevice ProbeDevice name (fun pcm ->
                withParameters SetParameters (fun parameters ->
                    match snd_pcm_hw_params_any (pcm, parameters) with
                    | code when code < 0 -> Error(failed SetParameters code)
                    | _ ->
                        let mutable lowest = 0u
                        let mutable highest = 0u
                        let mutable channels = 0u
                        let mutable direction = 0
                        let gotLowest = snd_pcm_hw_params_get_rate_min (parameters, &lowest, &direction)
                        let gotHighest = snd_pcm_hw_params_get_rate_max (parameters, &highest, &direction)
                        let gotChannels = snd_pcm_hw_params_get_channels_max (parameters, &channels)

                        match min gotLowest (min gotHighest gotChannels) with
                        | code when code < 0 -> Error(failed SetParameters code)
                        | _ ->
                            Ok(
                                {
                                    LowestRate = int (min lowest 2000000000u)
                                    HighestRate = int (min highest 2000000000u)
                                    MostChannels = int (min channels 2000000000u)
                                },
                                false
                            ))))

    /// <summary>
    /// Sets the hardware parameters of an open device and reads back what it gave.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <param name="ask">What is asked.</param>
    /// <returns>What the device gave, or the failure.</returns>
    let private configure pcm ask =
        withParameters SetParameters (fun parameters ->
            let mutable rate = uint32 ask.PcmRate
            let mutable period = uint64 (defaultArg ask.PeriodAsked 0)
            let mutable buffer = uint64 (defaultArg ask.BufferAsked 0)
            let mutable direction = 0

            let answers =
                [ snd_pcm_hw_params_any (pcm, parameters)
                  snd_pcm_hw_params_set_access (pcm, parameters, interleaved)
                  snd_pcm_hw_params_set_format (pcm, parameters, float32le)
                  snd_pcm_hw_params_set_channels (pcm, parameters, uint32 ask.PcmChannels)
                  snd_pcm_hw_params_set_rate_near (pcm, parameters, &rate, &direction)
                  (match ask.PeriodAsked with
                   | Some _ -> snd_pcm_hw_params_set_period_size_near (pcm, parameters, &period, &direction)
                   | None -> 0)
                  (match ask.BufferAsked with
                   | Some _ -> snd_pcm_hw_params_set_buffer_size_near (pcm, parameters, &buffer)
                   | None -> 0)
                  snd_pcm_hw_params (pcm, parameters) ]

            let firstFailure = answers |> List.tryFind (fun code -> code < 0)

            match firstFailure with
            | Some code -> Error(failed SetParameters code)
            | None ->
                snd_pcm_hw_params_get_period_size (parameters, &period, &direction) |> ignore
                snd_pcm_hw_params_get_buffer_size (parameters, &buffer) |> ignore

                match snd_pcm_prepare pcm with
                | code when code < 0 -> Error(failed SetParameters code)
                | _ ->
                    Ok(
                        {
                            Pcm = pcm
                            PcmRateGiven = int rate
                            PcmChannelsGiven = ask.PcmChannels
                            PeriodGiven = int period
                            BufferGiven = int buffer
                        },
                        true
                    ))

    /// <summary>
    /// Opens a device by name, sets float32 interleaved at the rate and channels asked, and prepares it.
    /// </summary>
    /// <param name="name">The device.</param>
    /// <param name="ask">What is asked.</param>
    /// <returns>The open device and what it gave, or the failure.</returns>
    let private openPcm name ask =
        guarded OpenPcm (fun () -> withDevice OpenPcm name (fun pcm -> configure pcm ask))

    /// <summary>
    /// Writes frames from an address.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <param name="address">The first frame.</param>
    /// <param name="frames">The frames to write.</param>
    /// <returns>The frames written, or a negative errno.</returns>
    let private write pcm address frames =
        int (snd_pcm_writei (pcm, address, unativeint frames))

    /// <summary>
    /// Recovers a device after a write failed with an errno.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <param name="error">The errno the write answered.</param>
    /// <returns>Zero, or a negative errno.</returns>
    let private recover pcm error = snd_pcm_recover (pcm, error, 1)

    /// <summary>
    /// The frames between the last one written and the one the speaker is playing.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <returns>The frames, or a negative errno.</returns>
    /// <remarks>The library has the delay as a signed number that may be negative after an underrun; it is given as it is, and a figure that is not positive is not reported as a latency. A value beyond the range of an int is held to it.</remarks>
    let private delay pcm =
        let mutable frames = 0L

        match snd_pcm_delay (pcm, &frames) with
        | code when code < 0 -> code
        | _ -> int (max -2147483647L (min 2147483647L frames))

    /// <summary>
    /// Drops what a device holds.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <returns>Unit, or the failure.</returns>
    let private drop pcm =
        guarded DropPcm (fun () ->
            match snd_pcm_drop pcm with
            | code when code < 0 -> Error(failed DropPcm code)
            | _ -> Ok())

    /// <summary>
    /// Closes a device.
    /// </summary>
    /// <param name="pcm">The device.</param>
    /// <returns>Unit, or the failure.</returns>
    let private close pcm =
        guarded ClosePcm (fun () ->
            match snd_pcm_close pcm with
            | code when code < 0 -> Error(failed ClosePcm code)
            | _ -> Ok())

    let calls =
        {
            Probe = probe
            Open = openPcm
            Write = write
            Recover = recover
            Delay = delay
            Drop = drop
            Close = close
            Urgency = UrgencySystem.urgency
        }
