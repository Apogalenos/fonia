module Fonia.WindowsKit.Probe

open System
open System.Runtime.InteropServices
open Fonia.Device.Windows
open Fonia.Output

/// <summary>
/// The shape of IAudioClient3::GetSharedModeEnginePeriod: the format and the four pointers that receive the default, fundamental, minimum and maximum periods in frames.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfSharedModePeriod = delegate of nativeint * nativeint * nativeint * nativeint * nativeint * nativeint -> int

module Native =

    [<DllImport("ole32.dll")>]
    extern int PropVariantClear(nativeint value)

/// <summary>
/// Prints one line of the probe: what was read, and what the plan recalled it would be, with the verdict.
/// </summary>
/// <param name="label">What was read.</param>
/// <param name="value">What the system answered.</param>
/// <param name="expectation">What was recalled, as text.</param>
/// <param name="agrees">Whether the answer agrees with it.</param>
let report label value expectation agrees =
    let verdict =
        match agrees with
        | true -> "as recalled"
        | false -> "DIFFERS"

    printfn "%-44s %-60s [%s; recalled: %s]" label value verdict expectation

/// <summary>
/// Prints a line that has no recalled value to compare with.
/// </summary>
/// <param name="label">What was read.</param>
/// <param name="value">What the system answered.</param>
let note label value = printfn "%-44s %s" label value

/// <summary>
/// Runs a function over a block of zeroed native memory and frees it after.
/// </summary>
/// <param name="size">The bytes.</param>
/// <param name="work">What is done with the block's address.</param>
/// <returns>What the work returns.</returns>
let withCells size work =
    let memory = Marshal.AllocHGlobal(max 16 size)

    try
        for index in 0 .. max 16 size - 1 do
            Marshal.WriteByte(memory, index, 0uy)

        work memory
    finally
        Marshal.FreeHGlobal memory

/// <summary>
/// Runs a function over a block of native memory holding bytes and frees it after.
/// </summary>
/// <param name="bytes">The bytes.</param>
/// <param name="work">What is done with the block's address.</param>
/// <returns>What the work returns.</returns>
let withBytes bytes work =
    withCells (Array.length bytes) (fun memory ->
        bytes |> Array.iteri (fun index value -> Marshal.WriteByte(memory, index, value))
        work memory)

/// <summary>
/// The text that says what a code is.
/// </summary>
/// <param name="code">The code.</param>
/// <returns>The code in decimal and hexadecimal and the name this list gives it.</returns>
let describe code =
    let name =
        match Hresult.ofCode code with
        | Some named -> sprintf "%A" named
        | None -> "S_OK"

    $"code {code} (0x{code:X8}) {name}"

/// <summary>
/// Prints a call's code and says whether the probe may go on.
/// </summary>
/// <param name="what">The call.</param>
/// <param name="code">The code it returned.</param>
/// <returns>Unit for a success, or the text that stops the probe.</returns>
let succeeded what code =
    note what (describe code)

    match Hresult.isFailure code with
    | false -> Ok()
    | true -> Error $"STOP: {what} failed with {describe code}"

/// <summary>
/// Calls a method of an interface by its position in the table, with the pointer receiving one 8-byte answer.
/// </summary>
/// <param name="what">The call.</param>
/// <param name="instance">The interface pointer.</param>
/// <param name="position">The position in the table.</param>
/// <returns>The 8 bytes the method wrote, or the text that stops the probe.</returns>
let ask what instance position =
    withCells 8 (fun cell ->
        let call = Com.methodOf<CodeOfThisPointer> instance position
        succeeded what (call.Invoke(instance, cell)) |> Result.map (fun () -> Marshal.ReadInt64 cell))

/// <summary>
/// Reads the text and the layout of a mix format and prints each field.
/// </summary>
/// <param name="label">What the format is.</param>
/// <param name="pointer">The address of a WAVEFORMATEX.</param>
/// <returns>The parsed format, or the text that stops the probe.</returns>
let readFormat label pointer =
    let header = Marshal.PtrToStructure<WaveFormatEx> pointer
    let size = Marshal.SizeOf<WaveFormatEx>() + int header.ExtraSize
    let bytes = Array.zeroCreate<byte> size
    Marshal.Copy(pointer, bytes, 0, size)
    note $"{label}: raw bytes ({size})" (BitConverter.ToString bytes)
    note $"{label}: tag and cbSize" $"tag 0x{header.FormatTag:X4}, cbSize {header.ExtraSize}"

    match MixFormat.parse bytes with
    | Error fault -> Error $"STOP: the bytes of the {label} do not parse: %A{fault}"
    | Ok format ->
        report $"{label}: samples" $"%A{format.Samples}" "IeeeFloat" (format.Samples = IeeeFloat)
        note $"{label}: channels, rate" $"{format.Channels} channels at {format.Rate} Hz"
        report $"{label}: container and valid bits" $"{format.ContainerBits} and {format.ValidBits}" "32 and 32" (format.ContainerBits = 32 && format.ValidBits = 32)
        note $"{label}: channel mask" $"0x{format.ChannelMask:X}"
        Ok format

/// <summary>
/// Reads the friendly name of a device through its property store.
/// </summary>
/// <param name="device">The device pointer.</param>
let friendlyName device =
    withCells 8 (fun store ->
        let open' = Com.methodOf<CodeOfThisCountPointer> device Identifiers.Slots.deviceOpenPropertyStore
        let code = open'.Invoke(device, 0u, store)

        match Hresult.isFailure code with
        | true -> note "device: friendly name" $"OpenPropertyStore failed 0x{code:X8}"
        | false ->
            let properties = Marshal.ReadIntPtr store
            let key = Array.append (Identifiers.friendlyNameKey.ToByteArray()) (BitConverter.GetBytes 14u)

            withBytes key (fun keyAt ->
                withCells (Marshal.SizeOf<PropertyVariant>()) (fun value ->
                    let get = Com.methodOf<CodeOfThisTwoPointers> properties Identifiers.Slots.propertyStoreGetValue
                    let found = get.Invoke(properties, keyAt, value)
                    let shape = Marshal.PtrToStructure<PropertyVariant> value
                    let text = Marshal.PtrToStringUni shape.Pointer

                    match Hresult.isFailure found with
                    | true -> note "device: friendly name" $"GetValue failed 0x{found:X8}"
                    | false -> report "device: friendly name" $"vt {shape.Type}: {text}" "vt 31 (VT_LPWSTR) and a name" (shape.Type = 31us)

                    Native.PropVariantClear value |> ignore))

            Com.release properties)

/// <summary>
/// Reads the three things the plan recalls about the client: the periods, and what initialising it in shared event-driven mode grants for a buffer duration.
/// </summary>
/// <param name="device">The device pointer.</param>
/// <param name="format">The mix format as parsed.</param>
/// <param name="duration">The buffer duration to ask for, in units of a hundred nanoseconds.</param>
/// <param name="label">What this initialisation is called.</param>
/// <returns>Unit, or the text that stops the probe.</returns>
let initialised device format duration label =
    withBytes (Identifiers.audioClientInterface.ToByteArray()) (fun iid ->
        withCells 8 (fun cell ->
            let activate = Com.methodOf<CodeOfActivation> device Identifiers.Slots.deviceActivate

            succeeded $"{label}: Activate(IAudioClient)" (activate.Invoke(device, iid, Identifiers.AllContexts, 0n, cell))
            |> Result.bind (fun () ->
                let client = Marshal.ReadIntPtr cell

                let result =
                    withBytes (MixFormat.toBytes format) (fun bytes ->
                        let start = Com.methodOf<CodeOfInitialisation> client Identifiers.Slots.clientInitialize
                        let code = start.Invoke(client, Identifiers.SharedMode, uint32 Identifiers.EventCallbackFlag, duration, 0L, bytes, 0n)
                        let verdict = succeeded $"{label}: Initialize(shared, event callback, {duration})" code

                        verdict
                        |> Result.bind (fun () -> ask $"{label}: GetBufferSize (frames)" client Identifiers.Slots.clientGetBufferSize)
                        |> Result.bind (fun frames ->
                            report $"{label}: buffer frames" $"{frames &&& 0xFFFFFFFFL}" "a few periods, often 480 or 960 at 48 kHz" (frames > 0L)

                            ask $"{label}: GetStreamLatency (100 ns)" client Identifiers.Slots.clientGetStreamLatency
                            |> Result.map (fun latency -> note $"{label}: stream latency" $"{latency} x 100 ns = {float latency / 10000.0:F2} ms"))
                        |> Result.bind (fun () ->
                            let signal = Native.CreateEventW(0n, 0, 0, 0n)
                            report $"{label}: CreateEventW" $"handle 0x{signal:X}" "a non-zero handle" (signal <> 0n)
                            let bind = Com.methodOf<CodeOfThisPointer> client Identifiers.Slots.clientSetEventHandle

                            let bound = succeeded $"{label}: SetEventHandle" (bind.Invoke(client, signal))

                            let waits =
                                bound
                                |> Result.bind (fun () ->
                                    let first = int (Native.WaitForSingleObject(signal, 0u))
                                    report "event: wait, not signalled" $"{first}" "258 (WAIT_TIMEOUT)" (first = 258)
                                    Native.SetEvent signal |> ignore
                                    let second = int (Native.WaitForSingleObject(signal, 0u))
                                    report "event: wait, signalled" $"{second}" "0 (WAIT_OBJECT_0)" (second = 0)
                                    let third = int (Native.WaitForSingleObject(signal, 0u))
                                    report "event: wait again (auto reset)" $"{third}" "258 (WAIT_TIMEOUT)" (third = 258)
                                    Ok())

                            let service =
                                waits
                                |> Result.bind (fun () ->
                                    withBytes (Identifiers.renderClientInterface.ToByteArray()) (fun renderId ->
                                        withCells 8 (fun render ->
                                            let get = Com.methodOf<CodeOfThisTwoPointers> client Identifiers.Slots.clientGetService

                                            succeeded $"{label}: GetService(IAudioRenderClient)" (get.Invoke(client, renderId, render))
                                            |> Result.bind (fun () ->
                                                let renderClient = Marshal.ReadIntPtr render

                                                let padding =
                                                    ask $"{label}: GetCurrentPadding (before start)" client Identifiers.Slots.clientGetCurrentPadding
                                                    |> Result.map (fun frames -> report $"{label}: padding before start" $"{frames &&& 0xFFFFFFFFL}" "0" (frames &&& 0xFFFFFFFFL = 0L))

                                                Com.release renderClient
                                                padding))))

                            Native.CloseHandle signal |> ignore
                            service))

                Com.release client
                result)))

/// <summary>
/// The default and minimum periods of a client and what IAudioClient3 says about the shared-mode engine, when it can be asked.
/// </summary>
/// <param name="device">The device pointer.</param>
/// <param name="format">The mix format as parsed.</param>
let periods device format =
    withBytes (Identifiers.audioClientInterface.ToByteArray()) (fun iid ->
        withCells 8 (fun cell ->
            let activate = Com.methodOf<CodeOfActivation> device Identifiers.Slots.deviceActivate

            succeeded "periods: Activate(IAudioClient)" (activate.Invoke(device, iid, Identifiers.AllContexts, 0n, cell))
            |> Result.bind (fun () ->
                let client = Marshal.ReadIntPtr cell

                let outcome =
                    withCells 16 (fun both ->
                        let get = Com.methodOf<CodeOfThisTwoPointers> client Identifiers.Slots.clientGetDevicePeriod

                        succeeded "periods: GetDevicePeriod" (get.Invoke(client, both, both + 8n))
                        |> Result.map (fun () ->
                            let defaultPeriod = Marshal.ReadInt64(both, 0)
                            let minimumPeriod = Marshal.ReadInt64(both, 8)
                            note "periods: default and minimum (100 ns)" $"{defaultPeriod} and {minimumPeriod}"
                            note "periods: default, minimum in frames" $"{Offer.periodFrames format.Rate defaultPeriod} and {Offer.periodFrames format.Rate minimumPeriod}"
                            report "periods: default" $"{float defaultPeriod / 10000.0:F2} ms" "10 ms" (defaultPeriod = 100000L)))

                Com.release client
                outcome)))
    |> Result.bind (fun () ->
        withBytes (Identifiers.audioClient3Interface.ToByteArray()) (fun iid ->
            withCells 8 (fun cell ->
                let activate = Com.methodOf<CodeOfActivation> device Identifiers.Slots.deviceActivate
                let code = activate.Invoke(device, iid, Identifiers.AllContexts, 0n, cell)

                match Hresult.isFailure code with
                | true ->
                    note "IAudioClient3: Activate" $"code 0x{code:X8} (recalled: Windows 10 and later succeed; earlier fail)"
                    Ok()
                | false ->
                    let client = Marshal.ReadIntPtr cell
                    note "IAudioClient3: Activate" $"code {code}"

                    let result =
                        withBytes (MixFormat.toBytes format) (fun bytes ->
                            withCells 16 (fun frames ->
                                let get = Com.methodOf<CodeOfSharedModePeriod> client Identifiers.Slots.client3GetSharedModeEnginePeriod
                                let answer = get.Invoke(client, bytes, frames, frames + 4n, frames + 8n, frames + 12n)

                                match Hresult.isFailure answer with
                                | true -> note "IAudioClient3: GetSharedModeEnginePeriod" $"code 0x{answer:X8}"
                                | false ->
                                    note "IAudioClient3: engine period frames" $"default {Marshal.ReadInt32(frames, 0)}, fundamental {Marshal.ReadInt32(frames, 4)}, minimum {Marshal.ReadInt32(frames, 8)}, maximum {Marshal.ReadInt32(frames, 12)}"

                                Ok()))

                    Com.release client
                    result)))

/// <summary>
/// Asks whether the client takes the mix format and a 16-bit integer format at the same rate, and prints each answer.
/// </summary>
/// <param name="device">The device pointer.</param>
/// <param name="format">The mix format as parsed.</param>
let formatQuestions device format =
    withBytes (Identifiers.audioClientInterface.ToByteArray()) (fun iid ->
        withCells 8 (fun cell ->
            let activate = Com.methodOf<CodeOfActivation> device Identifiers.Slots.deviceActivate

            succeeded "formats: Activate(IAudioClient)" (activate.Invoke(device, iid, Identifiers.AllContexts, 0n, cell))
            |> Result.map (fun () ->
                let client = Marshal.ReadIntPtr cell

                for label, asked in [ "the mix format as it stands", format; "16-bit integer at the same rate and channels", { format with Samples = IntegerPcm; ContainerBits = 16; ValidBits = 16 } ] do
                    withBytes (MixFormat.toBytes asked) (fun bytes ->
                        withCells 8 (fun closest ->
                            let ask = Com.methodOf<CodeOfFormatQuestion> client Identifiers.Slots.clientIsFormatSupported
                            let code = ask.Invoke(client, Identifiers.SharedMode, bytes, closest)
                            let match' = Marshal.ReadIntPtr closest
                            let isMix = label.StartsWith "the mix"
                            let expected = match isMix with | true -> "0 (S_OK)" | false -> "1 (S_FALSE, with a closest match) or 0x88890008 (unsupported)"
                            let agrees = match isMix with | true -> code = 0 | false -> code = 1 || code = Hresult.code UnsupportedFormat
                            report $"IsFormatSupported: {label}" $"code {code} (0x{code:X8}), closest match {match' <> 0n}" expected agrees
                            Native.CoTaskMemFree match'))

                Com.release client)))

/// <summary>
/// Gives the probing thread the multimedia scheduler's characteristics and reverts them.
/// </summary>
let scheduler () =
    withBytes (Text.Encoding.Unicode.GetBytes "Pro Audio\000") (fun task ->
        withCells 8 (fun index ->
            let handle = Native.AvSetMmThreadCharacteristicsW(task, index)
            let error = Marshal.GetLastWin32Error()
            report "MMCSS: AvSetMmThreadCharacteristicsW" $"handle 0x{handle:X}, task index {Marshal.ReadInt32 index}, last error {error}" "a non-zero handle" (handle <> 0n)

            match handle with
            | 0n -> ()
            | _ -> report "MMCSS: AvRevertMmThreadCharacteristics" $"{Native.AvRevertMmThreadCharacteristics handle}" "1 (TRUE)" true))

/// <summary>
/// The whole probe over the default render endpoint.
/// </summary>
/// <returns>Unit, or the text that stops the probe.</returns>
let probe () =
    note "operating system" RuntimeInformation.OSDescription
    note "process architecture, .NET" $"{RuntimeInformation.ProcessArchitecture}, {RuntimeInformation.FrameworkDescription}"
    note "pointer size" $"{IntPtr.Size}"
    note "sizes: WAVEFORMATEX, EXTENSIBLE, PROPVARIANT" $"{Marshal.SizeOf<WaveFormatEx>()}, {Marshal.SizeOf<WaveFormatExtensible>()}, {Marshal.SizeOf<PropertyVariant>()}"

    let apartment = Native.CoInitializeEx(0n, 0u)
    report "CoInitializeEx(multithreaded)" $"code {apartment}" "0 or 1" (apartment = 0 || apartment = 1)

    withBytes (Identifiers.enumeratorClass.ToByteArray()) (fun clsid ->
        withBytes (Identifiers.enumeratorInterface.ToByteArray()) (fun iid ->
            withCells 8 (fun cell ->
                succeeded "CoCreateInstance(MMDeviceEnumerator)" (Native.CoCreateInstance(clsid, 0n, Identifiers.AllContexts, iid, cell))
                |> Result.bind (fun () ->
                    let factory = Marshal.ReadIntPtr cell

                    let outcome =
                        withCells 8 (fun device ->
                            let get = Com.methodOf<CodeOfEndpointRequest> factory Identifiers.Slots.enumeratorGetDefaultAudioEndpoint

                            succeeded "GetDefaultAudioEndpoint(render, console)" (get.Invoke(factory, Identifiers.RenderFlow, Identifiers.ConsoleRole, device))
                            |> Result.bind (fun () ->
                                let endpoint = Marshal.ReadIntPtr device

                                let inner =
                                    withCells 8 (fun idCell ->
                                        let getId = Com.methodOf<CodeOfThisPointer> endpoint Identifiers.Slots.deviceGetId

                                        succeeded "IMMDevice.GetId" (getId.Invoke(endpoint, idCell))
                                        |> Result.bind (fun () ->
                                            let text = Marshal.PtrToStringUni(Marshal.ReadIntPtr idCell)
                                            Native.CoTaskMemFree(Marshal.ReadIntPtr idCell)
                                            report "device: id" text "starts with {0.0.0.00000000}.{" (text.StartsWith "{0.0.0.00000000}.{")
                                            friendlyName endpoint

                                            withBytes (Identifiers.audioClientInterface.ToByteArray()) (fun clientId ->
                                                withCells 8 (fun clientCell ->
                                                    let activate = Com.methodOf<CodeOfActivation> endpoint Identifiers.Slots.deviceActivate

                                                    succeeded "Activate(IAudioClient)" (activate.Invoke(endpoint, clientId, Identifiers.AllContexts, 0n, clientCell))
                                                    |> Result.bind (fun () ->
                                                        let client = Marshal.ReadIntPtr clientCell

                                                        let result =
                                                            withCells 8 (fun formatCell ->
                                                                let getMix = Com.methodOf<CodeOfThisPointer> client Identifiers.Slots.clientGetMixFormat

                                                                succeeded "GetMixFormat" (getMix.Invoke(client, formatCell))
                                                                |> Result.bind (fun () ->
                                                                    let pointer = Marshal.ReadIntPtr formatCell
                                                                    let parsed = readFormat "mix format" pointer
                                                                    Native.CoTaskMemFree pointer
                                                                    parsed))

                                                        Com.release client
                                                        result))))
                                            |> Result.bind (fun format ->
                                                periods endpoint format
                                                |> Result.bind (fun () -> formatQuestions endpoint format)
                                                |> Result.bind (fun () -> initialised endpoint format 100000L "default period")
                                                |> Result.bind (fun () -> initialised endpoint format 0L "duration 0")
                                                |> Result.map scheduler))

                                Com.release endpoint
                                inner))

                    Com.release factory
                    outcome))))

/// <summary>
/// The backend's own opening over the real seam, which makes every call the backend makes and never starts the stream.
/// </summary>
let opening () =
    printfn ""
    printfn "the backend's own opening over the real seam (it does not start the stream):"

    match WindowsDevice.openWith System.real (Request.automatic 7UL) with
    | Error fault -> Error $"the backend did not open: %A{fault}"
    | Ok opened ->
        let granted = opened.Device.Granted
        report "backend: granted" $"{granted.GrantedRate} Hz, {granted.GrantedChannels} channels, {granted.GrantedEncoding}" "the mix format's rate and channels, FloatingPoint32" (granted.GrantedEncoding = FloatingPoint32)
        note "backend: buffer, period, latency" $"{opened.Stream.BufferFrames} frames, period {opened.Stream.PeriodFrames} frames, latency {opened.Stream.LatencyHns} x 100 ns"
        note "backend: latency the port reports" $"%A{opened.Device.Latency()} (the buffer in frames, the default period and the stream's latency in seconds, from the three figures above)"
        note "backend: state" $"%A{opened.Device.State()}"
        opened.Poll()
        note "backend: poll of the same endpoint" $"the port's events %A{opened.Device.TakeEvents()}, the backend's account %A{opened.TakeEvents()} (recalled: none of either)"
        note "backend: close" $"failures %A{opened.Close()} (recalled: none)"
        Ok()

/// <summary>
/// The whole probe: the calls over the default render endpoint, then the backend's own opening. It never starts the stream.
/// </summary>
/// <returns>Unit when every call answered, or the text that stopped the probe.</returns>
let run () = probe () |> Result.bind opening
