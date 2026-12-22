namespace Fonia.Device.Windows

open System
open System.Runtime.InteropServices
open System.Threading

module System =

    [<Literal>]
    let private VariantText = 31

    [<Literal>]
    let private VariantInteger = 3

    [<Literal>]
    let private VariantUnsignedInteger = 19

    [<Literal>]
    let private VariantBlob = 65

    /// <summary>
    /// Makes the result of a call from the code it returned.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <param name="code">The code: zero or positive for success, negative for failure.</param>
    /// <returns>Unit for success, or the failure.</returns>
    let private outcomeOf call code =
        match Hresult.isFailure code with
        | false -> Ok()
        | true -> Error { FailedCall = call; Outcome = Loop.outcomeOfCode code }

    /// <summary>
    /// Runs a call of the system, and turns the two exceptions a missing library or function throws into a failure.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="work">The call itself.</param>
    /// <returns>What it returned, or the failure.</returns>
    let private guarded call work =
        try
            work ()
        with
        | :? DllNotFoundException -> Error { FailedCall = call; Outcome = LibraryAbsent }
        | :? EntryPointNotFoundException -> Error { FailedCall = call; Outcome = LibraryAbsent }

    /// <summary>
    /// Runs a function over a block of native memory holding bytes, and frees the block after it.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="work">What is done with the block's address.</param>
    /// <returns>What the work returns.</returns>
    let private withBytes bytes work =
        let memory = Marshal.AllocHGlobal(max 16 (Array.length bytes))

        try
            bytes |> Array.iteri (fun index value -> Marshal.WriteByte(memory, index, value))
            work memory
        finally
            Marshal.FreeHGlobal memory

    /// <summary>
    /// Runs a function over a block of zeroed native memory, and frees the block after it.
    /// </summary>
    /// <param name="size">The bytes.</param>
    /// <param name="work">What is done with the block's address.</param>
    /// <returns>What the work returns.</returns>
    let private withCells size work = withBytes (Array.zeroCreate size) work

    /// <summary>
    /// Makes COM usable on the calling thread, in the multithreaded apartment.
    /// </summary>
    /// <returns>Whether this call initialised COM and so must be balanced by an uninitialisation; a thread already in another apartment is left as it is and is not an error.</returns>
    let private enterApartment () =
        let code = Native.CoInitializeEx(0n, Identifiers.MultithreadedApartment)
        not (Hresult.isFailure code)

    /// <summary>
    /// Makes an interface by creating the enumerator's class and asking for its interface.
    /// </summary>
    /// <returns>The interface pointer, or the failure.</returns>
    let private enumerator () =
        enterApartment () |> ignore

        withBytes (Identifiers.enumeratorClass.ToByteArray()) (fun clsid ->
            withBytes (Identifiers.enumeratorInterface.ToByteArray()) (fun iid ->
                withCells 8 (fun cell ->
                    let code = Native.CoCreateInstance(clsid, 0n, Identifiers.AllContexts, iid, cell)
                    outcomeOf ReadEndpoint code |> Result.map (fun () -> Marshal.ReadIntPtr cell))))

    /// <summary>
    /// Runs a function over the default render endpoint's device, releasing the device and the enumerator after it.
    /// </summary>
    /// <param name="call">The call the failure is named for.</param>
    /// <param name="work">What is done with the device pointer.</param>
    /// <returns>What the work returns, or the failure.</returns>
    let private withDefaultDevice call work =
        match enumerator () with
        | Error failure -> Error { failure with FailedCall = call }
        | Ok factory ->
            let found =
                withCells 8 (fun cell ->
                    let get = Com.methodOf<CodeOfEndpointRequest> factory Identifiers.Slots.enumeratorGetDefaultAudioEndpoint
                    let code = get.Invoke(factory, Identifiers.RenderFlow, Identifiers.ConsoleRole, cell)
                    outcomeOf call code |> Result.map (fun () -> Marshal.ReadIntPtr cell))

            let result =
                match found with
                | Error failure -> Error failure
                | Ok device ->
                    let answer = work device
                    Com.release device
                    answer

            Com.release factory
            result

    /// <summary>
    /// Activates an audio client on a device.
    /// </summary>
    /// <param name="call">The call the failure is named for.</param>
    /// <param name="device">The device pointer.</param>
    /// <returns>The client pointer, or the failure.</returns>
    let private clientOf call device =
        withBytes (Identifiers.audioClientInterface.ToByteArray()) (fun iid ->
            withCells 8 (fun cell ->
                let activate = Com.methodOf<CodeOfActivation> device Identifiers.Slots.deviceActivate
                let code = activate.Invoke(device, iid, Identifiers.AllContexts, 0n, cell)
                outcomeOf call code |> Result.map (fun () -> Marshal.ReadIntPtr cell)))

    /// <summary>
    /// Reads the identifier of a device as text.
    /// </summary>
    /// <param name="device">The device pointer.</param>
    /// <returns>The identifier, or the failure.</returns>
    let private idOf device =
        withCells 8 (fun cell ->
            let getId = Com.methodOf<CodeOfThisPointer> device Identifiers.Slots.deviceGetId
            let code = getId.Invoke(device, cell)

            outcomeOf ReadEndpoint code
            |> Result.map (fun () ->
                let text = Marshal.ReadIntPtr cell
                let id = Marshal.PtrToStringUni text
                Native.CoTaskMemFree text
                id))

    /// <summary>
    /// Reads the mix format of a client, as bytes and parsed, and frees what the system allocated.
    /// </summary>
    /// <param name="client">The client pointer.</param>
    /// <returns>The format, or the failure.</returns>
    let private mixOf client =
        withCells 8 (fun cell ->
            let getMix = Com.methodOf<CodeOfThisPointer> client Identifiers.Slots.clientGetMixFormat
            let code = getMix.Invoke(client, cell)

            match outcomeOf ReadEndpoint code with
            | Error failure -> Error failure
            | Ok() ->
                let format = Marshal.ReadIntPtr cell
                let header = Marshal.PtrToStructure<WaveFormatEx> format
                let size = Marshal.SizeOf<WaveFormatEx>() + int header.ExtraSize
                let bytes = Array.zeroCreate<byte> size
                Marshal.Copy(format, bytes, 0, size)
                Native.CoTaskMemFree format

                MixFormat.parse bytes
                |> Result.mapError (fun fault -> { FailedCall = ReadEndpoint; Outcome = FormatDamaged fault }))

    /// <summary>
    /// Reads the default and the minimum device periods of a client.
    /// </summary>
    /// <param name="client">The client pointer.</param>
    /// <returns>The two periods in units of a hundred nanoseconds, or the failure.</returns>
    let private periodsOf client =
        withCells 16 (fun cells ->
            let getPeriod = Com.methodOf<CodeOfThisTwoPointers> client Identifiers.Slots.clientGetDevicePeriod
            let code = getPeriod.Invoke(client, cells, cells + 8n)
            outcomeOf ReadEndpoint code |> Result.map (fun () -> Marshal.ReadInt64(cells, 0), Marshal.ReadInt64(cells, 8)))

    /// <summary>
    /// Reads the default render endpoint.
    /// </summary>
    /// <returns>Its id, mix format and periods, or the failure.</returns>
    let private read () =
        withDefaultDevice ReadEndpoint (fun device ->
            idOf device
            |> Result.bind (fun id ->
                clientOf ReadEndpoint device
                |> Result.bind (fun client ->
                    let reading =
                        mixOf client
                        |> Result.bind (fun mix ->
                            periodsOf client
                            |> Result.map (fun (defaultPeriod, minimumPeriod) ->
                                { EndpointId = id
                                  Mix = mix
                                  DefaultPeriod = defaultPeriod
                                  MinimumPeriod = minimumPeriod }))

                    Com.release client
                    reading)))

    /// <summary>
    /// Runs a function over a property key in native memory.
    /// </summary>
    /// <param name="bytes">The sixteen bytes of the key's identifier.</param>
    /// <param name="number">The key's number.</param>
    /// <param name="work">What is done with the address of the key.</param>
    /// <returns>What the work returns.</returns>
    let private withKey bytes number work =
        withCells 20 (fun memory ->
            bytes |> Array.iteri (fun index value -> Marshal.WriteByte(memory, index, value))
            Marshal.WriteInt32(memory, 16, number)
            work memory)

    /// <summary>
    /// Reads a text variant.
    /// </summary>
    /// <param name="memory">The address of the variant.</param>
    /// <returns>The text, or nothing when the variant holds no text or its pointer is null.</returns>
    let private variantText memory =
        match int (Marshal.ReadInt16 memory) = VariantText with
        | false -> None
        | true ->
            match Marshal.ReadIntPtr(memory, 8) with
            | 0n -> None
            | pointer -> Some(Marshal.PtrToStringUni pointer)

    /// <summary>
    /// Reads an integer variant.
    /// </summary>
    /// <param name="memory">The address of the variant.</param>
    /// <returns>The number, or nothing when the variant holds no signed or unsigned integer.</returns>
    let private variantNumber memory =
        match int (Marshal.ReadInt16 memory) with
        | VariantInteger
        | VariantUnsignedInteger -> Some(Marshal.ReadInt32(memory, 8))
        | _ -> None

    /// <summary>
    /// Reads a blob variant as bytes.
    /// </summary>
    /// <param name="memory">The address of the variant.</param>
    /// <returns>The bytes, or nothing when the variant holds no blob of a positive size or its pointer is null.</returns>
    let private variantBlob memory =
        match int (Marshal.ReadInt16 memory) = VariantBlob with
        | false -> None
        | true ->
            let size = Marshal.ReadInt32(memory, 8)
            let data = Marshal.ReadIntPtr(memory, 8 + IntPtr.Size)

            match size > 0 && data <> 0n with
            | false -> None
            | true ->
                let bytes = Array.zeroCreate<byte> size
                Marshal.Copy(data, bytes, 0, size)
                Some bytes

    /// <summary>
    /// Reads one property of a property store and clears the variant after the read.
    /// </summary>
    /// <param name="store">The property store pointer.</param>
    /// <param name="key">The sixteen bytes of the key's identifier.</param>
    /// <param name="number">The key's number.</param>
    /// <param name="read">What reads the variant.</param>
    /// <returns>What the read answered, or nothing when the call refuses the read or the variant is not of the kind read.</returns>
    let private propertyValue store key number read =
        withKey key number (fun address ->
            withCells (8 + 2 * IntPtr.Size) (fun value ->
                let get = Com.methodOf<CodeOfThisTwoPointers> store Identifiers.Slots.propertyStoreGetValue
                let code = get.Invoke(store, address, value)

                match Hresult.isFailure code with
                | true -> None
                | false ->
                    let answer = read value
                    Native.PropVariantClear value |> ignore
                    answer))

    /// <summary>
    /// Opens the property store of a device for reading.
    /// </summary>
    /// <param name="device">The device pointer.</param>
    /// <returns>The property store pointer, or the failure.</returns>
    let private storeOf device =
        withCells 8 (fun cell ->
            let openStore = Com.methodOf<CodeOfThisAccessPointer> device Identifiers.Slots.deviceOpenPropertyStore
            let code = openStore.Invoke(device, uint32 Identifiers.ReadAccess, cell)
            outcomeOf ReadEndpoint code |> Result.map (fun () -> Marshal.ReadIntPtr cell))

    /// <summary>
    /// Reads one property of the default render endpoint's property store.
    /// </summary>
    /// <param name="key">The sixteen bytes of the key's identifier.</param>
    /// <param name="number">The key's number.</param>
    /// <param name="read">What reads the variant.</param>
    /// <returns>What the read answered, or nothing when the endpoint, the store or the property cannot be read.</returns>
    let private propertyOf key number read =
        match guarded ReadEndpoint (fun () ->
                withDefaultDevice ReadEndpoint (fun device ->
                    storeOf device
                    |> Result.map (fun store ->
                        let value = propertyValue store key number read
                        Com.release store
                        value)))
        with
        | Ok value -> value
        | Error _ -> None

    /// <summary>
    /// A read of one property of the default render endpoint's property store.
    /// </summary>
    /// <param name="key">The sixteen bytes of the key's identifier.</param>
    /// <param name="number">The key's number.</param>
    /// <param name="read">What reads the variant.</param>
    /// <returns>The read.</returns>
    let private propertyReader key number read () = propertyOf key number read

    /// <summary>
    /// Reads the mix format of the default render endpoint without initialising a stream.
    /// </summary>
    /// <returns>The mix format, or nothing when the client or its format cannot be read.</returns>
    let private mixFormatOf () =
        match guarded ReadEndpoint (fun () ->
                withDefaultDevice ReadEndpoint (fun device ->
                    clientOf ReadEndpoint device
                    |> Result.bind (fun client ->
                        let format = mixOf client
                        Com.release client
                        format)))
        with
        | Ok format -> Some format
        | Error _ -> None

    /// <summary>
    /// Reads the default device period of the default render endpoint without initialising a stream.
    /// </summary>
    /// <returns>The period in units of a hundred nanoseconds, or nothing when the client or its period cannot be read.</returns>
    let private devicePeriodOf () =
        match guarded ReadEndpoint (fun () ->
                withDefaultDevice ReadEndpoint (fun device ->
                    clientOf ReadEndpoint device
                    |> Result.bind (fun client ->
                        let period = periodsOf client |> Result.map fst
                        Com.release client
                        period)))
        with
        | Ok period -> Some period
        | Error _ -> None

    let description =
        {
            DefaultDevice = fun () -> guarded ReadEndpoint (fun () -> withDefaultDevice ReadEndpoint (fun _ -> Ok()))
            NameOf = propertyReader (Identifiers.friendlyNameKey.ToByteArray()) Identifiers.friendlyNameNumber variantText
            MakerOf = propertyReader (Identifiers.friendlyNameKey.ToByteArray()) Identifiers.manufacturerNumber variantText
            EnumeratorOf = propertyReader (Identifiers.friendlyNameKey.ToByteArray()) Identifiers.enumeratorNameNumber variantText
            FormFactorOf = propertyReader (Identifiers.endpointFormFactorKey.ToByteArray()) Identifiers.formFactorNumber variantNumber
            DeviceFormatOf = propertyReader (Identifiers.audioEngineDeviceFormatKey.ToByteArray()) Identifiers.deviceFormatNumber variantBlob
            InstanceIdOf = propertyReader (Identifiers.deviceInstanceIdKey.ToByteArray()) Identifiers.instanceIdNumber variantText
            MixFormatOf = mixFormatOf
            DevicePeriodOf = devicePeriodOf
        }

    /// <summary>
    /// Asks the client whether it takes a format in shared mode as it stands.
    /// </summary>
    /// <param name="client">The client pointer.</param>
    /// <param name="mix">The format.</param>
    /// <returns>Unit when the answer is plain success; S_FALSE, which comes with a closest match, is a failure of this call, and so is every error.</returns>
    let private supports client mix =
        withBytes (MixFormat.toBytes mix) (fun format ->
            withCells 8 (fun closest ->
                let ask = Com.methodOf<CodeOfFormatQuestion> client Identifiers.Slots.clientIsFormatSupported
                let code = ask.Invoke(client, Identifiers.SharedMode, format, closest)
                Native.CoTaskMemFree(Marshal.ReadIntPtr closest)

                match code with
                | 0 -> Ok()
                | _ when Hresult.isFailure code -> outcomeOf CheckFormat code
                | _ -> Error { FailedCall = CheckFormat; Outcome = Loop.outcomeOfCode code }))

    /// <summary>
    /// Initialises the client in shared mode, event driven.
    /// </summary>
    /// <param name="client">The client pointer.</param>
    /// <param name="mix">The format.</param>
    /// <param name="duration">The buffer duration in units of a hundred nanoseconds.</param>
    /// <returns>Unit, or the failure.</returns>
    let private initialise client mix duration =
        withBytes (MixFormat.toBytes mix) (fun format ->
            let start = Com.methodOf<CodeOfInitialisation> client Identifiers.Slots.clientInitialize
            let code = start.Invoke(client, Identifiers.SharedMode, uint32 Identifiers.EventCallbackFlag, duration, 0L, format, 0n)
            outcomeOf InitialiseClient code)

    /// <summary>
    /// Reads a number the client holds, through a method that takes one pointer.
    /// </summary>
    /// <param name="call">The call the failure is named for.</param>
    /// <param name="position">The position of the method in the client's table.</param>
    /// <param name="client">The client pointer.</param>
    /// <returns>The eight bytes the method wrote, or the failure.</returns>
    let private number call position client =
        withCells 8 (fun cell ->
            let get = Com.methodOf<CodeOfThisPointer> client position
            outcomeOf call (get.Invoke(client, cell)) |> Result.map (fun () -> Marshal.ReadInt64 cell))

    /// <summary>
    /// The calls of a turn, made once for a client and its event.
    /// </summary>
    /// <param name="client">The client pointer.</param>
    /// <param name="signal">The event handle.</param>
    /// <returns>The stream's calls, or the failure.</returns>
    let private streamOf client signal =
        withBytes (Identifiers.renderClientInterface.ToByteArray()) (fun iid ->
            withCells 8 (fun cell ->
                let service = Com.methodOf<CodeOfThisTwoPointers> client Identifiers.Slots.clientGetService
                outcomeOf OpenRenderClient (service.Invoke(client, iid, cell))
                |> Result.map (fun () ->
                    let render = Marshal.ReadIntPtr cell
                    let padding = Com.methodOf<CodeOfThisPointer> client Identifiers.Slots.clientGetCurrentPadding
                    let take = Com.methodOf<CodeOfThisCountPointer> render Identifiers.Slots.renderGetBuffer
                    let give = Com.methodOf<CodeOfThisCountFlags> render Identifiers.Slots.renderReleaseBuffer
                    let cells = Marshal.AllocHGlobal 16

                    {
                        Wait = fun milliseconds -> int (Native.WaitForSingleObject(signal, uint32 milliseconds))

                        Padding =
                            fun () ->
                                let code = padding.Invoke(client, cells)
                                struct (code, Marshal.ReadInt32 cells)

                        Take =
                            fun frames ->
                                let code = take.Invoke(render, uint32 frames, cells + 8n)
                                struct (code, Marshal.ReadIntPtr(cells, 8))

                        Give = fun frames flags -> give.Invoke(render, uint32 frames, uint32 flags)
                        Wake = fun () -> Native.SetEvent signal |> ignore

                        Release =
                            fun () ->
                                Com.release render
                                Marshal.FreeHGlobal cells
                    })))

    /// <summary>
    /// Prepares the calling thread: COM, and the multimedia scheduler's characteristics.
    /// </summary>
    /// <returns>How to leave, and whether the scheduler refused, or the failure.</returns>
    let private enter () =
        let initialised = enterApartment ()

        withBytes (Text.Encoding.Unicode.GetBytes "Pro Audio\000") (fun task ->
            let handle, error =
                withCells 8 (fun index ->
                    let created = Native.AvSetMmThreadCharacteristicsW(task, index)
                    created, Marshal.GetLastWin32Error())

            let refused =
                match handle with
                | 0n -> Some error
                | _ -> None

            Ok
                { Leave =
                    fun () ->
                        match handle with
                        | 0n -> ()
                        | _ -> Native.AvRevertMmThreadCharacteristics handle |> ignore

                        match initialised with
                        | true -> Native.CoUninitialize()
                        | false -> ()
                  Refused = refused })

    let real =
        {
            Read = fun () -> guarded ReadEndpoint read
            Activate = fun () -> guarded ActivateClient (fun () -> withDefaultDevice ActivateClient (clientOf ActivateClient))
            Supports = fun client mix -> guarded CheckFormat (fun () -> supports client mix)
            Initialise = fun client mix duration -> guarded InitialiseClient (fun () -> initialise client mix duration)

            MakeEvent =
                fun () ->
                    guarded MakeEvent (fun () ->
                        match Native.CreateEventW(0n, 0, 0, 0n) with
                        | 0n -> Error { FailedCall = MakeEvent; Outcome = Win32Error(Marshal.GetLastWin32Error()) }
                        | handle -> Ok handle)

            BindEvent =
                fun client signal ->
                    guarded BindEvent (fun () ->
                        let bind = Com.methodOf<CodeOfThisPointer> client Identifiers.Slots.clientSetEventHandle
                        outcomeOf BindEvent (bind.Invoke(client, signal)))

            BufferFrames =
                fun client ->
                    guarded ReadBufferSize (fun () -> number ReadBufferSize Identifiers.Slots.clientGetBufferSize client |> Result.map (fun bytes -> int (bytes &&& 0xFFFFFFFFL)))

            StreamLatency = fun client -> guarded ReadStreamLatency (fun () -> number ReadStreamLatency Identifiers.Slots.clientGetStreamLatency client)
            OpenStream = fun client signal -> guarded OpenRenderClient (fun () -> streamOf client signal)

            Start =
                fun client ->
                    guarded StartClient (fun () -> outcomeOf StartClient ((Com.methodOf<CodeOfThis> client Identifiers.Slots.clientStart).Invoke client))

            Stop =
                fun client ->
                    guarded StopClient (fun () -> outcomeOf StopClient ((Com.methodOf<CodeOfThis> client Identifiers.Slots.clientStop).Invoke client))

            Reset =
                fun client ->
                    guarded ResetClient (fun () -> outcomeOf ResetClient ((Com.methodOf<CodeOfThis> client Identifiers.Slots.clientReset).Invoke client))

            ReleaseClient = Com.release

            CloseEvent =
                fun signal ->
                    guarded CloseEvent (fun () ->
                        match Native.CloseHandle signal with
                        | 0 -> Error { FailedCall = CloseEvent; Outcome = Win32Error(Marshal.GetLastWin32Error()) }
                        | _ -> Ok())

            Enter = fun () -> guarded EnterThread enter

            Spawn =
                fun work ->
                    let thread = Thread(work, Name = "Fonia WASAPI render", IsBackground = true)
                    thread.Start()
                    { Join = fun milliseconds -> thread.Join milliseconds }
        }
