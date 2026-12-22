namespace Fonia.Device.CoreAudio

open System
open System.Runtime.InteropServices

module Native =

    [<Literal>]
    let audioToolbox = "/System/Library/Frameworks/AudioToolbox.framework/AudioToolbox"

    [<Literal>]
    let coreAudio = "/System/Library/Frameworks/CoreAudio.framework/CoreAudio"

    [<DllImport(audioToolbox)>]
    extern nativeint AudioComponentFindNext(nativeint after, nativeint description)

    [<DllImport(audioToolbox)>]
    extern int AudioComponentInstanceNew(nativeint found, nativeint instance)

    [<DllImport(audioToolbox)>]
    extern int AudioComponentInstanceDispose(nativeint instance)

    [<DllImport(audioToolbox)>]
    extern int AudioUnitGetProperty(nativeint unit, uint32 property, uint32 scope, uint32 element, nativeint data, nativeint size)

    [<DllImport(audioToolbox)>]
    extern int AudioUnitSetProperty(nativeint unit, uint32 property, uint32 scope, uint32 element, nativeint data, uint32 size)

    [<DllImport(audioToolbox)>]
    extern int AudioUnitInitialize(nativeint unit)

    [<DllImport(audioToolbox)>]
    extern int AudioUnitUninitialize(nativeint unit)

    [<DllImport(audioToolbox)>]
    extern int AudioOutputUnitStart(nativeint unit)

    [<DllImport(audioToolbox)>]
    extern int AudioOutputUnitStop(nativeint unit)

    [<DllImport(coreAudio)>]
    extern int AudioObjectGetPropertyData(uint32 target, nativeint address, uint32 qualifierSize, nativeint qualifier, nativeint size, nativeint data)

    [<DllImport(coreAudio)>]
    extern int AudioObjectGetPropertyDataSize(uint32 target, nativeint address, uint32 qualifierSize, nativeint qualifier, nativeint size)

    [<DllImport(coreAudio)>]
    extern int AudioObjectAddPropertyListener(uint32 target, nativeint address, nativeint listener, nativeint context)

    [<DllImport(coreAudio)>]
    extern int AudioObjectRemovePropertyListener(uint32 target, nativeint address, nativeint listener, nativeint context)

    [<Literal>]
    let coreFoundation = "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"

    [<Literal>]
    let ioKit = "/System/Library/Frameworks/IOKit.framework/IOKit"

    [<DllImport(coreFoundation)>]
    extern nativeint CFStringCreateWithCString(nativeint allocator, nativeint text, uint32 encoding)

    [<DllImport(coreFoundation)>]
    extern byte CFStringGetCString(nativeint value, nativeint buffer, nativeint size, uint32 encoding)

    [<DllImport(coreFoundation)>]
    extern byte CFNumberGetValue(nativeint number, nativeint kind, nativeint value)

    [<DllImport(coreFoundation)>]
    extern void CFRelease(nativeint value)

    [<DllImport(ioKit)>]
    extern nativeint IOServiceMatching(nativeint name)

    [<DllImport(ioKit)>]
    extern int IOServiceGetMatchingServices(uint32 port, nativeint matching, nativeint iterator)

    [<DllImport(ioKit)>]
    extern uint32 IOIteratorNext(uint32 iterator)

    [<DllImport(ioKit)>]
    extern nativeint IORegistryEntryCreateCFProperty(uint32 entry, nativeint key, nativeint allocator, uint32 options)

    [<DllImport(ioKit)>]
    extern int IORegistryEntryGetLocationInPlane(uint32 entry, nativeint plane, nativeint location)

    [<DllImport(ioKit)>]
    extern int IOObjectRelease(uint32 held)

module System =

    /// <summary>
    /// The four characters of a code as the number the frameworks use.
    /// </summary>
    /// <param name="text">Four ASCII characters.</param>
    /// <returns>The number, the first character in the high byte.</returns>
    let private code text =
        Text.Encoding.ASCII.GetBytes(string text) |> Array.fold (fun total letter -> (total <<< 8) ||| int letter) 0

    /// <summary>
    /// Runs a call on a block of zeroed native memory that is freed after it.
    /// </summary>
    /// <param name="bytes">The size of the block.</param>
    /// <param name="work">What is done with the block's address.</param>
    /// <returns>What the work returns.</returns>
    let private withMemory bytes work =
        let memory = Marshal.AllocHGlobal(nativeint (max bytes 8))

        try
            for index in 0 .. max bytes 8 - 1 do
                Marshal.WriteByte(memory, index, 0uy)

            work memory
        finally
            Marshal.FreeHGlobal memory

    /// <summary>
    /// Makes the result of a call from the status it returned.
    /// </summary>
    /// <param name="call">The call.</param>
    /// <param name="status">The status.</param>
    /// <returns>Unit for success, or the failure.</returns>
    let private outcomeOf call status =
        match Status.ofCode status with
        | None -> Ok()
        | Some named -> Error { FailedCall = call; Outcome = Returned named }

    /// <summary>
    /// Runs a call of the system, and turns the two exceptions a missing framework or function throws into a failure.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="work">The call itself.</param>
    /// <returns>What it returned, or the failure.</returns>
    let private guarded call work =
        try
            work ()
        with
        | :? DllNotFoundException -> Error { FailedCall = call; Outcome = FrameworkAbsent }
        | :? EntryPointNotFoundException -> Error { FailedCall = call; Outcome = FrameworkAbsent }

    /// <summary>
    /// Writes the address of a property into memory.
    /// </summary>
    /// <param name="address">Twelve bytes.</param>
    /// <param name="selector">The property's four characters.</param>
    /// <param name="scope">The scope's four characters.</param>
    let private writeAddress address selector scope =
        Marshal.WriteInt32(address, 0, code selector)
        Marshal.WriteInt32(address, 4, code scope)
        Marshal.WriteInt32(address, 8, 0)

    /// <summary>
    /// Reads a property of an audio object into bytes.
    /// </summary>
    /// <param name="target">The object.</param>
    /// <param name="selector">The property.</param>
    /// <param name="scope">The scope.</param>
    /// <returns>The bytes, or the failure of the read.</returns>
    let private property target selector scope =
        withMemory 16 (fun both ->
            writeAddress both selector scope
            let sizeCell = both + 12n

            match Native.AudioObjectGetPropertyDataSize(target, both, 0u, 0n, sizeCell) |> outcomeOf ReadDefaultOutput with
            | Error failure -> Error failure
            | Ok() ->
                let size = Marshal.ReadInt32 sizeCell

                withMemory (size + 8) (fun data ->
                    Marshal.WriteInt32(both, 12, size)

                    match Native.AudioObjectGetPropertyData(target, both, 0u, 0n, sizeCell, data) |> outcomeOf ReadDefaultOutput with
                    | Error failure -> Error failure
                    | Ok() ->
                        let bytes = Array.zeroCreate<byte> size
                        Marshal.Copy(data, bytes, 0, size)
                        Ok bytes))

    /// <summary>
    /// A 32-bit property.
    /// </summary>
    /// <param name="target">The object.</param>
    /// <param name="selector">The property.</param>
    /// <param name="scope">The scope.</param>
    /// <returns>The number, or the failure.</returns>
    let private number target selector scope =
        property target selector scope |> Result.map (fun bytes -> BitConverter.ToUInt32(bytes, 0))

    /// <summary>
    /// The channels of an output stream configuration: the sum over its buffers.
    /// </summary>
    /// <param name="bytes">The audio buffer list.</param>
    /// <returns>The channels.</returns>
    let private channelsOf bytes =
        let buffers = int (BitConverter.ToUInt32(bytes, 0))
        [ 0 .. buffers - 1 ] |> List.sumBy (fun index -> int (BitConverter.ToUInt32(bytes, 8 + 16 * index)))

    /// <summary>
    /// What the system reports of the default output device.
    /// </summary>
    /// <returns>The reading, or the first failure.</returns>
    let private read () =
        guarded ReadDefaultOutput (fun () ->
            number 1u "dOut" "glob"
            |> Result.bind (fun device ->
                property device "nsrt" "glob"
                |> Result.bind (fun rate ->
                    property device "slay" "outp"
                    |> Result.bind (fun layout ->
                        number device "fsiz" "glob"
                        |> Result.bind (fun frames ->
                            number device "ltnc" "outp"
                            |> Result.bind (fun latency ->
                                number device "saft" "outp"
                                |> Result.bind (fun safety ->
                                    number device "livn" "glob"
                                    |> Result.map (fun alive ->
                                        {
                                            DeviceId = device
                                            NominalRate = BitConverter.ToDouble(rate, 0)
                                            OutputChannels = channelsOf layout
                                            BufferFrames = int frames
                                            LatencyFrames = int latency
                                            SafetyOffsetFrames = int safety
                                            Alive = alive <> 0u
                                        }))))))))

    /// <summary>
    /// Makes an instance of the default output unit.
    /// </summary>
    /// <returns>The instance, or the failure.</returns>
    let private newUnit () =
        guarded NewUnit (fun () ->
            withMemory 28 (fun block ->
                Marshal.WriteInt32(block, 0, code "auou")
                Marshal.WriteInt32(block, 4, code "def ")
                Marshal.WriteInt32(block, 8, code "appl")

                match Native.AudioComponentFindNext(0n, block) with
                | 0n -> Error { FailedCall = NewUnit; Outcome = Returned(Unrecognised 0) }
                | found ->
                    let cell = block + 20n

                    Native.AudioComponentInstanceNew(found, cell)
                    |> outcomeOf NewUnit
                    |> Result.map (fun () -> Marshal.ReadIntPtr cell)))

    /// <summary>
    /// Sets the format the application hands the unit: float32, interleaved, packed.
    /// </summary>
    /// <param name="handle">The unit.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="channels">The channels.</param>
    /// <returns>Unit, or the failure.</returns>
    let private setFormat handle rate channels =
        guarded SetClientFormat (fun () ->
            withMemory 40 (fun format ->
                Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits rate)
                Marshal.WriteInt32(format, 8, code "lpcm")
                Marshal.WriteInt32(format, 12, 1 ||| 8)
                Marshal.WriteInt32(format, 16, 4 * channels)
                Marshal.WriteInt32(format, 20, 1)
                Marshal.WriteInt32(format, 24, 4 * channels)
                Marshal.WriteInt32(format, 28, channels)
                Marshal.WriteInt32(format, 32, 32)
                Native.AudioUnitSetProperty(handle, 8u, 1u, 0u, format, 40u) |> outcomeOf SetClientFormat))

    /// <summary>
    /// Sets the render callback of the unit.
    /// </summary>
    /// <param name="handle">The unit.</param>
    /// <param name="callback">The delegate, kept alive by the caller for as long as the unit lives.</param>
    /// <returns>Unit, or the failure.</returns>
    let private setCallback handle callback =
        guarded SetRenderCallback (fun () ->
            withMemory 16 (fun record ->
                Marshal.WriteIntPtr(record, 0, Marshal.GetFunctionPointerForDelegate<RenderCallback> callback)
                Marshal.WriteIntPtr(record, 8, 0n)
                Native.AudioUnitSetProperty(handle, 23u, 0u, 0u, record, 16u) |> outcomeOf SetRenderCallback))

    /// <summary>
    /// The object and the property a watch is placed on.
    /// </summary>
    /// <param name="watch">The watch.</param>
    /// <returns>The object, the selector and the scope.</returns>
    let private target watch =
        match watch with
        | WatchDefaultOutput -> 1u, "dOut", "glob"
        | WatchAlive device -> device, "livn", "glob"
        | WatchRate device -> device, "nsrt", "glob"
        | WatchFormat stream -> stream, "pft ", "glob"

    /// <summary>
    /// Adds or removes a listener.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="operation">The function of the framework.</param>
    /// <param name="watch">What is watched.</param>
    /// <param name="listener">The delegate.</param>
    /// <returns>Unit, or the failure.</returns>
    let private listening call operation watch listener =
        guarded call (fun () ->
            let object, selector, scope = target watch

            withMemory 12 (fun address ->
                writeAddress address selector scope
                operation object address (Marshal.GetFunctionPointerForDelegate<PropertyListener> listener) 0n |> outcomeOf call))

    let real =
        {
            Read = read
            New = newUnit
            SetFormat = setFormat
            SetCallback = setCallback
            Initialise = fun handle -> guarded InitialiseUnit (fun () -> Native.AudioUnitInitialize handle |> outcomeOf InitialiseUnit)
            Start = fun handle -> guarded StartUnit (fun () -> Native.AudioOutputUnitStart handle |> outcomeOf StartUnit)
            Stop = fun handle -> guarded StopUnit (fun () -> Native.AudioOutputUnitStop handle |> outcomeOf StopUnit)
            Uninitialise = fun handle -> guarded UninitialiseUnit (fun () -> Native.AudioUnitUninitialize handle |> outcomeOf UninitialiseUnit)
            Dispose = fun handle -> guarded DisposeUnit (fun () -> Native.AudioComponentInstanceDispose handle |> outcomeOf DisposeUnit)
            Listen = listening AddListener (fun object address listener context -> Native.AudioObjectAddPropertyListener(object, address, listener, context))
            Unlisten = listening RemoveListener (fun object address listener context -> Native.AudioObjectRemovePropertyListener(object, address, listener, context))
        }

    /// <summary>
    /// A number property of a device, when the system gives it.
    /// </summary>
    /// <param name="selector">The property.</param>
    /// <param name="scope">The scope.</param>
    /// <param name="device">The device.</param>
    /// <returns>The number, or nothing.</returns>
    let private stated selector scope device =
        guarded ReadDefaultOutput (fun () -> number device selector scope) |> Result.toOption

    /// <summary>
    /// A frame count property of a device, output scope.
    /// </summary>
    /// <param name="selector">The property.</param>
    /// <param name="scope">The scope.</param>
    /// <param name="device">The device.</param>
    /// <returns>The frames, or nothing.</returns>
    let private frames selector scope device =
        stated selector scope device |> Option.map int

    /// <summary>
    /// The text of a string the system holds, then lets it go.
    /// </summary>
    /// <param name="value">The system's string.</param>
    /// <returns>The text, or nothing when it does not fit or cannot be read.</returns>
    let private textAndRelease value =
        match value with
        | 0n -> None
        | held ->
            let text =
                withMemory 1024 (fun buffer ->
                    match Native.CFStringGetCString(held, buffer, 1024n, 0x08000100u) with
                    | 0uy -> None
                    | _ -> Some(Marshal.PtrToStringUTF8 buffer))

            Native.CFRelease held
            text

    /// <summary>
    /// A string property of a device.
    /// </summary>
    /// <param name="selector">The property.</param>
    /// <param name="device">The device.</param>
    /// <returns>The text, or nothing.</returns>
    let private textOf selector device =
        guarded ReadDefaultOutput (fun () ->
            property device selector "glob"
            |> Result.map (fun bytes -> textAndRelease (nativeint (BitConverter.ToInt64(bytes, 0)))))
        |> Result.toOption
        |> Option.flatten

    /// <summary>
    /// The physical format of one stream.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>The format, or nothing.</returns>
    let private formatOf stream =
        guarded ReadDefaultOutput (fun () -> property stream "pft " "glob")
        |> Result.toOption
        |> Option.filter (fun bytes -> bytes.Length >= 40)
        |> Option.map (fun bytes ->
            let code = BitConverter.ToUInt32(bytes, 8)

            { StreamNumber = stream
              FormatCode = String [| for shift in [ 24; 16; 8; 0 ] -> char ((code >>> shift) &&& 255u) |]
              FloatingNumbers = BitConverter.ToUInt32(bytes, 12) &&& 1u <> 0u
              StreamChannels = int (BitConverter.ToUInt32(bytes, 28))
              SampleBits = int (BitConverter.ToUInt32(bytes, 32)) })

    /// <summary>
    /// The physical formats of the output streams of a device.
    /// </summary>
    /// <param name="device">The device.</param>
    /// <returns>The formats of those the system gives.</returns>
    let private streams device =
        guarded ReadDefaultOutput (fun () -> property device "stm#" "outp")
        |> Result.map (fun bytes ->
            [ for index in 0 .. bytes.Length / 4 - 1 -> BitConverter.ToUInt32(bytes, 4 * index) ]
            |> List.choose formatOf)
        |> Result.defaultValue []

    /// <summary>
    /// The codec a registry entry is, when it states its number and its place.
    /// </summary>
    /// <param name="key">The name of the number's property, as a string of the system.</param>
    /// <param name="entry">The registry entry.</param>
    /// <returns>The codec, or nothing.</returns>
    let private codecOf key entry =
        match Native.IORegistryEntryCreateCFProperty(entry, key, 0n, 0u) with
        | 0n -> None
        | held ->
            let codec =
                withMemory 136 (fun memory ->
                    let plane = Marshal.StringToHGlobalAnsi "IOService"

                    try
                        match
                            Native.CFNumberGetValue(held, 4n, memory),
                            Native.IORegistryEntryGetLocationInPlane(entry, plane, memory + 8n)
                        with
                        | 0uy, _ -> None
                        | _, 0 ->
                            Some
                                { CodecLocation = Marshal.PtrToStringAnsi(memory + 8n)
                                  CodecNumber = uint32 (Marshal.ReadInt64 memory) }
                        | _ -> None
                    finally
                        Marshal.FreeHGlobal plane)

            Native.CFRelease held
            codec

    /// <summary>
    /// The codecs of the entries of an iterator of the registry, each entry released.
    /// </summary>
    /// <param name="key">The name of the number's property.</param>
    /// <param name="iterator">The iterator.</param>
    /// <param name="found">The codecs found so far.</param>
    /// <returns>The codecs.</returns>
    [<TailCall>]
    let rec private walk key iterator found =
        match Native.IOIteratorNext iterator with
        | 0u -> List.rev found
        | entry ->
            let codec = codecOf key entry
            Native.IOObjectRelease entry |> ignore
            walk key iterator (Option.toList codec @ found)

    /// <summary>
    /// The codecs of High Definition Audio the registry lists.
    /// </summary>
    /// <returns>The codecs; none on a computer that has none or whose registry cannot be read.</returns>
    let private codecs () =
        guarded ReadDefaultOutput (fun () ->
            let name = Marshal.StringToHGlobalAnsi "IOHDACodecDevice"
            let property = Marshal.StringToHGlobalAnsi "IOHDACodecVendorID"

            try
                let key = Native.CFStringCreateWithCString(0n, property, 0x08000100u)

                let listed =
                    withMemory 8 (fun cell ->
                        match Native.IOServiceGetMatchingServices(0u, Native.IOServiceMatching name, cell) with
                        | 0 ->
                            let iterator = uint32 (Marshal.ReadInt32 cell)
                            let listed = walk key iterator []
                            Native.IOObjectRelease iterator |> ignore
                            listed
                        | _ -> [])

                Native.CFRelease key
                Ok listed
            finally
                Marshal.FreeHGlobal name
                Marshal.FreeHGlobal property)
        |> Result.defaultValue []

    let description =
        { DefaultDevice = fun () -> guarded ReadDefaultOutput (fun () -> number 1u "dOut" "glob")
          NameOf = textOf "lnam"
          MakerOf = textOf "lmak"
          IdentifierOf = textOf "uid "
          TransportOf = stated "tran" "glob"
          RateOf =
            fun device ->
                guarded ReadDefaultOutput (fun () -> property device "nsrt" "glob")
                |> Result.toOption
                |> Option.map (fun bytes -> BitConverter.ToDouble(bytes, 0))
          ChannelsOf =
            fun device ->
                guarded ReadDefaultOutput (fun () -> property device "slay" "outp")
                |> Result.toOption
                |> Option.map channelsOf
          BufferOf = frames "fsiz" "glob"
          LatencyOf = frames "ltnc" "outp"
          SafetyOffsetOf = frames "saft" "outp"
          StreamsOf = streams
          Codecs = codecs
          ListenTo = real.Listen
          UnlistenFrom = real.Unlisten }
