namespace Fonia.Device.CoreAudio

open System
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open Fonia.Device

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

    [<DllImport(audioToolbox)>]
    extern int AudioQueueNewOutput(nativeint format, nativeint returned, nativeint context, nativeint loop, nativeint mode, uint32 flags, nativeint queue)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueAllocateBuffer(nativeint queue, uint32 bytes, nativeint buffer)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueEnqueueBufferWithParameters(nativeint queue, nativeint buffer, uint32 packets, nativeint descriptions, uint32 trimmedAtStart, uint32 trimmedAtEnd, uint32 parameters, nativeint values, nativeint start, nativeint actualStart)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueGetCurrentTime(nativeint queue, nativeint timeline, nativeint time, nativeint discontinuity)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueStart(nativeint queue, nativeint start)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueStop(nativeint queue, byte immediate)

    [<DllImport(audioToolbox)>]
    extern int AudioQueueDispose(nativeint queue, byte immediate)

    [<Literal>]
    let system = "/usr/lib/libSystem.B.dylib"

    [<DllImport(system)>]
    extern nativeint pthread_self()

    [<DllImport(system)>]
    extern uint32 pthread_mach_thread_np(nativeint thread)

    [<DllImport(system)>]
    extern int thread_policy_set(uint32 thread, uint32 flavour, nativeint policy, uint32 count)

    [<DllImport(system)>]
    extern int mach_timebase_info(nativeint info)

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
    /// Makes an output queue on the default output device.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="channels">The channels.</param>
    /// <param name="returned">The delegate, kept alive by the caller for as long as the queue lives.</param>
    /// <returns>The queue, or the failure.</returns>
    /// <remarks>The queue calls the delegate on a thread of its own, since no run loop is named.</remarks>
    let private newQueue rate channels returned =
        guarded NewQueue (fun () ->
            withMemory 48 (fun format ->
                Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits rate)
                Marshal.WriteInt32(format, 8, code "lpcm")
                Marshal.WriteInt32(format, 12, 1 ||| 8)
                Marshal.WriteInt32(format, 16, 4 * channels)
                Marshal.WriteInt32(format, 20, 1)
                Marshal.WriteInt32(format, 24, 4 * channels)
                Marshal.WriteInt32(format, 28, channels)
                Marshal.WriteInt32(format, 32, 32)

                Native.AudioQueueNewOutput(format, Marshal.GetFunctionPointerForDelegate<BufferReturned> returned, 0n, 0n, 0n, 0u, format + 40n)
                |> outcomeOf NewQueue
                |> Result.map (fun () -> Marshal.ReadIntPtr(format, 40))))

    /// <summary>
    /// Makes a buffer of a queue.
    /// </summary>
    /// <param name="queue">The queue.</param>
    /// <param name="bytes">The bytes it holds.</param>
    /// <returns>The buffer, or the failure.</returns>
    let private allocate queue bytes =
        guarded AllocateBuffer (fun () ->
            withMemory 8 (fun cell ->
                Native.AudioQueueAllocateBuffer(queue, uint32 bytes, cell)
                |> outcomeOf AllocateBuffer
                |> Result.map (fun () -> Marshal.ReadIntPtr cell)))

    /// <summary>
    /// Hands a buffer to a queue.
    /// </summary>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer.</param>
    /// <param name="start">The sample time it begins at, or not a number for after the last one.</param>
    /// <returns>The status and the sample time it begins at.</returns>
    /// <remarks>The two time stamps of 64 bytes are on the stack: this runs for every buffer.</remarks>
    let private enqueue queue buffer start =
        let stamps = NativePtr.toNativeInt (NativePtr.stackalloc<int64> 16)
        Span<byte>(stamps.ToPointer(), 128).Clear()

        let wanted =
            match Double.IsNaN start with
            | true -> 0n
            | false ->
                Marshal.WriteInt64(stamps, 0, BitConverter.DoubleToInt64Bits start)
                Marshal.WriteInt32(stamps, 56, 1)
                stamps

        let status = Native.AudioQueueEnqueueBufferWithParameters(queue, buffer, 0u, 0n, 0u, 0u, 0u, 0n, wanted, stamps + 64n)
        struct (status, BitConverter.Int64BitsToDouble(Marshal.ReadInt64(stamps, 64)))

    /// <summary>
    /// Starts a queue, again after a short wait for as long as the system says that it is busy with a change of its hardware.
    /// </summary>
    /// <param name="queue">The queue.</param>
    /// <param name="tries">The tries left.</param>
    /// <returns>The status of the last try.</returns>
    /// <remarks>AudioQueue.h asks for this of a caller that is answered kAudioQueueErr_CannotStartYet.</remarks>
    [<TailCall>]
    let rec private started queue tries =
        match Native.AudioQueueStart(queue, 0n), tries with
        | -66665, left when left > 1 ->
            Threading.Thread.Sleep 10
            started queue (left - 1)
        | status, _ -> status

    /// <summary>
    /// The sample time of a queue that is heard now.
    /// </summary>
    /// <param name="queue">The queue.</param>
    /// <returns>The status and the time.</returns>
    let private now queue =
        let stamp = NativePtr.toNativeInt (NativePtr.stackalloc<int64> 8)
        Span<byte>(stamp.ToPointer(), 64).Clear()
        let status = Native.AudioQueueGetCurrentTime(queue, 0n, stamp, 0n)
        struct (status, BitConverter.Int64BitsToDouble(Marshal.ReadInt64 stamp))

    /// <summary>
    /// Runs the calling thread by the system's time constraint policy: so much work in each period, done before the period ends, and interruptible.
    /// </summary>
    /// <param name="milliseconds">The period: the length of the sound a turn makes.</param>
    /// <returns>Whether the system agreed.</returns>
    /// <remarks>
    /// The work stated is half the period, held to fifty milliseconds, the most the system takes. The numbers are in ticks of the system's clock, whose length `mach_timebase_info` gives as a fraction of nanoseconds.
    /// </remarks>
    let private constrained milliseconds =
        withMemory 24 (fun memory ->
            match Native.mach_timebase_info memory with
            | 0 ->
                let ticks = 1.0e6 * float (Marshal.ReadInt32(memory, 4)) / float (Marshal.ReadInt32 memory)
                let period = max 1.0 (min 100.0 milliseconds)
                Marshal.WriteInt32(memory, 8, int (period * ticks))
                Marshal.WriteInt32(memory, 12, int (min 50.0 (period / 2.0) * ticks))
                Marshal.WriteInt32(memory, 16, int (period * ticks))
                Marshal.WriteInt32(memory, 20, 1)
                Native.thread_policy_set(Native.pthread_mach_thread_np (Native.pthread_self ()), 2u, memory + 8n, 4u) = 0
            | _ -> false)

    /// <summary>
    /// The means to run a thread that makes sound ahead of ordinary ones.
    /// </summary>
    /// <param name="milliseconds">The length of the sound the thread makes in a turn.</param>
    /// <returns>The means: the time constraint policy, and the standard policy to give it back.</returns>
    let private urgency milliseconds =
        { Raise = fun () -> constrained milliseconds
          Lower = fun () -> Native.thread_policy_set(Native.pthread_mach_thread_np (Native.pthread_self ()), 1u, 0n, 0u) |> ignore
          Milliseconds = fun () -> Environment.TickCount64 }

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
            New = newQueue
            Allocate = allocate
            Enqueue = enqueue
            Now = now
            Start = fun queue -> guarded StartQueue (fun () -> started queue 20 |> outcomeOf StartQueue)
            Stop = fun queue -> guarded StopQueue (fun () -> Native.AudioQueueStop(queue, 1uy) |> outcomeOf StopQueue)
            Dispose = fun queue -> guarded DisposeQueue (fun () -> Native.AudioQueueDispose(queue, 1uy) |> outcomeOf DisposeQueue)
            Urgency = urgency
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
