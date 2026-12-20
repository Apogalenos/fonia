open System
open System.Runtime.InteropServices

[<Literal>]
let audioToolbox = "/System/Library/Frameworks/AudioToolbox.framework/AudioToolbox"

[<Literal>]
let coreAudio = "/System/Library/Frameworks/CoreAudio.framework/CoreAudio"

[<DllImport(audioToolbox)>]
extern nativeint AudioComponentFindNext(nativeint after, nativeint description)

[<DllImport(audioToolbox)>]
extern int AudioComponentInstanceNew(nativeint found, nativeint& instance)

[<DllImport(audioToolbox)>]
extern int AudioComponentInstanceDispose(nativeint instance)

[<DllImport(audioToolbox)>]
extern int AudioUnitGetProperty(nativeint unit, uint32 property, uint32 scope, uint32 element, nativeint data, uint32& size)

[<DllImport(audioToolbox)>]
extern int AudioUnitSetProperty(nativeint unit, uint32 property, uint32 scope, uint32 element, nativeint data, uint32 size)

[<DllImport(audioToolbox)>]
extern int AudioUnitInitialize(nativeint unit)

[<DllImport(audioToolbox)>]
extern int AudioUnitUninitialize(nativeint unit)

[<DllImport(coreAudio)>]
extern int AudioObjectGetPropertyData(uint32 object, nativeint address, uint32 qualifierSize, nativeint qualifier, uint32& size, nativeint data)

[<DllImport(coreAudio)>]
extern int AudioObjectGetPropertyDataSize(uint32 object, nativeint address, uint32 qualifierSize, nativeint qualifier, uint32& size)

/// <summary>The four characters of a code as the number the frameworks use.</summary>
/// <param name="text">Four ASCII characters.</param>
/// <returns>The number, first character in the high byte.</returns>
let code text =
    Text.Encoding.ASCII.GetBytes(string text) |> Array.fold (fun total letter -> (total <<< 8) ||| uint32 letter) 0u

/// <summary>A code as its four characters.</summary>
/// <param name="value">The number.</param>
/// <returns>The characters, or the number in hexadecimal when they are not printable.</returns>
let characters value =
    let text = String [| char (value >>> 24); char ((value >>> 16) &&& 255u); char ((value >>> 8) &&& 255u); char (value &&& 255u) |]
    if text |> Seq.forall (fun character -> character >= ' ' && character <= '~') then text else $"0x{value:x8}"

/// <summary>Runs a function on a block of native memory that is freed after it.</summary>
/// <param name="bytes">The size of the block.</param>
/// <param name="work">What is done with the block.</param>
/// <returns>What the work returns.</returns>
let withMemory bytes work =
    let memory = Marshal.AllocHGlobal(nativeint bytes)
    try
        for index in 0 .. bytes - 1 do
            Marshal.WriteByte(memory, index, 0uy)
        work memory
    finally
        Marshal.FreeHGlobal memory

/// <summary>Prints one line of the probe.</summary>
/// <param name="name">What is reported.</param>
/// <param name="value">What was read.</param>
let report name value = printfn "%-44s %s" name value

/// <summary>Reads an AudioStreamBasicDescription from memory into words.</summary>
/// <param name="memory">The address of the description.</param>
/// <returns>The description as one line.</returns>
let describeFormat memory =
    let flags = uint32 (Marshal.ReadInt32(memory, 12))
    let names =
        [ 1u, "Float"; 2u, "BigEndian"; 4u, "SignedInteger"; 8u, "Packed"; 16u, "AlignedHigh"; 32u, "NonInterleaved"; 64u, "NonMixable" ]
        |> List.filter (fun (bit, _) -> flags &&& bit <> 0u)
        |> List.map snd
        |> String.concat "|"
    let rate = BitConverter.Int64BitsToDouble(Marshal.ReadInt64(memory, 0))
    $"rate={rate} id={characters (uint32 (Marshal.ReadInt32(memory, 8)))} flags=0x{flags:x} [{names}] bytesPerPacket={Marshal.ReadInt32(memory, 16)} framesPerPacket={Marshal.ReadInt32(memory, 20)} bytesPerFrame={Marshal.ReadInt32(memory, 24)} channels={Marshal.ReadInt32(memory, 28)} bits={Marshal.ReadInt32(memory, 32)}"

/// <summary>Reads a property of an audio object.</summary>
/// <param name="objectId">The object.</param>
/// <param name="selector">The property's four characters.</param>
/// <param name="scope">The scope's four characters.</param>
/// <param name="capacity">The bytes to read at most.</param>
/// <returns>The status, the bytes read and the data.</returns>
let readObject objectId selector scope capacity =
    withMemory 12 (fun address ->
        Marshal.WriteInt32(address, 0, int (code selector))
        Marshal.WriteInt32(address, 4, int (code scope))
        Marshal.WriteInt32(address, 8, 0)
        let mutable size = 0u
        let sizeStatus = AudioObjectGetPropertyDataSize(objectId, address, 0u, 0n, &size)
        match sizeStatus with
        | 0 ->
            let bytes = min (int size) capacity
            let mutable given = uint32 bytes
            let data = Array.zeroCreate<byte> (max bytes 1)
            let status =
                withMemory (max bytes 1) (fun buffer ->
                    let result = AudioObjectGetPropertyData(objectId, address, 0u, 0n, &given, buffer)
                    Marshal.Copy(buffer, data, 0, bytes)
                    result)
            status, int size, data
        | status -> status, 0, [||])

/// <summary>Reads a property of an audio unit.</summary>
/// <param name="unit">The unit.</param>
/// <param name="property">The property's number.</param>
/// <param name="scope">The scope's number.</param>
/// <param name="capacity">The bytes to read at most.</param>
/// <returns>The status, the bytes read and the data.</returns>
let readUnit unit property scope capacity =
    withMemory capacity (fun buffer ->
        let mutable size = uint32 capacity
        let status = AudioUnitGetProperty(unit, property, scope, 0u, buffer, &size)
        let data = Array.zeroCreate<byte> capacity
        Marshal.Copy(buffer, data, 0, capacity)
        status, int size, data)

let globalScope = 0u
let inputScope = 1u
let outputScope = 2u

let systemObject = 1u

/// <summary>A 32-bit integer from the start of some bytes.</summary>
/// <param name="data">The bytes.</param>
/// <returns>The integer.</returns>
let integerOf data = BitConverter.ToUInt32(data, 0)

/// <summary>A 64-bit float from the start of some bytes.</summary>
/// <param name="data">The bytes.</param>
/// <returns>The float.</returns>
let doubleOf data = BitConverter.ToDouble(data, 0)

/// <summary>Reports a property of the default output device.</summary>
/// <param name="device">The device's identifier.</param>
let reportDevice device =
    let report32 name selector scope =
        match readObject device selector scope 4 with
        | 0, _, data -> report name (string (integerOf data))
        | status, _, _ -> report name $"status {status}"

    match readObject device "tran" "glob" 4 with
    | 0, _, data -> report "device.transportType (code)" (characters (integerOf data))
    | status, _, _ -> report "device.transportType (code)" $"status {status}"

    match readObject device "nsrt" "glob" 8 with
    | 0, _, data -> report "device.nominalSampleRate" (string (doubleOf data))
    | status, _, _ -> report "device.nominalSampleRate" $"status {status}"

    match readObject device "nsr#" "glob" 4096 with
    | 0, size, data ->
        let ranges = [ for index in 0 .. size / 16 - 1 -> BitConverter.ToDouble(data, index * 16), BitConverter.ToDouble(data, index * 16 + 8) ]
        report "device.availableNominalSampleRates" (ranges |> List.map (fun (low, high) -> $"{low}-{high}") |> String.concat " ")
    | status, _, _ -> report "device.availableNominalSampleRates" $"status {status}"

    report32 "device.bufferFrameSize" "fsiz" "glob"

    match readObject device "fsz#" "glob" 16 with
    | 0, _, data -> report "device.bufferFrameSizeRange" $"{doubleOf data} to {BitConverter.ToDouble(data, 8)}"
    | status, _, _ -> report "device.bufferFrameSizeRange" $"status {status}"

    report32 "device.latency (output scope)" "ltnc" "outp"
    report32 "device.safetyOffset (output scope)" "saft" "outp"
    report32 "device.isAlive" "livn" "glob"
    report32 "device.isRunningSomewhere" "gone" "glob"

    match readObject device "slay" "outp" 4096 with
    | 0, _, data ->
        let buffers = int (integerOf data)
        let channels = [ for index in 0 .. buffers - 1 -> BitConverter.ToUInt32(data, 8 + index * 16) ]
        report "device.streamConfiguration (output)" (channels |> List.map (fun count -> $"buffer: {count} channels") |> String.concat "; ")
    | status, _, _ -> report "device.streamConfiguration (output)" $"status {status}"

    match readObject device "stm#" "outp" 64 with
    | 0, size, data ->
        for index in 0 .. size / 4 - 1 do
            let stream = BitConverter.ToUInt32(data, index * 4)
            for name, selector in [ "virtualFormat", "sfmt"; "physicalFormat", "pft " ] do
                match readObject stream selector "glob" 40 with
                | 0, _, format -> withMemory 40 (fun memory -> Marshal.Copy(format, 0, memory, 40); report $"stream{index}.{name}" (describeFormat memory))
                | status, _, _ -> report $"stream{index}.{name}" $"status {status}"
    | status, _, _ -> report "device.streams (output)" $"status {status}"

/// <summary>The shape of a render callback of an output unit.</summary>
type RenderCallback = delegate of nativeint * nativeint * nativeint * uint32 * uint32 * nativeint -> int

/// <summary>The shape of a listener of a property of an audio object.</summary>
type PropertyListener = delegate of uint32 * uint32 * nativeint * nativeint -> int

[<DllImport(coreAudio)>]
extern int AudioObjectAddPropertyListener(uint32 object, nativeint address, nativeint listener, nativeint clientData)

[<DllImport(coreAudio)>]
extern int AudioObjectRemovePropertyListener(uint32 object, nativeint address, nativeint listener, nativeint clientData)

/// <summary>Adds a listener to a property of an audio object and removes it again, without a change being waited for.</summary>
/// <param name="objectId">The object.</param>
/// <param name="selector">The property's four characters.</param>
/// <param name="scope">The scope's four characters.</param>
/// <returns>The status of the adding and the status of the removing.</returns>
let listenAndStop objectId selector scope =
    let listener = PropertyListener(fun _ _ _ _ -> 0)
    let pointer = Marshal.GetFunctionPointerForDelegate listener
    withMemory 12 (fun address ->
        Marshal.WriteInt32(address, 0, int (code selector))
        Marshal.WriteInt32(address, 4, int (code scope))
        Marshal.WriteInt32(address, 8, 0)
        let added = AudioObjectAddPropertyListener(objectId, address, pointer, 0n)
        let removed = AudioObjectRemovePropertyListener(objectId, address, pointer, 0n)
        GC.KeepAlive listener
        added, removed)

/// <summary>Opens the default output unit, reads what it reports and closes it, playing nothing.</summary>
let probe () =
    report "machine" $"{RuntimeInformation.OSDescription} {RuntimeInformation.OSArchitecture}"
    report "runtime" RuntimeInformation.FrameworkDescription

    match readObject systemObject "dOut" "glob" 4 with
    | 0, _, data ->
        let device = integerOf data
        report "system.defaultOutputDevice" (string device)
        reportDevice device
    | status, _, _ -> report "system.defaultOutputDevice" $"status {status}"

    for name, selector in [ "defaultOutputDevice", "dOut"; "devices", "dev#" ] do
        let added, removed = listenAndStop systemObject selector "glob"
        report $"listener on system.{name}: add, remove" $"status {added}, {removed}"

    withMemory 20 (fun description ->
        Marshal.WriteInt32(description, 0, int (code "auou"))
        Marshal.WriteInt32(description, 4, int (code "def "))
        Marshal.WriteInt32(description, 8, int (code "appl"))
        let found = AudioComponentFindNext(0n, description)
        report "audioComponent (auou, def, appl)" (if found = 0n then "not found" else "found")
        let mutable unit = 0n
        let created = AudioComponentInstanceNew(found, &unit)
        report "AudioComponentInstanceNew" $"status {created}"

        match created with
        | 0 ->
            let formatLine scope =
                match readUnit unit 8u scope 40 with
                | 0, _, data -> withMemory 40 (fun memory -> Marshal.Copy(data, 0, memory, 40); describeFormat memory)
                | status, _, _ -> $"status {status}"
            report "unit.streamFormat (input scope, bus 0)" (formatLine inputScope)
            report "unit.streamFormat (output scope, bus 0)" (formatLine outputScope)

            match readUnit unit 2000u globalScope 4 with
            | 0, _, data -> report "unit.currentDevice" (string (integerOf data))
            | status, _, _ -> report "unit.currentDevice" $"status {status}"

            match readUnit unit 14u globalScope 4 with
            | 0, _, data -> report "unit.maximumFramesPerSlice (before initialise)" (string (integerOf data))
            | status, _, _ -> report "unit.maximumFramesPerSlice (before initialise)" $"status {status}"

            for rate in [ 44100.0; 48000.0; 96000.0; 192000.0 ] do
                withMemory 40 (fun format ->
                    Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits rate)
                    Marshal.WriteInt32(format, 8, int (code "lpcm"))
                    Marshal.WriteInt32(format, 12, 1 ||| 8)
                    Marshal.WriteInt32(format, 16, 8)
                    Marshal.WriteInt32(format, 20, 1)
                    Marshal.WriteInt32(format, 24, 8)
                    Marshal.WriteInt32(format, 28, 2)
                    Marshal.WriteInt32(format, 32, 32)
                    report $"unit.setStreamFormat float32 interleaved stereo {rate}" $"status {AudioUnitSetProperty(unit, 8u, inputScope, 0u, format, 40u)}")

            withMemory 40 (fun format ->
                Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits 48000.0)
                Marshal.WriteInt32(format, 8, int (code "lpcm"))
                Marshal.WriteInt32(format, 12, 1 ||| 8 ||| 32)
                Marshal.WriteInt32(format, 16, 4)
                Marshal.WriteInt32(format, 20, 1)
                Marshal.WriteInt32(format, 24, 4)
                Marshal.WriteInt32(format, 28, 1)
                Marshal.WriteInt32(format, 32, 32)
                report "unit.setStreamFormat float32 mono non-interleaved 48000" $"status {AudioUnitSetProperty(unit, 8u, inputScope, 0u, format, 40u)}")

            withMemory 40 (fun format ->
                Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits 48000.0)
                Marshal.WriteInt32(format, 8, int (code "lpcm"))
                Marshal.WriteInt32(format, 12, 4 ||| 8)
                Marshal.WriteInt32(format, 16, 4)
                Marshal.WriteInt32(format, 20, 1)
                Marshal.WriteInt32(format, 24, 4)
                Marshal.WriteInt32(format, 28, 2)
                Marshal.WriteInt32(format, 32, 16)
                report "unit.setStreamFormat int16 stereo 48000" $"status {AudioUnitSetProperty(unit, 8u, inputScope, 0u, format, 40u)}")

            report "unit.streamFormat (input scope) after sets" (formatLine inputScope)

            let callback = RenderCallback(fun _ _ _ _ _ _ -> 0)
            let pointer = Marshal.GetFunctionPointerForDelegate callback
            withMemory 16 (fun record ->
                Marshal.WriteIntPtr(record, 0, pointer)
                Marshal.WriteIntPtr(record, 8, 0n)
                report "unit.setRenderCallback (delegate pointer)" $"status {AudioUnitSetProperty(unit, 23u, globalScope, 0u, record, 16u)}")

            report "AudioUnitInitialize" $"status {AudioUnitInitialize unit}"

            match readUnit unit 14u globalScope 4 with
            | 0, _, data -> report "unit.maximumFramesPerSlice (initialised)" (string (integerOf data))
            | status, _, _ -> report "unit.maximumFramesPerSlice (initialised)" $"status {status}"

            match readUnit unit 12u globalScope 8 with
            | 0, _, data -> report "unit.latency seconds (initialised)" (string (doubleOf data))
            | status, _, _ -> report "unit.latency seconds (initialised)" $"status {status}"

            report "unit.streamFormat (output scope, initialised)" (formatLine outputScope)
            report "AudioUnitUninitialize" $"status {AudioUnitUninitialize unit}"
            GC.KeepAlive callback
            report "AudioComponentInstanceDispose" $"status {AudioComponentInstanceDispose unit}"
        | _ -> ())

probe ()
