module Fonia.IosProbe.Program

open System
open System.Reflection
open System.Runtime.InteropServices
open System.Threading
open AVFoundation
open Foundation
open Microsoft.FSharp.NativeInterop
open ObjCRuntime
open UIKit

/// <summary>
/// The shape of the render callback of an output unit: the context, the action flags, the time stamp, the bus, the frames asked for and the list of buffers to fill; it answers a status, zero for success.
/// </summary>
type RenderCallback = delegate of nativeint * nativeint * nativeint * uint32 * uint32 * nativeint -> int

module Native =

    [<Literal>]
    let audioToolbox = "/System/Library/Frameworks/AudioToolbox.framework/AudioToolbox"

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

module Recording =

    [<Literal>]
    let capacity = 4096

    let calls = ref 0
    let throwAt = ref -1
    let catching = ref false
    let allocating = ref false
    let sink = ref Array.empty<byte>
    let caught = ref 0
    let entered = Array.zeroCreate<int64> capacity
    let left = Array.zeroCreate<int64> capacity
    let threads = Array.zeroCreate<int> capacity
    let pooled = Array.zeroCreate<bool> capacity
    let asked = Array.zeroCreate<uint32> capacity
    let buses = Array.zeroCreate<uint32> capacity
    let flags = Array.zeroCreate<int> capacity
    let contexts = Array.zeroCreate<nativeint> capacity
    let stamps = Array.zeroCreate<nativeint> capacity
    let buffers = Array.zeroCreate<int> capacity
    let widths = Array.zeroCreate<int> capacity
    let sizes = Array.zeroCreate<int> capacity

/// <summary>
/// Prints a line and flushes, so that a run that ends abruptly has still said what it did.
/// </summary>
/// <param name="line">The line.</param>
let say line =
    Console.WriteLine(string line)
    Console.Out.Flush()

/// <summary>
/// Makes the buffers the system lent silent and notes their shape in the recording.
/// </summary>
/// <param name="index">The slot of the call in the recording.</param>
/// <param name="list">The address of the list of buffers.</param>
let private silenceAndNote index list =
    let header = NativePtr.ofNativeInt<int> list
    let count = NativePtr.get header 0
    Recording.buffers[index] <- count

    for buffer in 0 .. min count 8 - 1 do
        let width = NativePtr.get header (2 + 4 * buffer)
        let bytes = NativePtr.get header (3 + 4 * buffer)
        let address = NativePtr.read (NativePtr.ofNativeInt<nativeint> (list + nativeint (16 + 16 * buffer)))

        Recording.widths[index] <- width
        Recording.sizes[index] <- bytes

        match address = 0n || bytes <= 0 with
        | true -> ()
        | false -> Span<byte>(address.ToPointer(), bytes).Clear()

/// <summary>
/// Raises the exception of the probe's planted defect when the call is the one it was told to fail at.
/// </summary>
/// <param name="index">The call's number.</param>
let private misbehave index =
    match Recording.throwAt.Value = index with
    | true -> raise (InvalidOperationException "defect in the callback")
    | false -> ()

/// <summary>
/// The body every route runs when the system calls for samples: it notes the allocation counter of the thread it is on, makes the buffers silent, may fail on purpose, and notes the counter again.
/// </summary>
/// <param name="context">The context the system passes.</param>
/// <param name="flags">The address of the action flags.</param>
/// <param name="stamp">The address of the time stamp.</param>
/// <param name="bus">The bus.</param>
/// <param name="asked">The frames asked for.</param>
/// <param name="list">The address of the list of buffers.</param>
/// <returns>Zero.</returns>
let render context flags stamp bus asked list =
    let index = min (Interlocked.Increment(&Recording.calls.contents) - 1) (Recording.capacity - 1)
    Recording.entered[index] <- GC.GetAllocatedBytesForCurrentThread()
    Recording.asked[index] <- asked
    Recording.buses[index] <- bus
    Recording.contexts[index] <- context
    Recording.stamps[index] <- stamp
    silenceAndNote index list

    match Recording.allocating.Value with
    | true -> Recording.sink.Value <- Array.zeroCreate<byte> 100
    | false -> ()

    match Recording.catching.Value with
    | true ->
        try
            misbehave index
        with :? InvalidOperationException ->
            Interlocked.Increment(&Recording.caught.contents) |> ignore
    | false -> misbehave index

    Recording.left[index] <- GC.GetAllocatedBytesForCurrentThread()
    Recording.threads[index] <- Environment.CurrentManagedThreadId
    Recording.pooled[index] <- Thread.CurrentThread.IsThreadPoolThread
    Recording.flags[index] <- NativePtr.read (NativePtr.ofNativeInt<int> flags)
    0

module Routes =

    /// <summary>
    /// The render callback as a native entry of its own, with no delegate: the runtime makes the entry from the attribute.
    /// </summary>
    /// <param name="context">The context the system passes.</param>
    /// <param name="flags">The address of the action flags.</param>
    /// <param name="stamp">The address of the time stamp.</param>
    /// <param name="bus">The bus.</param>
    /// <param name="asked">The frames asked for.</param>
    /// <param name="list">The address of the list of buffers.</param>
    /// <returns>Zero.</returns>
    [<UnmanagedCallersOnly>]
    let renderUnmanaged context flags stamp bus asked list = render context flags stamp bus asked list

    /// <summary>
    /// The render callback as a static method that a delegate can be made over by reflection, marked as the Mono route requires.
    /// </summary>
    /// <param name="context">The context the system passes.</param>
    /// <param name="flags">The address of the action flags.</param>
    /// <param name="stamp">The address of the time stamp.</param>
    /// <param name="bus">The bus.</param>
    /// <param name="asked">The frames asked for.</param>
    /// <param name="list">The address of the list of buffers.</param>
    /// <returns>Zero.</returns>
    [<MonoPInvokeCallback(typeof<RenderCallback>)>]
    let renderStatic context flags stamp bus asked list = render context flags stamp bus asked list

/// <summary>
/// The four characters of a code as the number the frameworks use.
/// </summary>
/// <param name="text">Four ASCII characters.</param>
/// <returns>The number, the first character in the high byte.</returns>
let private code text =
    Text.Encoding.ASCII.GetBytes(string text) |> Array.fold (fun total letter -> (total <<< 8) ||| int letter) 0

/// <summary>
/// The four characters of a code number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The characters.</returns>
let private characters number =
    [ 24; 16; 8; 0 ] |> List.map (fun shift -> char ((number >>> shift) &&& 0xFF)) |> List.toArray |> String

/// <summary>
/// Makes the result of a call from the status it returned.
/// </summary>
/// <param name="name">The call's name.</param>
/// <param name="status">The status.</param>
/// <returns>Unit for zero, or the call and the status.</returns>
let private outcomeOf name status =
    match status with
    | 0 -> Ok()
    | other -> Error $"{name} returned {other} ({characters other})"

/// <summary>
/// Reads a stream format of a unit and prints it.
/// </summary>
/// <param name="unit">The unit.</param>
/// <param name="label">What the line says it is.</param>
/// <param name="scope">The scope: one for input, two for output.</param>
/// <returns>The rate and the channels it reported, or the failure.</returns>
let private printFormat unit label scope =
    let memory = Marshal.AllocHGlobal 48
    Marshal.WriteInt32(memory, 40, 40)

    try
        Native.AudioUnitGetProperty(unit, 8u, scope, 0u, memory, memory + 40n)
        |> outcomeOf $"AudioUnitGetProperty({label})"
        |> Result.map (fun () ->
            let rate = BitConverter.Int64BitsToDouble(Marshal.ReadInt64 memory)

            say
                $"unit format {label}: rate={rate} id={characters (Marshal.ReadInt32(memory, 8))} flags=0x{Marshal.ReadInt32(memory, 12):x} bytesPerPacket={Marshal.ReadInt32(memory, 16)} framesPerPacket={Marshal.ReadInt32(memory, 20)} bytesPerFrame={Marshal.ReadInt32(memory, 24)} channels={Marshal.ReadInt32(memory, 28)} bits={Marshal.ReadInt32(memory, 32)}"

            rate, Marshal.ReadInt32(memory, 28))
    finally
        Marshal.FreeHGlobal memory

/// <summary>
/// Sets the format the application hands the unit: float32, interleaved, packed.
/// </summary>
/// <param name="unit">The unit.</param>
/// <param name="rate">The rate in hertz.</param>
/// <param name="channels">The channels.</param>
/// <returns>Unit, or the failure.</returns>
let private setClientFormat unit rate channels =
    let format = Marshal.AllocHGlobal 40

    try
        Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits rate)
        Marshal.WriteInt32(format, 8, code "lpcm")
        Marshal.WriteInt32(format, 12, 1 ||| 8)
        Marshal.WriteInt32(format, 16, 4 * channels)
        Marshal.WriteInt32(format, 20, 1)
        Marshal.WriteInt32(format, 24, 4 * channels)
        Marshal.WriteInt32(format, 28, channels)
        Marshal.WriteInt32(format, 32, 32)
        Marshal.WriteInt32(format, 36, 0)
        Native.AudioUnitSetProperty(unit, 8u, 1u, 0u, format, 40u) |> outcomeOf "AudioUnitSetProperty(client format)"
    finally
        Marshal.FreeHGlobal format

/// <summary>
/// Sets the render callback of the unit.
/// </summary>
/// <param name="unit">The unit.</param>
/// <param name="pointer">The native entry of the callback.</param>
/// <returns>Unit, or the failure.</returns>
let private setCallback unit pointer =
    let record = Marshal.AllocHGlobal 16

    try
        Marshal.WriteIntPtr(record, 0, pointer)
        Marshal.WriteIntPtr(record, 8, 0n)
        Native.AudioUnitSetProperty(unit, 23u, 1u, 0u, record, 16u) |> outcomeOf "AudioUnitSetProperty(render callback)"
    finally
        Marshal.FreeHGlobal record

/// <summary>
/// Makes an instance of the RemoteIO output unit.
/// </summary>
/// <returns>The instance, or the failure.</returns>
let private newRemoteIo () =
    let block = Marshal.AllocHGlobal 32

    try
        Marshal.WriteInt32(block, 0, code "auou")
        Marshal.WriteInt32(block, 4, code "rioc")
        Marshal.WriteInt32(block, 8, code "appl")
        Marshal.WriteInt32(block, 12, 0)
        Marshal.WriteInt32(block, 16, 0)

        match Native.AudioComponentFindNext(0n, block) with
        | 0n -> Error "AudioComponentFindNext found no RemoteIO component"
        | found ->
            Native.AudioComponentInstanceNew(found, block + 24n)
            |> outcomeOf "AudioComponentInstanceNew"
            |> Result.map (fun () -> Marshal.ReadIntPtr(block, 24))
    finally
        Marshal.FreeHGlobal block

/// <summary>
/// What the audio session says, one line for each fact.
/// </summary>
/// <param name="label">The moment the lines are for.</param>
/// <returns>The lines.</returns>
let private sessionLines label =
    let session = AVAudioSession.SharedInstance()

    let outputs =
        session.CurrentRoute.Outputs
        |> Array.map (fun port -> $"{port.PortType} {port.PortName}")
        |> String.concat "; "

    [ $"session[{label}] category={session.Category} mode={session.Mode} options={session.CategoryOptions}"
      $"session[{label}] sampleRate={session.SampleRate} preferredSampleRate={session.PreferredSampleRate}"
      $"session[{label}] IOBufferDuration={session.IOBufferDuration} preferredIOBufferDuration={session.PreferredIOBufferDuration}"
      $"session[{label}] outputLatency={session.OutputLatency} inputLatency={session.InputLatency}"
      $"session[{label}] outputChannels={session.OutputNumberOfChannels} maximumOutputChannels={session.MaximumOutputNumberOfChannels}"
      $"session[{label}] otherAudioPlaying={session.OtherAudioPlaying} secondaryAudioShouldBeSilencedHint={session.SecondaryAudioShouldBeSilencedHint}"
      $"session[{label}] route outputs={outputs}" ]

/// <summary>
/// Prints what the audio session says.
/// </summary>
/// <param name="label">The moment the lines are for.</param>
let private printSession label = sessionLines label |> List.iter say

/// <summary>
/// Makes the session ambient and active, as the conservative default of the plan, and prints what the system answered.
/// </summary>
/// <returns>Unit, or the system's refusal.</returns>
let private activateSession () =
    let session = AVAudioSession.SharedInstance()
    let categoryError = session.SetCategory AVAudioSessionCategory.Ambient
    let categorised = isNull categoryError
    say $"session SetCategory(Ambient) -> {categorised} {categoryError}"
    let activated, activationError = session.SetActive true
    say $"session SetActive(true) -> {activated} {activationError}"

    match categorised && activated with
    | true -> Ok()
    | false -> Error "the session refused"

/// <summary>
/// Prints a summary of what the callback recorded, in three windows, with the first call apart.
/// </summary>
let private summarise () =
    let total = Recording.calls.Value
    let calls = min total Recording.capacity
    say $"callbacks: {total} (recorded {calls})"

    match calls < 8 with
    | true -> say "too few callbacks to summarise"
    | false ->
        let used = [ 0 .. calls - 1 ]
        let distinct values = used |> List.map values |> List.distinct |> List.sort

        say $"frames asked: {distinct (fun call -> Recording.asked[call])}"
        say $"buses: {distinct (fun call -> Recording.buses[call])} flags in: {distinct (fun call -> Recording.flags[call])}"
        say $"buffer lists: count {distinct (fun call -> Recording.buffers[call])} channels {distinct (fun call -> Recording.widths[call])} bytes {distinct (fun call -> Recording.sizes[call])}"
        say $"contexts: {distinct (fun call -> int Recording.contexts[call])} threads: {distinct (fun call -> Recording.threads[call])} threadPool: {distinct (fun call -> Recording.pooled[call])} probe thread: {Environment.CurrentManagedThreadId}"
        say $"first call: body allocated {Recording.left[0] - Recording.entered[0]} bytes; between the first and the second {Recording.entered[1] - Recording.left[0]} bytes"
        let size = (calls - 2) / 3

        [ 0 .. 2 ]
        |> List.iter (fun window ->
            let first = 1 + window * size
            let members = [ first .. first + size - 1 ]
            let body = members |> List.sumBy (fun call -> Recording.left[call] - Recording.entered[call])
            let between = members |> List.sumBy (fun call -> Recording.entered[call + 1] - Recording.left[call])
            say $"window {window + 1}: calls {first} to {first + size - 1}: body {body} bytes, between calls {between} bytes")

/// <summary>
/// The native entry of a route, and the object that must be kept alive for as long as the system may call it.
/// </summary>
/// <param name="route">The route's name.</param>
/// <returns>The pointer and the object to keep, or why there is none.</returns>
let private entryOf route =
    let routes = Assembly.GetExecutingAssembly().GetType "Fonia.IosProbe.Program+Routes"

    try
        match route with
        | "delegate" ->
            let callback = RenderCallback(fun context flags stamp bus asked list -> render context flags stamp bus asked list)
            Ok(Marshal.GetFunctionPointerForDelegate callback, box callback)
        | "static" ->
            let callback = Delegate.CreateDelegate(typeof<RenderCallback>, routes.GetMethod "renderStatic")
            Ok(Marshal.GetFunctionPointerForDelegate callback, box callback)
        | "unmanaged" -> Ok(routes.GetMethod("renderUnmanaged").MethodHandle.GetFunctionPointer(), null)
        | other -> Error $"no route named {other}"
    with
    | :? NotSupportedException as failure -> Error $"NotSupportedException: {failure.Message}"
    | :? InvalidOperationException as failure -> Error $"InvalidOperationException: {failure.Message}"
    | :? ArgumentException as failure -> Error $"ArgumentException: {failure.Message}"
    | :? MarshalDirectiveException as failure -> Error $"MarshalDirectiveException: {failure.Message}"

/// <summary>
/// Runs the steps in order and stops at the first failure.
/// </summary>
/// <param name="steps">Each step's name and the call, which answers a status.</param>
/// <returns>Unit, or the first failure.</returns>
let private sequence steps =
    steps
    |> List.fold (fun outcome (name, step) -> outcome |> Result.bind (fun () -> step () |> outcomeOf name)) (Ok())

/// <summary>
/// Opens the RemoteIO unit with the callback of a route, runs it silent for a time, and closes it.
/// </summary>
/// <param name="route">The route's name.</param>
/// <param name="seconds">How long the unit runs.</param>
/// <param name="fromHardware">Whether the client format takes the rate and channels the unit reports on its hardware side after initialising, instead of the session's.</param>
/// <returns>Unit, or the first failure.</returns>
let private runUnit route seconds fromHardware =
    entryOf route
    |> Result.bind (fun (pointer, keep) ->
        say $"route {route}: entry point 0x{pointer:x}"
        let session = AVAudioSession.SharedInstance()

        newRemoteIo ()
        |> Result.bind (fun unit ->
            let formatted =
                match fromHardware with
                | true ->
                    Native.AudioUnitInitialize unit
                    |> outcomeOf "AudioUnitInitialize"
                    |> Result.bind (fun () -> printFormat unit "bus 0 output scope (the hardware side, initialised)" 2u)
                    |> Result.bind (fun (rate, channels) ->
                        Native.AudioUnitUninitialize unit
                        |> outcomeOf "AudioUnitUninitialize"
                        |> Result.bind (fun () -> setClientFormat unit rate channels))
                | false ->
                    printFormat unit "bus 0 input scope (what the application hands)" 1u
                    |> Result.bind (fun _ -> printFormat unit "bus 0 output scope (the hardware side)" 2u)
                    |> Result.bind (fun _ -> setClientFormat unit session.SampleRate (int session.OutputNumberOfChannels))

            let outcome =
                formatted
                |> Result.bind (fun () -> printFormat unit "bus 0 input scope after setting" 1u)
                |> Result.bind (fun _ -> setCallback unit pointer)
                |> Result.bind (fun () -> Native.AudioUnitInitialize unit |> outcomeOf "AudioUnitInitialize")
                |> Result.bind (fun () -> printFormat unit "bus 0 input scope after initialising" 1u)
                |> Result.bind (fun _ -> printFormat unit "bus 0 output scope after initialising" 2u)
                |> Result.bind (fun _ -> Native.AudioOutputUnitStart unit |> outcomeOf "AudioOutputUnitStart")

            match outcome with
            | Ok() ->
                Thread.Sleep(int (seconds * 1000.0))
                printSession "while running"
                Native.AudioOutputUnitStop unit |> outcomeOf "AudioOutputUnitStop" |> ignore
                Thread.Sleep 100
                sequence
                    [ "AudioUnitUninitialize", (fun () -> Native.AudioUnitUninitialize unit)
                      "AudioComponentInstanceDispose", (fun () -> Native.AudioComponentInstanceDispose unit) ]
                |> Result.map (fun () -> GC.KeepAlive keep)
            | Error message ->
                Native.AudioComponentInstanceDispose unit |> ignore
                GC.KeepAlive keep
                Error message))

/// <summary>
/// Builds an engine with a source node whose render handler is the probe's body, runs it silent for a time, and stops it.
/// </summary>
/// <param name="seconds">How long the engine runs.</param>
/// <param name="interleaved">Whether the source node's format is interleaved.</param>
/// <returns>Unit, or the engine's refusal.</returns>
let private runEngine seconds interleaved =
    let engine = new AVAudioEngine()
    let hardware = engine.OutputNode.GetBusOutputFormat 0un
    say $"engine output node format: rate={hardware.SampleRate} channels={hardware.ChannelCount} interleaved={hardware.Interleaved} common={hardware.CommonFormat}"
    let format = new AVAudioFormat(AVAudioCommonFormat.PCMFloat32, hardware.SampleRate, hardware.ChannelCount, interleaved)
    let handler = AVAudioSourceNodeRenderHandlerRaw(fun silence stamp frames list -> render 0n silence stamp 0u frames list)
    let node = new AVAudioSourceNode(format, handler)
    engine.AttachNode node
    engine.Connect(node, engine.MainMixerNode, format)
    engine.Prepare()
    let started, failure = engine.StartAndReturnError()
    say $"engine StartAndReturnError -> {started} {failure}"

    match started with
    | true ->
        Thread.Sleep(int (seconds * 1000.0))
        printSession "while running"
        engine.Stop()
        GC.KeepAlive handler
        GC.KeepAlive node
        Ok()
    | false -> Error "the engine did not start"

/// <summary>
/// What the system says of the runtime this program runs on.
/// </summary>
let private printRuntime () =
    say $"runtime: {RuntimeInformation.FrameworkDescription} {RuntimeInformation.ProcessArchitecture} on {RuntimeInformation.OSDescription}"
    let mono = not (isNull (Type.GetType "Mono.RuntimeStructs"))
    say $"runtime: monoRuntimeType={mono} dynamicCodeSupported={System.Runtime.CompilerServices.RuntimeFeature.IsDynamicCodeSupported} dynamicCodeCompiled={System.Runtime.CompilerServices.RuntimeFeature.IsDynamicCodeCompiled} coreLib={typeof<obj>.Assembly.GetName().Name}"
    say $"device: {UIDevice.CurrentDevice.Model} {UIDevice.CurrentDevice.SystemName} {UIDevice.CurrentDevice.SystemVersion} arch={ObjCRuntime.Runtime.Arch}"

/// <summary>
/// The value of a named argument of the launch.
/// </summary>
/// <param name="arguments">The launch arguments as names and values.</param>
/// <param name="name">The name.</param>
/// <returns>The value, if the name is given.</returns>
let private argument arguments name = Map.tryFind name arguments

/// <summary>
/// Runs what the launch arguments ask for and prints what it found.
/// </summary>
/// <param name="arguments">The launch arguments.</param>
let private execute arguments =
    say "PROBE-START"
    printRuntime ()
    printSession "before"

    let seconds = argument arguments "seconds" |> Option.map float |> Option.defaultValue 1.5
    Recording.throwAt.Value <- argument arguments "throw" |> Option.map int |> Option.defaultValue -1
    Recording.catching.Value <- argument arguments "catch" = Some "1"
    Recording.allocating.Value <- argument arguments "allocate" = Some "1"

    let interruptions = ref 0
    let routeChanges = ref 0
    let first = AVAudioSession.Notifications.ObserveInterruption(fun _ _ -> Interlocked.Increment(&interruptions.contents) |> ignore)
    let second = AVAudioSession.Notifications.ObserveRouteChange(fun _ _ -> Interlocked.Increment(&routeChanges.contents) |> ignore)

    let outcome =
        activateSession ()
        |> Result.bind (fun () ->
            printSession "after activation"

            match argument arguments "route" with
            | None -> Ok()
            | Some "engine" -> runEngine seconds (argument arguments "interleaved" = Some "1")
            | Some route -> runUnit route seconds (argument arguments "client" = Some "hardware"))

    summarise ()
    say $"caught inside the callback: {Recording.caught.Value}"
    say $"notifications seen: interruptions={interruptions.Value} routeChanges={routeChanges.Value}"
    GC.KeepAlive first
    GC.KeepAlive second

    match outcome with
    | Ok() -> say "PROBE-DONE ok"
    | Error message -> say $"PROBE-DONE failed: {message}"

/// <summary>
/// The application delegate iOS requires: it runs the probe at launch and ends the process.
/// </summary>
[<Register("AppDelegate")>]
type AppDelegate() =
    inherit UIApplicationDelegate()

    /// <summary>
    /// Runs the probe on a thread of its own, so that the launch returns.
    /// </summary>
    /// <returns>True.</returns>
    override _.FinishedLaunching(_, _) =
        let arguments =
            NSProcessInfo.ProcessInfo.Arguments
            |> Array.choose (fun text ->
                match text.Split '=' with
                | [| name; value |] -> Some(name, value)
                | _ -> None)
            |> Map.ofArray

        Thread(fun () ->
            execute arguments
            exit 0)
            .Start()

        true

/// <summary>
/// The program's entry: hands the process to the application loop.
/// </summary>
/// <param name="arguments">The command line.</param>
/// <returns>The loop's result.</returns>
[<EntryPoint>]
let main arguments =
    UIApplication.Main(arguments, null, typeof<AppDelegate>)
    0
