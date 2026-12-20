module Fonia.WebCheck.Program

open System
open System.IO
open System.Reflection
open System.Runtime.InteropServices.JavaScript
open System.Threading.Tasks
open Fonia.Device
open Fonia.Device.Browser
open Fonia.Engine
open Fonia.Output
open Fonia.Primitives
open Fonia.Engine.Tests
open Fonia.Engine.Tests.ScriptReader

/// <summary>
/// Binds a function of the check's own script.
/// </summary>
/// <param name="name">The function's name.</param>
/// <param name="signature">The return type and then the argument types.</param>
/// <returns>The binding.</returns>
let private bind name signature =
    JSFunctionBinding.BindJSFunction(name, "check.js", ReadOnlySpan<JSMarshalerType>(Array.ofList signature))

/// <summary>
/// Calls a bound function with a buffer of marshalled arguments.
/// </summary>
/// <param name="binding">The binding.</param>
/// <param name="count">The number of arguments.</param>
/// <param name="put">Writes the arguments from slot two on.</param>
/// <returns>The buffer, whose slot one holds the result.</returns>
let private invoke binding count put =
    let arguments = Array.zeroCreate<JSMarshalerArgument> (count + 2)
    arguments[0].Initialize()
    arguments[1].Initialize()
    put arguments
    JSFunctionBinding.InvokeJS(binding, Span<JSMarshalerArgument>(arguments))
    arguments

let private reportBinding = bind "report" [ JSMarshalerType.Void; JSMarshalerType.String ]
let private queryBinding = bind "query" [ JSMarshalerType.String; JSMarshalerType.String ]
let private whenGestureBinding = bind "whenGesture" [ JSMarshalerType.Void; JSMarshalerType.Action() ]
let private planBinding = bind "plan" [ JSMarshalerType.Void; JSMarshalerType.Int32; JSMarshalerType.Int32 ]
let private createOfflineBinding = bind "createOffline" [ JSMarshalerType.JSObject ]
let private createRealtimeBinding = bind "createRealtime" [ JSMarshalerType.JSObject ]
let private renderBinding = bind "renderLast" [ JSMarshalerType.Task() ]
let private renderedBytesBinding = bind "renderedBytes" [ JSMarshalerType.Array JSMarshalerType.Byte ]
let private capturedFramesBinding = bind "capturedFrames" [ JSMarshalerType.Int32 ]
let private takeCapturedBinding = bind "takeCaptured" [ JSMarshalerType.Array JSMarshalerType.Byte ]

/// <summary>
/// Prints a line to the page and the console.
/// </summary>
/// <param name="line">The line.</param>
/// <returns>Unit.</returns>
let private report line = invoke reportBinding 1 (fun arguments -> arguments[2].ToJS(string line)) |> ignore

/// <summary>
/// A parameter of the page's address, or nothing when it has none.
/// </summary>
/// <param name="name">The parameter's name.</param>
/// <returns>The value.</returns>
let private query name =
    let results = invoke queryBinding 1 (fun arguments -> arguments[2].ToJS(string name))
    let cell = ref ""
    results[1].ToManaged(&cell.contents)
    cell.Value

/// <summary>
/// The number of frames the tap has captured.
/// </summary>
/// <returns>The frames.</returns>
let private capturedFrames () =
    let results = invoke capturedFramesBinding 0 ignore
    let cell = ref 0
    results[1].ToManaged(&cell.contents)
    cell.Value

/// <summary>
/// The samples of a block of bytes the page sent.
/// </summary>
/// <param name="bytes">The bytes, four to a sample.</param>
/// <returns>The samples.</returns>
let private floatsOf bytes =
    let floats = Array.zeroCreate<float32> (Array.length bytes / 4)
    Buffer.BlockCopy(bytes, 0, floats, 0, Array.length floats * 4)
    floats

/// <summary>
/// Everything the tap has captured.
/// </summary>
/// <returns>The samples.</returns>
let private takeCaptured () =
    let results = invoke takeCapturedBinding 0 ignore
    let cell = ref Array.empty<byte>
    results[1].ToManaged(&cell.contents)
    floatsOf cell.Value

/// <summary>
/// The stored script of a score, read from the assembly.
/// </summary>
/// <param name="name">The score's name.</param>
/// <returns>The script.</returns>
let private scriptOf name =
    use stream = Assembly.GetExecutingAssembly().GetManifestResourceStream $"score-{name}.script"
    use reader = new StreamReader(stream)

    reader.ReadToEnd().Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> List.ofArray
    |> List.map (fun line -> line.Split ' ' |> List.ofArray)
    |> parse (fun _ _ -> failwith "the check's scores replace no definition")

/// <summary>
/// The engine of the specification's definitions at the score's rate, with every event of the script pending, and buffers for the whole score.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The engine, the buffers and the length in samples.</returns>
let private engineOf script =
    let definitions =
        match Score.definitions 48000 (ReferenceDefinitions.written ()) with
        | Ok made -> made
        | Error faults -> failwith $"the definitions did not compile: {faults}"

    let total =
        script.ScriptCommands
        |> List.sumBy (fun command ->
            match command with
            | Advance length -> int (length / 1L<sample>)
            | Deliver _ -> 0)

    let events =
        script.ScriptCommands
        |> List.choose (fun command ->
            match command with
            | Deliver scheduled -> Some scheduled
            | Advance _ -> None)

    match Engine.create 48000 script.ScriptCapacity (float (int (script.ScriptFade / 1L<sample>)) / 48000.0) definitions with
    | Error refused -> failwith $"the engine was refused: {refused}"
    | Ok engine ->
        let entered = Engine.enter events engine

        match Lent.make total 24 entered with
        | Ok lent -> entered, lent, total
        | Error refused -> failwith $"the buffers were refused: {refused}"

/// <summary>
/// The score rendered offline in one call: the oracle of every comparison.
/// </summary>
/// <param name="name">The score's name.</param>
/// <returns>The samples.</returns>
let private rendered name =
    let engine, lent, total = engineOf (scriptOf name)
    let output = Array.zeroCreate<float32> total

    match Advance.advance lent total (Memory<float32>(output)) engine with
    | Ok _ -> output
    | Error fault -> failwith $"the render was refused: {fault}"

/// <summary>
/// How many samples differ in their bits, and the first that does.
/// </summary>
/// <param name="expected">The render.</param>
/// <param name="actual">What the browser delivered.</param>
/// <returns>The count of different samples among the first of the render, the first index, and the largest difference.</returns>
let private differences expected actual =
    let pairs = Array.truncate (Array.length expected) (Array.append actual (Array.zeroCreate (max 0 (Array.length expected - Array.length actual))))

    let different =
        Array.zip expected pairs
        |> Array.mapi (fun index (a, b) -> index, a, b)
        |> Array.filter (fun (_, a, b) -> BitConverter.SingleToUInt32Bits a <> BitConverter.SingleToUInt32Bits b)

    let first =
        match different with
        | [||] -> -1
        | _ -> (fun (index, _, _) -> index) different[0]

    let largest = different |> Array.fold (fun best (_, a, b) -> max best (abs (float a - float b))) 0.0
    Array.length different, first, largest

/// <summary>
/// Opens the backend over a page, with the score's request.
/// </summary>
/// <param name="page">The page.</param>
/// <param name="ringFrames">The ring's frames.</param>
/// <returns>A task that ends with the opened device or its refusal.</returns>
let private opened page ringFrames =
    let request = { Request.automatic 7UL with AskedRate = RateOf 48000; AskedChannels = ChannelsOf 1; AskedEncoding = EncodingOf FloatingPoint32 }
    BrowserDevice.openWith page { RingFrames = ringFrames; ChunkFrames = 1024 } request

/// <summary>
/// What the check prints of a comparison.
/// </summary>
/// <param name="expected">The render.</param>
/// <param name="actual">What the browser delivered.</param>
/// <returns>The text, and whether the samples are equal bit for bit.</returns>
let private verdict expected actual =
    let count, first, largest = differences expected actual
    let peak = expected |> Array.fold (fun best sample -> max best (abs sample)) 0.0f
    $"frames={Array.length expected} delivered={Array.length actual} differing={count} first={first} largestDifference={largest} peak={peak}", (count = 0 && Array.length actual >= Array.length expected)

/// <summary>
/// What a latency answer says, on one line: each figure with its cover and its amount.
/// </summary>
/// <param name="answer">What the device says of its latency.</param>
/// <returns>The text.</returns>
let private latencyTold answer =
    match answer with
    | LatencyReported latency ->
        Latency.figures latency
        |> List.map (fun figure ->
            match figure.Amount with
            | Amount.InSeconds seconds -> $"{figure.Covers} {seconds} s"
            | Amount.InFrames frames -> $"{figure.Covers} {frames} frames")
        |> String.concat "; "
    | LatencyNotReported -> "not reported"
    | LatencyNotYetKnown -> "not yet known"

/// <summary>
/// Whether a latency answer is a reported latency whose figures are all told in seconds and positive.
/// </summary>
/// <param name="answer">What the device says of its latency.</param>
/// <returns>True when it is.</returns>
let private latencyInSeconds answer =
    match answer with
    | LatencyReported latency ->
        Latency.figures latency
        |> List.forall (fun figure ->
            match figure.Amount with
            | Amount.InSeconds seconds -> seconds > 0.0
            | Amount.InFrames _ -> false)
    | LatencyNotReported
    | LatencyNotYetKnown -> false

/// <summary>
/// Plays a score through the backend into an offline context whose ring holds the whole score, and compares what the context rendered with the render.
/// </summary>
/// <param name="name">The score's name.</param>
/// <param name="forceMessages">Whether the page says it is not isolated.</param>
/// <returns>A task that ends with whether the samples are equal bit for bit.</returns>
let private offline name forceMessages =
    task {
        let engine, lent, total = engineOf (scriptOf name)
        let expected = rendered name
        invoke planBinding 2 (fun arguments -> arguments[2].ToJS 48000; arguments[3].ToJS total) |> ignore
        let page = BrowserSystem.pageOver createOfflineBinding
        let page = { page with Isolated = (match forceMessages with | true -> (fun () -> false) | false -> page.Isolated) }
        let! made = opened page total

        match made with
        | Error fault ->
            report $"OFFLINE {name} refused: {fault}"
            return false
        | Ok device ->
            let pull = EnginePull.make lent 1024 engine
            let started = Result.isOk (device.Device.Start pull.Source)
            device.Resume() |> ignore
            let written = Seq.sum (Seq.init (total / 1024 + 3) (fun _ -> device.Tick()))
            let results = invoke renderBinding 0 ignore
            let cell = ref Task.CompletedTask
            results[1].ToManaged(&cell.contents)
            do! cell.Value
            let fetched = invoke renderedBytesBinding 0 ignore
            let bytes = ref Array.empty<byte>
            fetched[1].ToManaged(&bytes.contents)
            let samples = floatsOf bytes.Value
            let text, equal = verdict expected samples
            report $"OFFLINE {name} delivery={device.Delivery} started={started} written={written} {text} equal={equal}"
            do! device.Close()
            return equal
    }

/// <summary>
/// Plays a score in real time through the backend into a real-time context with a tap behind the node, after a gesture, and compares what the tap heard with the render.
/// </summary>
/// <param name="name">The score's name.</param>
/// <param name="forceMessages">Whether the page says it is not isolated.</param>
/// <returns>A task that ends with whether the samples are equal bit for bit.</returns>
let private realtime name forceMessages =
    task {
        let engine, lent, total = engineOf (scriptOf name)
        let expected = rendered name
        invoke planBinding 2 (fun arguments -> arguments[2].ToJS 48000; arguments[3].ToJS total) |> ignore
        let page = BrowserSystem.pageOver createRealtimeBinding
        let page = { page with Isolated = (match forceMessages with | true -> (fun () -> false) | false -> page.Isolated) }
        let! made = opened page 12000

        match made with
        | Error fault ->
            report $"REALTIME {name} refused: {fault}"
            return false
        | Ok device ->
            let pull = EnginePull.make lent 1024 engine
            let started = Result.isOk (device.Device.Start pull.Source)
            Seq.iter (fun _ -> device.Tick() |> ignore) (Seq.init 20 id)
            let pressed = TaskCompletionSource<unit>()

            invoke whenGestureBinding 1 (fun arguments ->
                arguments[2].ToJS(Action(fun () ->
                    device.Resume() |> ignore
                    pressed.SetResult())))
            |> ignore

            report $"REALTIME {name} waiting for a gesture"
            do! pressed.Task
            let stop = BrowserSystem.pumpEvery 10 device.Tick

            for _ in 1..200 do
                match capturedFrames () >= total + 1024 with
                | true -> ()
                | false -> do! Task.Delay 100

            stop ()
            let samples = takeCaptured ()
            let text, equal = verdict expected samples
            let latency = device.Device.Latency()
            report $"REALTIME {name} delivery={device.Delivery} rate={device.Device.Granted.GrantedRate} started={started} underruns={device.Underruns()} events={device.Device.TakeEvents()} state={device.Device.State()} latency={latency} {text} equal={equal}"
            report $"LATENCY {name} inSeconds={latencyInSeconds latency} told=[{latencyTold latency}]"
            do! device.Close()
            return equal
    }

/// <summary>
/// The whole check: the crossing, then each score offline and in real time.
/// </summary>
/// <returns>A task that ends when the check is done.</returns>
let private check () =
    task {
        report "CHECK-START"
        let! loaded = BrowserSystem.load ()

        let crossed =
            match loaded, BrowserSystem.crossedVersion () with
            | Ok _, Ok version ->
                report $"CROSSING version={version} expected={Protocol.version} ok={(version = Protocol.version)}"
                version = Protocol.version
            | Error fault, _
            | _, Error fault ->
                report $"CROSSING refused: {fault}"
                false

        let forceMessages = (query "delivery" = "messages")
        let allEqual = ref crossed

        for name in [ "chord"; "echo-release" ] do
            let! equal = offline name forceMessages
            allEqual.Value <- allEqual.Value && equal

        for name in [ "chord" ] do
            let! equal = realtime name forceMessages
            allEqual.Value <- allEqual.Value && equal

        report $"CHECK-DONE equal={allEqual.Value}"
    }

/// <summary>
/// The program's entry: starts the check and a watch that prints what ends it, if it faults.
/// </summary>
/// <returns>Zero.</returns>
[<EntryPoint>]
let main _ =
    let supervised =
        task {
            let pending = check ()
            let! _ = Task.WhenAny(pending, Task.Delay 100000)

            match pending.IsFaulted with
            | true -> report $"CHECK-FAULT {pending.Exception.InnerException}"
            | false -> ()
        }

    supervised |> ignore
    0
