namespace Fonia.Device.Browser

open System
open System.IO
open System.Reflection
open System.Runtime.InteropServices
open System.Runtime.InteropServices.JavaScript
open System.Text
open System.Threading
open System.Threading.Tasks

module BrowserSystem =

    let private moduleName = "fonia-web-audio.js"

    /// <summary>
    /// The script the page needs: the worklet's processor and the few calls that make the context and the node, as the assembly carries it.
    /// </summary>
    /// <returns>The script's text, or nothing when the assembly does not carry it.</returns>
    let script () =
        match Assembly.GetExecutingAssembly().GetManifestResourceStream moduleName |> Option.ofObj with
        | None -> None
        | Some stream ->
            use reader = new StreamReader(stream, Encoding.UTF8)
            Some(reader.ReadToEnd())

    /// <summary>
    /// What the browser's state names are as the script codes them.
    /// </summary>
    /// <param name="code">The script's code: zero suspended, one running, two closed, anything else held by the system.</param>
    /// <returns>The state.</returns>
    let stateOfCode code =
        match code with
        | 0 -> Suspended
        | 1 -> Running
        | 2 -> Closed
        | _ -> Held

    /// <summary>
    /// Binds a function the script exports, by the call a source generator would have made.
    /// </summary>
    /// <param name="name">The function's name in the module.</param>
    /// <param name="signature">The return type and then the argument types.</param>
    /// <returns>The binding.</returns>
    let private bind name signature =
        JSFunctionBinding.BindJSFunction(name, moduleName, ReadOnlySpan<JSMarshalerType>(Array.ofList signature))

    /// <summary>
    /// Calls a bound function with a buffer of marshalled arguments made for the call.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments into the buffer from slot two on.</param>
    /// <returns>The buffer, whose slot one holds the result.</returns>
    let private invoke binding count put =
        let arguments = Array.zeroCreate<JSMarshalerArgument> (count + 2)
        arguments[0].Initialize()
        arguments[1].Initialize()
        put arguments
        JSFunctionBinding.InvokeJS(binding, Span<JSMarshalerArgument>(arguments))
        arguments

    /// <summary>
    /// Calls a bound function that returns a number.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments.</param>
    /// <returns>The number.</returns>
    let private callInt binding count put =
        let results = invoke binding count put
        let cell = ref 0
        results[1].ToManaged(&cell.contents)
        cell.Value

    /// <summary>
    /// Calls a bound function that returns a handle to an object of the page.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments.</param>
    /// <returns>The handle.</returns>
    let private callHandle binding count put =
        let results = invoke binding count put
        let cell = ref Unchecked.defaultof<JSObject>
        results[1].ToManaged(&cell.contents)
        cell.Value

    /// <summary>
    /// Calls a bound function that returns a promise of an object of the page.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments.</param>
    /// <returns>The task that ends with the handle.</returns>
    let private callPromiseOfHandle binding count put =
        let results = invoke binding count put
        let cell = ref (Task.FromResult Unchecked.defaultof<JSObject>)
        results[1].ToManaged(&cell.contents, JSMarshalerArgument.ArgumentToManagedCallback<JSObject>(fun slot value -> slot.ToManaged(&value)))
        cell.Value

    /// <summary>
    /// Calls a bound function that returns a promise of text.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments.</param>
    /// <returns>The task that ends with the text.</returns>
    let private callPromiseOfInt binding count put =
        let results = invoke binding count put
        let cell = ref (Task.FromResult 0)
        results[1].ToManaged(&cell.contents, JSMarshalerArgument.ArgumentToManagedCallback<int>(fun slot value -> slot.ToManaged(&value)))
        cell.Value

    /// <summary>
    /// Calls a bound function that returns a promise without a value.
    /// </summary>
    /// <param name="binding">The binding.</param>
    /// <param name="count">The number of arguments.</param>
    /// <param name="put">Writes the arguments.</param>
    /// <returns>The task that ends when the promise does.</returns>
    let private callPromise binding count put =
        let results = invoke binding count put
        let cell = ref Task.CompletedTask
        results[1].ToManaged(&cell.contents)
        cell.Value

    /// <summary>
    /// Whether the page can make an audio context and a worklet, and whether it may share a buffer with it.
    /// </summary>
    /// <returns>The facts, read from the page's global object.</returns>
    let private capabilities () =
        let page = JSHost.GlobalThis
        let has name = page.GetTypeOfProperty name = "function"

        has "AudioContext" || has "webkitAudioContext", has "AudioWorkletNode", page.GetPropertyAsBoolean "crossOriginIsolated" && has "SharedArrayBuffer"

    /// <summary>
    /// The page's functions, bound to the script once it is imported, over contexts that a bound function makes.
    /// </summary>
    /// <param name="makeContext">The binding of a function that takes nothing and returns a handle to a new audio context; the script's own for a real-time context, a tool's for an offline one.</param>
    /// <returns>The page.</returns>
    /// <remarks>
    /// The sink of an attached worklet is made over the handle the script returned, with the buffers of marshalled arguments of the calls the pump makes made once and re-initialised at each call, so that a call allocates nothing on the managed side (the probe measured 112 bytes a call with a buffer made for each call and none with one made once).
    /// </remarks>
    let pageOver makeContext =
        let stateCode = bind "stateCode" [ JSMarshalerType.Int32; JSMarshalerType.JSObject ]
        let resume = bind "resume" [ JSMarshalerType.Task JSMarshalerType.Int32; JSMarshalerType.JSObject ]
        let close = bind "close" [ JSMarshalerType.Task(); JSMarshalerType.JSObject ]
        let attach = bind "attach" [ JSMarshalerType.Task JSMarshalerType.JSObject; JSMarshalerType.JSObject; JSMarshalerType.Int32; JSMarshalerType.Int32; JSMarshalerType.Boolean ]
        let bytes = JSMarshalerType.Span JSMarshalerType.Byte
        let copyIn = bind "copyIn" [ JSMarshalerType.Void; JSMarshalerType.JSObject; JSMarshalerType.Int32; bytes ]
        let publish = bind "publish" [ JSMarshalerType.Void; JSMarshalerType.JSObject; JSMarshalerType.Int32 ]
        let readIndex = bind "readIndex" [ JSMarshalerType.Int32; JSMarshalerType.JSObject ]
        let underruns = bind "underruns" [ JSMarshalerType.Int32; JSMarshalerType.JSObject ]
        let failed = bind "failed" [ JSMarshalerType.Int32; JSMarshalerType.JSObject ]
        let release = bind "release" [ JSMarshalerType.Void; JSMarshalerType.JSObject ]

        let create () =
            match capabilities () with
            | false, _, _ -> Error AudioNotAvailable
            | _ ->
                try
                    let handle = callHandle makeContext 0 ignore

                    let attachTo delivery ring =
                        task {
                            match capabilities () with
                            | _, false, _ -> return Error WorkletNotAvailable
                            | _ ->
                                try
                                    let shared = (delivery = SharedRing)

                                    let! link =
                                        callPromiseOfHandle attach 4 (fun arguments ->
                                            arguments[2].ToJS handle
                                            arguments[3].ToJS ring.Frames
                                            arguments[4].ToJS ring.Channels
                                            arguments[5].ToJS shared)

                                    let copyBuffer = Array.zeroCreate<JSMarshalerArgument> 5
                                    let publishBuffer = Array.zeroCreate<JSMarshalerArgument> 4
                                    let readBuffer = Array.zeroCreate<JSMarshalerArgument> 3
                                    let countBuffer = Array.zeroCreate<JSMarshalerArgument> 3
                                    let readCell = ref 0
                                    let countCell = ref 0

                                    return
                                        Ok
                                            { ReadIndex =
                                                fun () ->
                                                    readBuffer[0].Initialize()
                                                    readBuffer[1].Initialize()
                                                    readBuffer[2].ToJS link
                                                    JSFunctionBinding.InvokeJS(readIndex, Span<JSMarshalerArgument>(readBuffer))
                                                    readBuffer[1].ToManaged(&readCell.contents)
                                                    readCell.Value
                                              Underruns =
                                                fun () ->
                                                    countBuffer[0].Initialize()
                                                    countBuffer[1].Initialize()
                                                    countBuffer[2].ToJS link
                                                    JSFunctionBinding.InvokeJS(underruns, Span<JSMarshalerArgument>(countBuffer))
                                                    countBuffer[1].ToManaged(&countCell.contents)
                                                    countCell.Value
                                              CopyIn =
                                                fun start block offset count ->
                                                    copyBuffer[0].Initialize()
                                                    copyBuffer[1].Initialize()
                                                    copyBuffer[2].ToJS link
                                                    copyBuffer[3].ToJS start
                                                    let view = MemoryMarshal.AsBytes(Span<float32>(block, offset, count))
                                                    copyBuffer[4].ToJS(view)
                                                    JSFunctionBinding.InvokeJS(copyIn, Span<JSMarshalerArgument>(copyBuffer))
                                              Failed = fun () -> callInt failed 1 (fun arguments -> arguments[2].ToJS link) <> 0
                                              Publish =
                                                fun next ->
                                                    publishBuffer[0].Initialize()
                                                    publishBuffer[1].Initialize()
                                                    publishBuffer[2].ToJS link
                                                    publishBuffer[3].ToJS next
                                                    JSFunctionBinding.InvokeJS(publish, Span<JSMarshalerArgument>(publishBuffer))
                                              Release =
                                                fun () ->
                                                    invoke release 1 (fun arguments -> arguments[2].ToJS link) |> ignore
                                                    Task.CompletedTask }
                                with :? JSException as failure ->
                                    return Error(ModuleRefused failure.Message)
                        }

                    Ok
                        { Rate = int (handle.GetPropertyAsDouble "sampleRate")
                          BaseLatency = (match handle.HasProperty "baseLatency" with | true -> handle.GetPropertyAsDouble "baseLatency" | false -> 0.0)
                          MaxChannels = handle.GetPropertyAsJSObject("destination").GetPropertyAsInt32 "maxChannelCount"
                          OutputLatency = fun () -> (match handle.HasProperty "outputLatency" with | true -> handle.GetPropertyAsDouble "outputLatency" | false -> 0.0)
                          State = fun () -> stateOfCode (callInt stateCode 1 (fun arguments -> arguments[2].ToJS handle))
                          Resume =
                            fun () ->
                                task {
                                    let! code = callPromiseOfInt resume 1 (fun arguments -> arguments[2].ToJS handle)
                                    return stateOfCode code
                                }
                          Attach = attachTo
                          Close = fun () -> callPromise close 1 (fun arguments -> arguments[2].ToJS handle) }
                with :? JSException as failure ->
                    Error(ContextRefused failure.Message)

        { Isolated =
            fun () ->
                let _, _, isolated = capabilities ()
                isolated
          Create = create }

    /// <summary>
    /// Loads the script into the page and gives the page the backend asks of.
    /// </summary>
    /// <returns>A task that ends with the page, or why the script could not be loaded.</returns>
    /// <remarks>
    /// The script is the assembly's own resource, imported as a data URL so that the host serves nothing and finds nothing missing. This is the one place the page's script is named; every call after it goes through a function bound by hand (JSFunctionBinding), because the attributes JSImport and JSExport need a C# source generator that F# does not run (docs/spikes/fsharp-interop.md).
    /// </remarks>
    let load () =
        task {
            match script () with
            | None -> return Error(ModuleRefused "the assembly does not carry the script")
            | Some text ->
                let address = "data:text/javascript;base64," + Convert.ToBase64String(Encoding.UTF8.GetBytes text)

                try
                    let! _ = JSHost.ImportAsync(moduleName, address)
                    return Ok(pageOver (bind "createContext" [ JSMarshalerType.JSObject ]))
                with :? JSException as failure ->
                    return Error(ModuleRefused failure.Message)
        }

    /// <summary>
    /// The reads for describing the browser's output through a page: one suspended context is made, read and closed.
    /// </summary>
    /// <param name="page">What the page offers.</param>
    /// <returns>The reads.</returns>
    /// <remarks>The context connects no node, resumes nothing and plays nothing; it is closed after its figures are read.</remarks>
    let descriptionOf page =
        { Output =
            fun () ->
                match page.Create() with
                | Error fault -> Error fault
                | Ok context ->
                    let reading =
                        { ContextRate = context.Rate
                          ContextChannels = context.MaxChannels
                          ContextBaseLatency = context.BaseLatency
                          ContextOutputLatency = context.OutputLatency() }

                    context.Close() |> ignore
                    Ok reading }

    /// <summary>
    /// The version the script says it is, read through a call that must cross to the page and back.
    /// </summary>
    /// <returns>The version, or the page's refusal.</returns>
    /// <remarks>An attribute that is inert would compile and cross nothing; a call that returns the script's own constant cannot be faked, so a check that compares this with Protocol.version proves the interop reaches the script.</remarks>
    let crossedVersion () =
        try
            let reader = bind "getVersion" [ JSMarshalerType.Int32 ]
            Ok(callInt reader 0 ignore)
        with :? JSException as failure ->
            Error(ModuleRefused failure.Message)

    /// <summary>
    /// Calls a tick every few milliseconds on the runtime's timer until stopped.
    /// </summary>
    /// <param name="milliseconds">The period.</param>
    /// <param name="tick">The tick.</param>
    /// <returns>A function that stops the calls.</returns>
    let pumpEvery milliseconds tick =
        let timer = new Timer(TimerCallback(fun _ -> tick () |> ignore), "pump", 0, milliseconds)
        fun () -> timer.Dispose()
