module Fonia.WebProbe.Program

open System
open System.Runtime.InteropServices
open System.Runtime.InteropServices.JavaScript
open System.Threading.Tasks

/// <summary>
/// What the page can do with a context it made: each field is a call into the page's module on that one context.
/// </summary>
type Context =
    {
        /// The names and values the browser reports for the context.
        Describe: unit -> string[]
        /// The context's state as the browser names it.
        State: unit -> string
        /// Asks the browser to resume the context.
        Resume: unit -> Task
        /// Loads a worklet that reports the length of its first output and what a shared buffer shows.
        Quantum: unit -> Task<string>
        /// Closes the context.
        Close: unit -> Task
        /// Loads a worklet that records the frame count and clock of its first calls.
        Calls: unit -> Task<string>
    }

/// <summary>
/// Binds a function the page's module offers, by the call the source generator would have made.
/// </summary>
/// <param name="name">The function's name in the module.</param>
/// <param name="signature">The return type and then the argument types.</param>
/// <returns>The binding.</returns>
let private bind name signature =
    JSFunctionBinding.BindJSFunction(name, "probe.js", ReadOnlySpan<JSMarshalerType>(Array.ofList signature))

/// <summary>
/// Calls a bound function with a buffer of marshalled arguments.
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
/// Calls a bound function that returns text.
/// </summary>
/// <param name="binding">The binding.</param>
/// <param name="count">The number of arguments.</param>
/// <param name="put">Writes the arguments.</param>
/// <returns>The text.</returns>
let private callText binding count put =
    let results = invoke binding count put
    let cell = ref ""
    results[1].ToManaged(&cell.contents)
    cell.Value

/// <summary>
/// Calls a bound function that returns an array of text.
/// </summary>
/// <param name="binding">The binding.</param>
/// <param name="count">The number of arguments.</param>
/// <param name="put">Writes the arguments.</param>
/// <returns>The lines.</returns>
let private callLines binding count put =
    let results = invoke binding count put
    let cell = ref Array.empty<string>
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
/// Calls a bound function that returns a promise of text.
/// </summary>
/// <param name="binding">The binding.</param>
/// <param name="count">The number of arguments.</param>
/// <param name="put">Writes the arguments.</param>
/// <returns>The task that ends with the text.</returns>
let private callPromiseOfText binding count put =
    let results = invoke binding count put
    let cell = ref (Task.FromResult "")
    results[1].ToManaged(&cell.contents, JSMarshalerArgument.ArgumentToManagedCallback<string>(fun slot value -> slot.ToManaged(&value)))
    cell.Value

let private reportBinding = bind "report" [ JSMarshalerType.Void; JSMarshalerType.String ]
let private factsBinding = bind "facts" [ JSMarshalerType.Array JSMarshalerType.String ]
let private createContextBinding = bind "createContext" [ JSMarshalerType.JSObject; JSMarshalerType.Int32 ]
let private describeBinding = bind "describe" [ JSMarshalerType.Array JSMarshalerType.String; JSMarshalerType.JSObject ]
let private stateBinding = bind "state" [ JSMarshalerType.String; JSMarshalerType.JSObject ]
let private resumeBinding = bind "resume" [ JSMarshalerType.Task(); JSMarshalerType.JSObject ]
let private closeBinding = bind "close" [ JSMarshalerType.Task(); JSMarshalerType.JSObject ]
let private whenGestureBinding = bind "whenGesture" [ JSMarshalerType.Void; JSMarshalerType.Action() ]
let private callsBinding = bind "callsOf" [ JSMarshalerType.Task JSMarshalerType.String; JSMarshalerType.JSObject ]
let private offlineBinding = bind "offlineCheck" [ JSMarshalerType.Task JSMarshalerType.String; JSMarshalerType.Int32; JSMarshalerType.Boolean ]
let private takeBlockBinding = bind "takeBlock" [ JSMarshalerType.String; JSMarshalerType.Span JSMarshalerType.Byte ]
let private afterBlockBinding = bind "afterBlock" [ JSMarshalerType.String ]
let private takeCountedBinding = bind "takeCounted" [ JSMarshalerType.Int32; JSMarshalerType.Span JSMarshalerType.Byte ]
let private intoSharedBinding = bind "intoShared" [ JSMarshalerType.String; JSMarshalerType.Span JSMarshalerType.Byte; JSMarshalerType.Int32 ]
let private quantumBinding = bind "quantumOf" [ JSMarshalerType.Task JSMarshalerType.String; JSMarshalerType.JSObject ]

/// <summary>
/// Prints a line to the page and the console.
/// </summary>
/// <param name="line">The line.</param>
/// <returns>Unit.</returns>
let private report line = invoke reportBinding 1 (fun arguments -> arguments[2].ToJS(string line)) |> ignore

/// <summary>
/// What the page can say of the browser before a context exists.
/// </summary>
/// <returns>The lines, each a name and a value.</returns>
let private facts () = callLines factsBinding 0 ignore

/// <summary>
/// Makes a real-time context.
/// </summary>
/// <param name="rate">The rate asked, or zero for the browser's own.</param>
/// <returns>The context, or the browser's refusal.</returns>
let private createContext rate =
    try
        let handle = callHandle createContextBinding 1 (fun arguments -> arguments[2].ToJS(int rate))

        Ok
            { Describe = fun () -> callLines describeBinding 1 (fun arguments -> arguments[2].ToJS handle)
              State = fun () -> callText stateBinding 1 (fun arguments -> arguments[2].ToJS handle)
              Resume = fun () -> callPromise resumeBinding 1 (fun arguments -> arguments[2].ToJS handle)
              Quantum = fun () -> callPromiseOfText quantumBinding 1 (fun arguments -> arguments[2].ToJS handle)
              Close = fun () -> callPromise closeBinding 1 (fun arguments -> arguments[2].ToJS handle)
              Calls = fun () -> callPromiseOfText callsBinding 1 (fun arguments -> arguments[2].ToJS handle) }
    with :? JSException as failure ->
        Error failure.Message

/// <summary>
/// Asks the page to call back once, at the first press of its button.
/// </summary>
/// <param name="callback">What to do at the press.</param>
/// <returns>Unit.</returns>
let private whenGesture callback = invoke whenGestureBinding 1 (fun arguments -> arguments[2].ToJS(Action callback)) |> ignore

/// <summary>
/// Prints each line with a prefix.
/// </summary>
/// <param name="prefix">The prefix.</param>
/// <param name="lines">The lines.</param>
/// <returns>Unit.</returns>
let private printAll prefix lines = lines |> Array.iter (fun line -> report $"{prefix}{line}")

let private block = Array.init 1024 (fun index -> float32 index * 0.25f + 0.1f)

let private reused = Array.zeroCreate<JSMarshalerArgument> 3

/// <summary>
/// Hands a block to the page as a view of the runtime's memory, returning what the page saw.
/// </summary>
/// <returns>The page's description of the view.</returns>
let private crossBlock () =
    callText takeBlockBinding 1 (fun arguments ->
        let view = MemoryMarshal.AsBytes(Span<float32>(block))
        arguments[2].ToJS(view))

/// <summary>
/// Asks the page what its kept view looks like after the call that made it has ended.
/// </summary>
/// <returns>The page's description.</returns>
let private afterCross () = callText afterBlockBinding 0 ignore

/// <summary>
/// Hands a block to the page, which copies it into a shared or plain buffer at an offset.
/// </summary>
/// <param name="offset">The offset in frames.</param>
/// <returns>The page's description.</returns>
let private intoShared offset =
    callText intoSharedBinding 2 (fun arguments ->
        let view = MemoryMarshal.AsBytes(Span<float32>(block))
        arguments[2].ToJS(view)
        arguments[3].ToJS(int offset))

/// <summary>
/// One call that hands the block to the page and takes the length back, the arguments buffer made for the call.
/// </summary>
/// <returns>Unit.</returns>
let private countedFresh () =
    invoke takeCountedBinding 1 (fun arguments ->
        let view = MemoryMarshal.AsBytes(Span<float32>(block))
        arguments[2].ToJS(view))
    |> ignore

/// <summary>
/// One call that hands the block to the page and takes the length back, the arguments buffer made once.
/// </summary>
/// <returns>Unit.</returns>
let private countedReused () =
    reused[0].Initialize()
    reused[1].Initialize()
    let view = MemoryMarshal.AsBytes(Span<float32>(block))
    reused[2].ToJS(view)
    JSFunctionBinding.InvokeJS(takeCountedBinding, Span<JSMarshalerArgument>(reused))

/// <summary>
/// The bytes the managed side allocates for each call of an action.
/// </summary>
/// <param name="calls">The number of calls.</param>
/// <param name="action">The action.</param>
/// <returns>The bytes allocated per call, on average, by the current thread.</returns>
let private allocatedPerCall calls action =
    let before = GC.GetAllocatedBytesForCurrentThread()

    for _ in 1..calls do
        action ()

    float (GC.GetAllocatedBytesForCurrentThread() - before) / float calls

/// <summary>
/// What the page does with a block, and what the managed side pays for the crossing.
/// </summary>
/// <returns>A task that ends when every line is printed.</returns>
let private crossingProbe () =
    task {
        report $"cross {crossBlock ()}"
        do! Task.Delay 50
        report $"cross {afterCross ()}"
        report $"cross {intoShared 0}"
        report $"cross {intoShared 100}"
        countedFresh ()
        countedReused ()
        report $"cross managed bytes allocated per call, arguments buffer made per call: {allocatedPerCall 5000 countedFresh}"
        report $"cross managed bytes allocated per call, arguments buffer made once: {allocatedPerCall 5000 countedReused}"
    }

/// <summary>
/// Renders a worklet in an offline context, through no node and through a gain node, and prints how it compares with the values the page computed for the same frames.
/// </summary>
/// <returns>A task that ends when every line is printed.</returns>
let private offlineProbe () =
    task {
        for rate, throughGain in [ 48000, false; 48000, true; 44100, false; 96000, false ] do
            let results = invoke offlineBinding 2 (fun arguments -> arguments[2].ToJS(int rate); arguments[3].ToJS throughGain)
            let cell = ref (Task.FromResult "")
            results[1].ToManaged(&cell.contents, JSMarshalerArgument.ArgumentToManagedCallback<string>(fun slot value -> slot.ToManaged(&value)))
            let! line = cell.Value
            report $"offline {line}"
    }

let private askedRates = [ 8000; 22050; 44100; 48000; 96000; 192000; 384000 ]

/// <summary>
/// Asks the browser for a real-time context at each rate and prints what it granted.
/// </summary>
/// <returns>A task that ends when every context is closed.</returns>
let private ratesProbe () =
    task {
        for asked in askedRates do
            match createContext asked with
            | Error message -> report $"rate asked={asked} refused: {message}"
            | Ok context ->
                let granted = context.Describe() |> Array.find (fun line -> line.StartsWith "sampleRate=")
                report $"rate asked={asked} {granted} state={context.State()}"
                do! context.Close()
    }

/// <summary>
/// Runs a part of the probe and prints the page's refusal, if it gives one, so that the rest goes on.
/// </summary>
/// <param name="name">The part's name.</param>
/// <param name="part">The part.</param>
/// <returns>A task that ends when the part has.</returns>
let private guarded name part =
    task {
        try
            do! part ()
        with :? JSException as failure ->
            report $"{name} refused by the page: {failure.Message}"
    }

/// <summary>
/// The whole probe: facts, a context before a gesture, the rates, and the context after the gesture.
/// </summary>
/// <returns>A task that ends when the probe is done.</returns>
let private probe () =
    task {
        report "PROBE-START"
        facts () |> printAll "fact "

        match createContext 0 with
        | Error message -> report $"context refused: {message}"
        | Ok context ->
            context.Describe() |> printAll "before "
            let pendingQuantum = context.Quantum()
            let! _ = Task.WhenAny(pendingQuantum, Task.Delay 3000)

            let before =
                match pendingQuantum.IsCompletedSuccessfully with
                | true -> pendingQuantum.Result
                | false -> "not called within 3 s"

            report $"worklet quantum before a gesture: {before}"
            do! ratesProbe ()
            let pressed = TaskCompletionSource<unit>()

            whenGesture (fun () ->
                report $"gesture arrived, state={context.State()}"
                context.Resume() |> ignore
                pressed.SetResult())

            report "waiting for a gesture"
            do! pressed.Task
            do! Task.Delay 500
            context.Describe() |> printAll "after "
            let! after = context.Quantum()
            report $"worklet quantum after a gesture: {after}"
            let! late = pendingQuantum
            report $"worklet made before the gesture, heard from after it: {late}"
            let! calls = context.Calls()
            report $"worklet calls {calls}"
            do! guarded "crossing" crossingProbe
            do! guarded "offline" offlineProbe

        report "PROBE-DONE"
    }

/// <summary>
/// The program's entry: starts the probe and leaves the runtime to its pending work.
/// </summary>
/// <returns>Zero.</returns>
[<EntryPoint>]
let main _ =
    probe () |> ignore
    0
