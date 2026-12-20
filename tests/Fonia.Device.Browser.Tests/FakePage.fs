module Fonia.Device.Browser.Tests.FakePage

open System
open System.Threading.Tasks
open Fonia.Device.Browser

/// <summary>
/// The worklet and its ring as a model: what the script would hold and do.
/// </summary>
[<NoEquality; NoComparison>]
type Worklet =
    {
        /// The ring's shape.
        Ring: RingShape
        /// The ring's storage, interleaved.
        Storage: float32[]
        /// The write index the worklet sees.
        Write: int ref
        /// The read index, which only the worklet writes.
        Read: int ref
        /// The quanta that could not be filled from the ring.
        Starved: int ref
        /// The read index the page last heard of; the page reads it, not the worklet's own.
        Reported: int ref
        /// The quanta drained so far.
        Quanta: int ref
        /// Whether the script reported an error.
        Broken: bool ref
    }

/// <summary>
/// A worklet over a ring of the shape, empty.
/// </summary>
/// <param name="ring">The shape.</param>
/// <returns>The worklet.</returns>
let worklet ring =
    { Ring = ring
      Storage = Array.zeroCreate (ring.Frames * ring.Channels)
      Write = ref 0
      Read = ref 0
      Starved = ref 0
      Reported = ref 0
      Quanta = ref 0
      Broken = ref false }

/// <summary>
/// One call of the worklet's process as the script does it: takes what the ring holds up to the quantum, fills the rest with silence and counts the starved quantum.
/// </summary>
/// <param name="reportEvery">How many quanta pass between two reports of the read index to the page; one for the shared ring.</param>
/// <param name="model">The worklet.</param>
/// <param name="quantum">The frames asked.</param>
/// <returns>The samples, interleaved, the quantum's frames of them.</returns>
let drain reportEvery model quantum =
    let ring = model.Ring
    let out = Array.zeroCreate (quantum * ring.Channels)
    let there = Protocol.fill ring model.Write.Value model.Read.Value
    let taken = min there quantum

    for frame in 0 .. taken - 1 do
        let slot = Protocol.slot ring (Protocol.advance ring model.Read.Value frame)

        for channel in 0 .. ring.Channels - 1 do
            out[frame * ring.Channels + channel] <- model.Storage[slot * ring.Channels + channel]

    match taken < quantum with
    | true -> model.Starved.Value <- model.Starved.Value + 1
    | false -> ()

    model.Read.Value <- Protocol.advance ring model.Read.Value taken
    model.Quanta.Value <- model.Quanta.Value + 1

    match model.Quanta.Value % reportEvery with
    | 0 -> model.Reported.Value <- model.Read.Value
    | _ -> ()

    out

/// <summary>
/// One call of process, giving only the samples the ring really held, without the silence the script pads the quantum with.
/// </summary>
/// <param name="reportEvery">The quanta between reports of the read index.</param>
/// <param name="model">The worklet.</param>
/// <param name="quantum">The frames asked.</param>
/// <returns>The samples taken from the ring, interleaved.</returns>
let drainReal reportEvery model quantum =
    let before = model.Read.Value
    let out = drain reportEvery model quantum
    let taken = Protocol.fill model.Ring model.Read.Value before
    out[0 .. taken * model.Ring.Channels - 1]

/// <summary>
/// The sink a page would give for a delivery over a worklet model.
/// </summary>
/// <param name="delivery">How the frames reach the worklet.</param>
/// <param name="model">The worklet.</param>
/// <param name="released">Called at each release.</param>
/// <returns>The sink: the shared ring writes into the storage at once and the page reads the worklet's own index; messages hold the copies until the publication and the page reads the index last reported.</returns>
let sinkOver delivery model released =
    let pending = ref []

    let deliver (start, samples) =
        Array.blit samples 0 model.Storage start (Array.length samples)

    { ReadIndex =
        fun () ->
            match delivery with
            | SharedRing -> model.Read.Value
            | Messages -> model.Reported.Value
      Underruns = fun () -> model.Starved.Value
      Failed = fun () -> model.Broken.Value
      CopyIn =
        fun start block offset count ->
            match delivery with
            | SharedRing -> Array.blit block offset model.Storage start count
            | Messages -> pending.Value <- (start, block[offset .. offset + count - 1]) :: pending.Value
      Publish =
        fun next ->
            pending.Value |> List.rev |> List.iter deliver
            pending.Value <- []
            model.Write.Value <- next
      Release =
        fun () ->
            released ()
            Task.CompletedTask }

/// <summary>
/// What a fake page records of the calls made on it, and what it answers.
/// </summary>
[<NoEquality; NoComparison>]
type Script =
    {
        /// The rate of the context.
        ScriptRate: int
        /// The destination's channels.
        ScriptChannels: int
        /// Whether the page is isolated.
        ScriptIsolated: bool
        /// What a context made says its state is; the test changes it.
        ScriptState: ContextState ref
        /// What attaching the shared ring answers when it does not give a sink.
        ScriptSharedFault: PageFault option
        /// What attaching any worklet answers when it does not give a sink.
        ScriptAttachFault: PageFault option
        /// What making the context answers when it refuses.
        ScriptCreateFault: PageFault option
        /// What a resume makes the state.
        ScriptResumeTo: ContextState ref
        /// The quanta between two reports of the read index to the page, for messages.
        ScriptReportEvery: int
        /// The context's base latency in seconds.
        ScriptBaseLatency: float
        /// The context's output latency in seconds.
        ScriptOutputLatency: float
    }

/// <summary>
/// What the fake page was asked, and the worklet it made.
/// </summary>
[<NoEquality; NoComparison>]
type Calls =
    {
        /// The deliveries attached, in order.
        Attached: Delivery list ref
        /// The resumes asked.
        Resumed: int ref
        /// The contexts closed.
        ContextsClosed: int ref
        /// The sinks released.
        SinksReleased: int ref
        /// The worklet of the last attach.
        Made: Worklet option ref
    }

let running =
    { ScriptRate = 48000
      ScriptChannels = 2
      ScriptIsolated = true
      ScriptState = ref Running
      ScriptSharedFault = None
      ScriptAttachFault = None
      ScriptCreateFault = None
      ScriptResumeTo = ref Running
      ScriptReportEvery = 1
      ScriptBaseLatency = 0.0058
      ScriptOutputLatency = 0.016 }

/// <summary>
/// The same with a state of its own, so that a test may change it.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="state">The state the context starts in.</param>
/// <returns>The script with a cell of its own holding the state.</returns>
let startingIn script state = { script with ScriptState = ref state; ScriptResumeTo = ref script.ScriptResumeTo.Value }

/// <summary>
/// A page that answers the script and records the calls.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The page and what it recorded.</returns>
let pageOf script =
    let calls =
        { Attached = ref []
          Resumed = ref 0
          ContextsClosed = ref 0
          SinksReleased = ref 0
          Made = ref None }

    let attach delivery ring =
        calls.Attached.Value <- calls.Attached.Value @ [ delivery ]

        match script.ScriptAttachFault, delivery, script.ScriptSharedFault with
        | Some fault, _, _ -> Task.FromResult(Error fault)
        | None, SharedRing, Some fault -> Task.FromResult(Error fault)
        | None, _, _ ->
            let model = worklet ring
            calls.Made.Value <- Some model
            Task.FromResult(Ok(sinkOver delivery model (fun () -> calls.SinksReleased.Value <- calls.SinksReleased.Value + 1)))

    let context =
        { Rate = script.ScriptRate
          BaseLatency = script.ScriptBaseLatency
          MaxChannels = script.ScriptChannels
          OutputLatency = fun () -> script.ScriptOutputLatency
          State = fun () -> script.ScriptState.Value
          Resume =
            fun () ->
                calls.Resumed.Value <- calls.Resumed.Value + 1
                script.ScriptState.Value <- script.ScriptResumeTo.Value
                Task.FromResult script.ScriptResumeTo.Value
          Attach = attach
          Close =
            fun () ->
                calls.ContextsClosed.Value <- calls.ContextsClosed.Value + 1
                Task.CompletedTask }

    { Isolated = fun () -> script.ScriptIsolated
      Create =
        fun () ->
            match script.ScriptCreateFault with
            | Some fault -> Error fault
            | None -> Ok context },
    calls

/// <summary>
/// Compares two values by content and fails with both when they differ.
/// </summary>
/// <param name="expected">What is expected.</param>
/// <param name="actual">What was got.</param>
/// <returns>Unit.</returns>
let same expected actual =
    Xunit.Assert.True((expected = actual), $"expected %A{expected} but got %A{actual}")

/// <summary>
/// The samples of a stream that are not silence from the padding, as the worklet's output: every drained quantum's frames up to the ones the ring really held.
/// </summary>
/// <param name="reportEvery">The quanta between reports.</param>
/// <param name="model">The worklet.</param>
/// <param name="quanta">The sizes of the quanta to drain, in order.</param>
/// <returns>All the samples drained, in order, silence included.</returns>
let drained reportEvery model quanta =
    quanta |> List.collect (fun quantum -> drain reportEvery model quantum |> List.ofArray)
