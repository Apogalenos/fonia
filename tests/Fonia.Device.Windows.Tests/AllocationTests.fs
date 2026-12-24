[<Xunit.Collection("allocation")>]
module Fonia.Device.Windows.Tests.AllocationTests

open System
open System.Runtime.InteropServices
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Tests.Allocation
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support

/// <summary>
/// The bytes the calling thread allocates while a function runs two thousand times, as the least of three readings after an unread window.
/// </summary>
/// <param name="work">What runs.</param>
/// <returns>The bytes allocated.</returns>
let measure work = bytesOverRuns 2000 work

/// <summary>
/// A loop context over a stream that answers from preallocated values and allocates nothing itself.
/// </summary>
/// <param name="wait">What the wait answers.</param>
/// <param name="padding">The frames queued.</param>
/// <param name="memory">The buffer.</param>
/// <param name="source">The source.</param>
/// <param name="phase">The phase the device is put in.</param>
/// <returns>The context.</returns>
let contextOf wait padding memory source phase =
    let shared = Loop.make 2 2 480
    shared.SourceCell.Value <- source
    shared.PhaseCell.Value <- phase

    {
        Shared = shared
        Stream =
            {
                Wait = fun _ -> wait
                Padding = fun () -> struct (0, padding)
                Take = fun _ -> struct (0, memory)
                Give = fun _ _ -> 0
                Wake = ignore
                Release = ignore
            }
        BufferFrames = 480
        WaitMilliseconds = 20
        SilentWaitLimit = Int32.MaxValue
        Post = ignore
        Handing = ValueNone
        BeyondFrames = 0
    }

/// <summary>
/// A source that fills what it is lent with a constant and gives a count of frames.
/// </summary>
/// <param name="count">The frames it gives, at most.</param>
/// <returns>The source.</returns>
let steady count =
    { new IFrameSource with
        /// <summary>Fills the span with a constant and gives a count of frames.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The count.</returns>
        member _.Fill target =
            target.Fill 0.25f
            min count (target.Length / 2) }

/// <summary>
/// A loop context whose source has one channel and whose buffer has two, so that the backend's own channel map runs.
/// </summary>
/// <param name="memory">The buffer.</param>
/// <returns>The context.</returns>
let spreading memory =
    let context = contextOf 0 0 memory (steady 100000) Running
    let shared = Loop.make 1 2 480
    shared.SourceCell.Value <- steady 100000
    shared.PhaseCell.Value <- Running
    { context with Shared = shared }

/// <summary>
/// A turn of the loop allocates nothing on any of its paths: a full buffer, a short one, an empty one, a small room, a buffer without room, a stopped device and a wait that timed out.
/// </summary>
[<Fact>]
let ``a turn of the loop allocates nothing on any path`` () =
    let memory = Marshal.AllocHGlobal(480 * 2 * 4)

    try
        let cases =
            [ "full", contextOf 0 0 memory (steady 100000) Running
              "short", contextOf 0 0 memory (steady 3) Running
              "empty", contextOf 0 0 memory (steady 0) Running
              "small room", contextOf 0 473 memory (steady 100000) Running
              "no room", contextOf 0 480 memory (steady 100000) Running
              "spread from one channel", spreading memory
              "stopped", contextOf 0 0 memory (steady 100000) Idle
              "timed out", contextOf 258 0 memory (steady 100000) Running ]

        for name, context in cases do
            same (name, 0L) (name, measure (fun () -> Loop.turn context))
    finally
        Marshal.FreeHGlobal memory

/// <summary>
/// A turn that finds the device no longer running does not ask the source: the buffer is taken, filled with silence, given back flagged silent, and the turn is counted as silenced.
/// </summary>
[<Fact>]
let ``a turn of a device that is not running leaves silence and does not ask the source`` () =
    let memory = Marshal.AllocHGlobal(480 * 2 * 4)
    let asked = ref 0
    let flags = ref -1

    let counting =
        { new IFrameSource with
            /// <summary>Counts the call.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames of the span.</returns>
            member _.Fill target =
                Interlocked.Increment(&asked.contents) |> ignore
                target.Length / 2 }

    try
        for index in 0 .. 480 * 2 - 1 do
            Marshal.WriteInt32(memory, index * 4, 0x3f800000)

        for phase in [ Idle; Lost; LostRunning; Closed ] do
            let context = contextOf 0 0 memory counting phase

            let recording =
                { context with
                    Stream =
                        { context.Stream with
                            Give =
                                fun _ given ->
                                    flags.Value <- given
                                    0 } }

            Loop.turn recording
            same 2 flags.Value
            same 0 asked.Value
            same 1 (Loop.counts context.Shared).Silenced
            same (Array.zeroCreate 960) (Array.init 960 (fun index -> BitConverter.Int32BitsToSingle(Marshal.ReadInt32(memory, index * 4))))
            same 0 (Marshal.ReadInt32(memory, 0))

            for index in 0 .. 480 * 2 - 1 do
                Marshal.WriteInt32(memory, index * 4, 0x3f800000)
    finally
        Marshal.FreeHGlobal memory
