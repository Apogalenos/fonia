module Fonia.Device.Linux.Tests.PullTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Tests.Allocation
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// A source that gives a stated number of whole frames of ones, whatever it was lent.
/// </summary>
/// <param name="frames">The frames it claims to have written.</param>
/// <param name="channels">The channels of a frame.</param>
/// <returns>The source.</returns>
let givingFrames frames channels =
    { new IFrameSource with
        /// <summary>Writes ones for as many frames as it says, and says so.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames it claims.</returns>
        member _.Fill target =
            for index in 0 .. min target.Length (frames * channels) - 1 do
                target[index] <- 1.0f

            frames }

/// <summary>
/// Lends a pull a buffer of poison of a stated length, and reads back what it did.
/// </summary>
/// <param name="underruns">The count the pull adds to.</param>
/// <param name="source">The source behind the pull.</param>
/// <param name="samples">The length of the span in samples.</param>
/// <returns>What the pull answered and the buffer.</returns>
let pulled underruns source samples =
    let pull = Pull.create { PulledSource = source; PulledChannels = 2; PulledUnderruns = underruns }
    let buffer = Array.create samples 7.0f
    let answered = pull.Fill(Span<float32>(buffer))
    answered, buffer

/// <summary>
/// A source that fills the block is passed through untouched and counts no underrun.
/// </summary>
[<Fact>]
let ``a source that fills the block is passed through untouched and counts no underrun`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames 10 2) 20

    same 10 answered
    same (Array.create 20 1.0f) buffer
    same 0L (Pull.counted underruns)

/// <summary>
/// A source that gives three frames of ten leaves silence after them and counts one underrun.
/// </summary>
[<Fact>]
let ``a source that gives three frames of ten leaves silence after them and counts one underrun`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames 3 2) 20

    same 3 answered
    same (Array.append (Array.create 6 1.0f) (Array.zeroCreate 14)) buffer
    same 1L (Pull.counted underruns)

/// <summary>
/// A source that gives nothing leaves the whole block silent and counts an underrun.
/// </summary>
[<Fact>]
let ``a source that gives nothing leaves the whole block silent and counts an underrun`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames 0 2) 20

    same 0 answered
    same (Array.zeroCreate 20) buffer
    same 1L (Pull.counted underruns)

/// <summary>
/// A source that claims more frames than were asked is held to what was asked.
/// </summary>
[<Fact>]
let ``a source that claims more frames than were asked is held to what was asked`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames 50 2) 20

    same 10 answered
    same (Array.create 20 1.0f) buffer
    same 0L (Pull.counted underruns)

/// <summary>
/// A source that claims a negative number of frames is silence and an underrun.
/// </summary>
[<Fact>]
let ``a source that claims a negative number of frames is silence and an underrun`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames -4 2) 20

    same 0 answered
    same (Array.zeroCreate 20) buffer
    same 1L (Pull.counted underruns)

/// <summary>
/// An empty block asks for nothing and is no underrun.
/// </summary>
[<Fact>]
let ``an empty block asks for nothing and is no underrun`` () =
    let underruns = Pull.noUnderruns ()
    let answered, _ = pulled underruns (givingFrames 0 2) 0

    same 0 answered
    same 0L (Pull.counted underruns)

/// <summary>
/// A span that is not a whole number of frames has its last samples silenced and is not short for that.
/// </summary>
[<Fact>]
let ``a span that is not a whole number of frames has its last samples silenced and is not short for that`` () =
    let underruns = Pull.noUnderruns ()
    let answered, buffer = pulled underruns (givingFrames 2 2) 5

    same 2 answered
    same [| 1.0f; 1.0f; 1.0f; 1.0f; 0.0f |] buffer
    same 0L (Pull.counted underruns)

/// <summary>
/// Blocks of one, seven, one less and one more than a period and three periods are served and each short one is counted.
/// </summary>
[<Fact>]
let ``blocks of one, seven, one less and one more than a period and three periods are served and each short one is counted`` () =
    let underruns = Pull.noUnderruns ()
    let sizes = [ 1; 7; 479; 480; 481; 1440 ]

    for frames in sizes do
        let answered, buffer = pulled underruns (givingFrames (frames / 2) 2) (frames * 2)

        same (frames / 2) answered
        same (Array.append (Array.create (frames / 2 * 2) 1.0f) (Array.zeroCreate (frames * 2 - frames / 2 * 2))) buffer

    same 6L (Pull.counted underruns)

/// <summary>
/// The underruns of two threads are all counted.
/// </summary>
[<Fact>]
let ``the underruns of two threads are all counted`` () =
    let underruns = Pull.noUnderruns ()
    let pull = Pull.create { PulledSource = givingFrames 0 2; PulledChannels = 2; PulledUnderruns = underruns }

    let work () =
        let buffer = Array.zeroCreate<float32> 8

        for _ in 1..10000 do
            pull.Fill(Span<float32>(buffer)) |> ignore

    let first = System.Threading.Tasks.Task.Run work
    let second = System.Threading.Tasks.Task.Run work
    first.Wait()
    second.Wait()

    same 20000L (Pull.counted underruns)

/// <summary>
/// A pull allocates nothing on the calling thread, full blocks and short ones alike.
/// </summary>
[<Fact>]
let ``a pull allocates nothing on the calling thread, full blocks and short ones alike`` () =
    let underruns = Pull.noUnderruns ()
    let full = Pull.create { PulledSource = givingFrames 240 2; PulledChannels = 2; PulledUnderruns = underruns }
    let short = Pull.create { PulledSource = givingFrames 100 2; PulledChannels = 2; PulledUnderruns = underruns }
    let buffer = Array.zeroCreate<float32> 480

    let pass () =
        for _ in 1..10000 do
            full.Fill(Span<float32>(buffer)) |> ignore
            short.Fill(Span<float32>(buffer)) |> ignore

    same 0L (bytesOf pass)

/// <summary>
/// A source that fills some of the block with ones and then throws.
/// </summary>
/// <param name="calls">The count of calls it has answered.</param>
/// <returns>The source.</returns>
let throwingAfterWriting calls =
    { new IFrameSource with
        /// <summary>Writes ones, counts the call and throws.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>Never.</returns>
        member _.Fill target =
            target[0] <- 1.0f
            calls.contents <- calls.contents + 1
            raise (InvalidOperationException "the source broke") }

/// <summary>
/// A guarded pull that meets a source that throws answers no frame, leaves the whole block silent, tells the fault once with the exception's type and message, and counts no underrun.
/// </summary>
[<Fact>]
let ``a guarded pull that meets a source that throws answers no frame, leaves the block silent and tells the fault once`` () =
    let underruns = Pull.noUnderruns ()
    let calls = ref 0
    let told = ResizeArray<string * string>()

    let pull =
        Pull.guarded (fun () -> false) (fun kind message -> told.Add((kind, message))) { PulledSource = throwingAfterWriting calls; PulledChannels = 2; PulledUnderruns = underruns }

    let buffer = Array.create 20 7.0f
    same 0 (pull.Fill(Span<float32>(buffer)))
    same (Array.zeroCreate<float32> 20) buffer
    same [ ("InvalidOperationException", "the source broke") ] (List.ofSeq told)
    same 1 calls.Value
    same 0L (Pull.counted underruns)

/// <summary>
/// A guarded pull that is told the device has halted does not call the source, answers no frame, leaves the block silent, and tells nothing.
/// </summary>
[<Fact>]
let ``a guarded pull of a halted device does not call the source and leaves the block silent`` () =
    let calls = ref 0
    let told = ref 0

    let pull =
        Pull.guarded (fun () -> true) (fun _ _ -> told.Value <- told.Value + 1) { PulledSource = throwingAfterWriting calls; PulledChannels = 2; PulledUnderruns = Pull.noUnderruns () }

    let buffer = Array.create 20 7.0f
    same 0 (pull.Fill(Span<float32>(buffer)))
    same (Array.zeroCreate<float32> 20) buffer
    same 0 calls.Value
    same 0 told.Value

/// <summary>
/// A guarded pull of a source that does not throw is the plain pull: the same frames, the same silence after them, the same underrun.
/// </summary>
[<Fact>]
let ``a guarded pull of a source that does not throw is the plain pull`` () =
    let underruns = Pull.noUnderruns ()

    let pull =
        Pull.guarded (fun () -> false) (fun _ _ -> Assert.Fail "no fault was to be told") { PulledSource = givingFrames 3 2; PulledChannels = 2; PulledUnderruns = underruns }

    let buffer = Array.create 20 7.0f
    same 3 (pull.Fill(Span<float32>(buffer)))
    same (Array.append (Array.create 6 1.0f) (Array.zeroCreate 14)) buffer
    same 1L (Pull.counted underruns)
