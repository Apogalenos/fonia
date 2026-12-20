module Fonia.Resample.Tests.AllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Resample
open Fonia.Resample.Tests.Support

/// <summary>
/// What a call that completes some outputs must allocate at least and at most: what it takes to make a state and wrap it in a
/// result, measured by making them directly.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="makeResult">What to wrap: the state of a plan that has seen nothing, or the same state again.</param>
/// <returns>The bytes allocated by making the result.</returns>
/// <remarks>
/// A state of this plan is a record of a reference and two integers and an array of 2T - 1 float32 (a header, a method
/// table and a length of 24 bytes, and 4 bytes a sample); the result is the Ok that carries it. Stream.start makes exactly
/// such a state, so a call that returns a new state must allocate what Stream.start and the Ok allocate, and no more.
/// </remarks>
let private bytesOfMaking plan makeResult =
    let kept = Array.zeroCreate 1
    let make () = kept[0] <- box (Result.Ok(makeResult plan))
    bytesOf make

/// <summary>
/// Runs a call on a block of a length and returns the bytes it allocated.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="length">The length of the input block.</param>
/// <returns>The bytes allocated by the call itself: the block lent, the workspace and the state are made before.</returns>
/// <remarks>
/// The result is stored in an array made before, so that the compiler cannot place it on the stack and leave it out of the count.
/// </remarks>
let private measure plan length =
    let workspace = Workspace.make plan
    let stream = Stream.start plan
    let input = Array.create length 0.5f
    let output = Array.zeroCreate (Conversion.outputCount plan stream length + 1)

    let kept = Array.zeroCreate 1

    let call () =
        kept[0] <- box (Conversion.step plan workspace stream (ReadOnlySpan input) (Span output))

    bytesOf call

/// <summary>
/// A call allocates the history array of its state, the state and the result, and nothing for the length of the block or
/// the number of chunks it takes.
/// </summary>
/// <remarks>
/// The count is exact: a block of one sample, of one chunk less one, of a chunk, of a chunk and one, and of five chunks
/// all allocate the same. The form therefore allocates once per call, and must not run as it is on a device's callback.
/// </remarks>
[<Fact>]
let ``a call allocates the history of its state and nothing for the length of the block`` () =
    [ 44100, 48000; 48000, 24000; 96000, 44100 ]
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate

        [ 1; 1023; 1024; 1025; 5000 ]
        |> List.iter (fun length -> same (bytesOfMaking plan Stream.start) (measure plan length)))

/// <summary>
/// An empty block returns the state it was given, allocating only the result that wraps it, as many bytes as wrapping a
/// state directly.
/// </summary>
[<Fact>]
let ``an empty block returns the same state and allocates only the result`` () =
    let plan = standardPlan 44100 48000
    let stream = Stream.start plan
    same (bytesOfMaking plan (fun _ -> stream)) (measure plan 0)
    let workspace = Workspace.make plan

    match Conversion.step plan workspace stream ReadOnlySpan.Empty Span.Empty with
    | Ok next -> Assert.True(obj.ReferenceEquals(stream, next))
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The identity allocates only the result.
/// </summary>
[<Fact>]
let ``the identity allocates only the result`` () =
    let plan = standardPlan 48000 48000
    let stream = Stream.start plan
    same (bytesOfMaking plan (fun _ -> stream)) (measure plan 1000)

/// <summary>
/// A state that was returned is not written by a later call: two continuations from one state, run in either order, give
/// the same outputs as the one continuation.
/// </summary>
/// <remarks>
/// The branch property of phase 9, for the converter: the history array is fresh for each state, and the workspace holds
/// nothing between calls.
/// </remarks>
[<Fact>]
let ``two continuations from one state are independent`` () =
    let plan = standardPlan 44100 48000
    let workspace = Workspace.make plan
    let signal = Array.init 600 (fun index -> float32 (sin (float index * 0.21)))
    let first = Array.sub signal 0 300

    let run stream piece =
        let output = Array.zeroCreate (Conversion.outputCount plan stream (Array.length piece))

        match Conversion.step plan workspace stream (ReadOnlySpan piece) (Span output) with
        | Ok next -> next, output
        | Error fault -> failwith $"refused: %A{fault}"

    let branch, _ = run (Stream.start plan) first
    let _, left = run branch (Array.sub signal 300 100)
    let _, other = run branch (Array.sub signal 400 200)
    let _, again = run branch (Array.sub signal 300 100)
    same (Array.map BitConverter.SingleToInt32Bits left) (Array.map BitConverter.SingleToInt32Bits again)
    Assert.True(Array.length other > 0)
