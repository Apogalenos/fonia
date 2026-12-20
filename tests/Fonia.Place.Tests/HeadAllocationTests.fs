[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.HeadAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario
open Fonia.Tests.Allocation

/// <summary>
/// The bytes the thread allocates in one render of a block of some voices, as the least of three readings after the same render ran once.
/// </summary>
/// <param name="voices">How many voices sound.</param>
/// <param name="frames">The block's frames, even.</param>
/// <returns>The bytes.</returns>
let private bytesOfRender voices frames =
    let slots = [ for number in 1..3 -> if number <= voices then Sounding(voiceOf number (Array.create frames 0.5f) (staysAt 1.0 0.0 -1.0)) else Silent ]
    let block = blockOf frames 0L slots
    let trajectory = stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L (int64 frames)
    let state = started 3
    let workspace = workspaceOf state frames
    let left = Array.zeroCreate<float32> frames
    let right = Array.zeroCreate<float32> frames

    let once () =
        match HeadRenderer.render state block trajectory (ReadOnlySpan<float32>()) workspace (Span<float32>(left)) (Span<float32>(right)) with
        | Ok _ -> ()
        | Error fault -> failwith $"refused: %A{fault}"

    bytesOf once

/// <summary>
/// The bytes of a float32 array of some elements: the object header and method table and the length (24 bytes), the elements, rounded up to a multiple of eight.
/// </summary>
/// <param name="elements">The number of elements.</param>
/// <returns>The bytes.</returns>
let private arrayBytes elements = 24L + 8L * ((4L * int64 elements + 7L) / 8L)

/// <summary>
/// What a render allocates, counted from the source before any run, with the working memory lent: nothing for the result (`Result` is a struct in this FSharp.Core, returned in the caller's frame: the test states it), the next state (the header and method table, the setting and the slots' references, and the next frame, a struct of an integer tag and an int64: 16 + 8 + 8 + 16 = 48 bytes), the array of the slots' memories (24 bytes of header and length and 8 for each slot) and, for each sounding slot, its `Remembered` cell (16 + the tail's and the ramp's references 8 + 8 + the last sample 8 + the generation and the delay 4 + 4 = 48 bytes) and its tail (an array of the capacity, 160 bytes at 34 samples); a slot that is not sounding is the one shared `Vacant`. Nothing else: no list, closure, option or array that the block's length or the number of its segments or pieces could grow, and nothing per sample.
/// </summary>
/// <param name="slots">The number of slots.</param>
/// <param name="sounding">The number of sounding slots.</param>
/// <param name="capacity">The renderer's capacity in samples.</param>
/// <returns>The bytes.</returns>
let private countedBytes slots sounding capacity =
    48L + (24L + 8L * int64 slots) + int64 sounding * (48L + arrayBytes capacity)

/// <summary>
/// A render with its working memory lent allocates exactly the next state, counted from the source: the same bytes for a block of 2 frames and of 1000, for none to three sounding voices, and for a voice in several segments under a trajectory of several pieces.
/// </summary>
/// <remarks>
/// The figure is counted from the source before the run and is exact with tiered compilation off, which this project sets in its project file (PITFALLS T-022); under the default tiering it is an upper bound. The test runs in the collection that runs alone.
/// </remarks>
[<Fact>]
let ``a render allocates exactly the next state and nothing that grows with the block`` () =
    same true typeof<Result<int, int>>.IsValueType
    let capacity = HeadRenderer.capacity (started 3)

    for voices in 0..3 do
        for frames in [ 2; 64; 128; 256; 1000 ] do
            same (countedBytes 3 voices capacity) (bytesOfRender voices frames)

/// <summary>
/// A render of no sounding voice allocates the same bytes however long the block is.
/// </summary>
[<Fact>]
let ``a render of silent slots allocates the same whatever the block's length`` () =
    same (bytesOfRender 0 2) (bytesOfRender 0 4096)

/// <summary>
/// A block of three voices of one, two and three segments of motion, under the scenario's trajectory over a stretch that its poses cut into two pieces, allocates the figure counted from the source for three sounding voices: the segments and the pieces are walked, not collected.
/// </summary>
/// <remarks>
/// The figure is counted from the source before the run and is exact with tiered compilation off, which this project sets in its project file (PITFALLS T-022); under the default tiering it is an upper bound. The test runs in the collection that runs alone.
/// </remarks>
[<Fact>]
let ``voices in several segments under several pieces allocate the counted bytes`` () =
    let dry = Array.create 300 0.25f
    let ramp = staysAt 1.0 0.0 -1.0
    let other = staysAt -2.0 1.0 -3.0

    let voice lengths =
        Sounding
            { VoiceGeneration = 1
              VoiceBegin = 100L
              VoiceDry = dry
              VoiceMotion = lengths |> List.map (fun length -> { SegmentLength = length; SegmentRamp = if length % 2 = 0 then ramp else other }) }

    let block = blockOf 300 100L [ voice [ 300 ]; voice [ 100; 200 ]; voice [ 51; 100; 149 ] ]
    let trajectory = trajectoryOfScenario 100 300
    let state = started 3
    let workspace = workspaceOf state 300
    let left = Array.zeroCreate<float32> 300
    let right = Array.zeroCreate<float32> 300

    let once () =
        match HeadRenderer.render state block trajectory (ReadOnlySpan<float32>()) workspace (Span<float32>(left)) (Span<float32>(right)) with
        | Ok _ -> ()
        | Error fault -> failwith $"refused: %A{fault}"

    let bytes = bytesOf once
    same 2 (List.length (Trajectory.pieces trajectory))
    same (countedBytes 3 3 (HeadRenderer.capacity state)) bytes
