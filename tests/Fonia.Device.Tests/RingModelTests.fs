module Fonia.Device.Tests.RingModelTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.RingSupport

/// <summary>
/// What the model of a ring holds: the samples in order, and the frames it can hold.
/// </summary>
type private Model =
    {
        /// The samples held, oldest first.
        Held: float32 list
        /// The channels of a frame.
        Width: int
        /// The frames the ring holds.
        Capacity: int
    }

/// <summary>
/// A step of a generated sequence.
/// </summary>
type private Step =
    | Write of frames: int
    | Read of frames: int

/// <summary>
/// The model after a write: what fits is held, the rest is dropped, and the frames written are what the ring must say.
/// </summary>
/// <param name="samples">The samples offered.</param>
/// <param name="model">The model before.</param>
/// <returns>The model after and the frames written.</returns>
let private modelWrite samples model =
    let heldFrames = List.length model.Held / model.Width
    let frames = min (Array.length samples / model.Width) (model.Capacity - heldFrames)
    { model with Held = model.Held @ List.ofArray (Array.sub samples 0 (frames * model.Width)) }, frames

/// <summary>
/// The model after a read: the oldest samples, as many whole frames as asked and held.
/// </summary>
/// <param name="asked">The samples asked for.</param>
/// <param name="model">The model before.</param>
/// <returns>The model after and the samples read.</returns>
let private modelRead asked model =
    let frames = min (asked / model.Width) (List.length model.Held / model.Width)
    let taken = List.take (frames * model.Width) model.Held
    { model with Held = List.skip (frames * model.Width) model.Held }, taken

/// <summary>
/// A generated sequence of steps from a seed: sizes from none to a little more than two lengths.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="length">The length of the ring in frames.</param>
/// <param name="count">The number of steps.</param>
/// <returns>The steps.</returns>
let private stepsOf seed length count =
    let random = Random(seed)

    List.init count (fun _ ->
        let frames = random.Next(0, 2 * length + 4)

        match random.Next 2 with
        | 0 -> Write frames
        | _ -> Read frames)

/// <summary>
/// Drives a ring and its model through steps, failing at the first difference in a count, a sample's bits, the free frames or the available frames, and at any fill outside zero to the length.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="length">The length in frames.</param>
/// <param name="steps">The steps.</param>
let private compareThrough channels length steps =
    let writer, reader = ringOf channels length
    let start = { Held = []; Width = channels; Capacity = length }

    let final, _ =
        steps
        |> List.fold
            (fun (model, next) step ->
                match step with
                | Write frames ->
                    let samples = run next (frames * channels)
                    let afterwards, expected = modelWrite samples model
                    same expected (writeAll writer samples)
                    afterwards, next + uint32 samples.Length
                | Read frames ->
                    let afterwards, expected = modelRead (frames * channels) model
                    same (List.map numberOf expected) (readSome reader channels (frames * channels) |> Array.map numberOf |> List.ofArray)
                    afterwards, next
                |> fun (afterwards, next) ->
                    let there = Ring.available reader
                    let room = Ring.free writer
                    Assert.InRange(there, 0, length)
                    Assert.InRange(room, 0, length)
                    same (List.length afterwards.Held / channels) there
                    same (length - there) room
                    afterwards, next)
            (start, 0u)

    same true (List.length final.Held / channels <= length)

/// <summary>
/// A ring against a plain model under generated sequences of writes and reads on one thread, bit for bit, at lengths that are and are not powers of two, and one, two and three channels; the fill is never negative or beyond the length.
/// </summary>
[<Fact>]
let ``a ring equals its model under generated writes and reads`` () =
    for channels in [ 1; 2; 3 ] do
        for length in [ 1; 2; 3; 4; 5; 7; 8; 16; 63; 64; 65; 100; 127; 128; 129; 1000 ] do
            for seed in 1..40 do
                compareThrough channels length (stepsOf (seed * 1000 + length) length 300)

/// <summary>
/// The refusals of the maker are typed values, and none of them allocates the storage first.
/// </summary>
[<Fact>]
let ``a ring that cannot be made is a typed refusal`` () =
    same (Error(ChannelsNotPositive 0)) (Ring.make 0 10 |> Result.map ignore)
    same (Error(LengthNotPositive 0)) (Ring.make 1 0 |> Result.map ignore)
    same (Error(LengthNotPositive -5)) (Ring.make 1 -5 |> Result.map ignore)
    same (Error(LengthTooLarge(Ring.longestLength + 1, 1))) (Ring.make 1 (Ring.longestLength + 1) |> Result.map ignore)
    same 536870912 Ring.longestLength
    same (Error(LengthTooLarge(Ring.longestLength, 8))) (Ring.make 8 Ring.longestLength |> Result.map ignore)
    same (Error(LengthTooLarge(Ring.longestLength, 4))) (Ring.make 4 Ring.longestLength |> Result.map ignore)

/// <summary>
/// A ring of one frame holds one frame: the edge of every index.
/// </summary>
[<Fact>]
let ``a ring of one frame writes one and refuses the next until it is read`` () =
    let writer, reader = ringOf 1 1
    same 1 (Ring.lengthOf writer)
    same 1 (Ring.channelsOf writer)
    same 1 (writeAll writer (run 10u 1))
    same 0 (writeAll writer (run 11u 1))
    same 0 (Ring.free writer)
    same [| numbered 10u |] (readSome reader 1 1)
    same 0 (Array.length (readSome reader 1 1))
    same 1 (writeAll writer (run 12u 3))
    same [| numbered 12u |] (readSome reader 1 4)

/// <summary>
/// Nothing asked, nothing moved: an empty source and an empty target, on an empty and on a full ring.
/// </summary>
[<Fact>]
let ``an empty write and an empty read move nothing`` () =
    let writer, reader = ringOf 1 4
    same 0 (writeAll writer [||])
    same 0 (Array.length (readSome reader 1 0))
    same 4 (writeAll writer (run 0u 4))
    same 0 (writeAll writer [||])
    same 0 (Array.length (readSome reader 1 0))
    same 4 (Ring.available reader)

/// <summary>
/// A ring written to the brim takes no more and loses nothing: unread samples are never overwritten.
/// </summary>
[<Fact>]
let ``a full ring takes nothing more and keeps every unread sample`` () =
    let writer, reader = ringOf 1 6
    same 6 (writeAll writer (run 100u 6))
    same 0 (writeAll writer (run 200u 3))
    same 0 (Ring.free writer)
    same (run 100u 6) (readSome reader 1 10)

/// <summary>
/// Writes and reads that cross the end of the storage, at every offset, keep the order.
/// </summary>
[<Fact>]
let ``a block that crosses the end of the storage keeps its order at every offset`` () =
    for length in [ 5; 8 ] do
        for offset in 0 .. 2 * length do
            let writer, reader = ringOf 1 length
            let mutable moved = 0

            while moved < offset do
                let step = min 3 (offset - moved)
                writeAll writer (run 0u step) |> ignore
                readSome reader 1 step |> ignore
                moved <- moved + step

            same length (writeAll writer (run 1000u length))
            same (run 1000u length) (readSome reader 1 length)

/// <summary>
/// Frames of two channels move whole: a trailing part of a frame is ignored in a write and not written in a read.
/// </summary>
[<Fact>]
let ``a part of a frame is neither written nor read`` () =
    let writer, reader = ringOf 2 3
    same 2 (writeAll writer (run 1u 5))
    same [| numbered 1u; numbered 2u |] (readSome reader 2 3)
    same [| numbered 3u; numbered 4u |] (readSome reader 2 4)
    same 0 (Ring.available reader)

/// <summary>
/// Underruns and overruns counted by a caller from the counts the ring returns are exact: worked by hand on one thread.
/// </summary>
[<Fact>]
let ``the shortfalls a caller counts from the returned counts are exact`` () =
    let writer, reader = ringOf 1 10
    let underrun asked = asked - Array.length (readSome reader 1 asked)
    let overrun frames = frames - writeAll writer (run 0u frames)
    same 4 (underrun 4)
    same 15 (overrun 25)
    same 0 (underrun 10)
    same 0 (overrun 10)
    same 3 (overrun 3)
    same 0 (underrun 4)
    same 5 (overrun 9)
    same 5 (underrun 15)

/// <summary>
/// Both indices at the last position, the producer wraps its index to one, and the consumer's fill is two: a difference of indices is reduced by adding twice the length, never by a remainder that keeps a negative sign.
/// </summary>
[<Fact>]
let ``a fill across the wrap of the indices is reduced to a positive count`` () =
    let writer, reader = ringOf 1 4
    same 4 (writeAll writer (run 0u 4))
    same 4 (Array.length (readSome reader 1 4))
    same 3 (writeAll writer (run 0u 3))
    same 3 (Array.length (readSome reader 1 3))
    same 4 (Ring.free writer)
    same 2 (writeAll writer (run 50u 2))
    same 2 (Ring.available reader)
    same 2 (Ring.free writer)
    same (run 50u 2) (readSome reader 1 4)

/// <summary>
/// A ring of the longest length is made, and a write and a read of one frame at its start move the indices without overflow.
/// </summary>
[<Fact>]
let ``a ring of the longest length is made and used`` () =
    let writer, reader = ringOf 1 Ring.longestLength
    same Ring.longestLength (Ring.free writer)
    same 1 (writeAll writer (run 9u 1))
    same Ring.longestLength (Ring.free writer + 1)
    same [| numbered 9u |] (readSome reader 1 1)
