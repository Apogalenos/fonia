module Fonia.Device.Tests.RingSourceTests

open System
open System.Threading.Tasks
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.RingSupport

/// <summary>
/// A ring of one channel written with the numbers one up from a start, and a source over it with the identity stage.
/// </summary>
/// <param name="length">The ring's length.</param>
/// <param name="written">How many frames to write, numbered from one.</param>
/// <returns>The writer, and the source with its count.</returns>
let private filled length written =
    let writer, reader = ringOf 1 length
    let frames = Array.init written (fun index -> float32 (index + 1))
    same written (Ring.write writer (ReadOnlySpan<float32>(frames)))
    writer, RingSource.make (LateStage.identity ()) reader

/// <summary>
/// A block the ring can fill is given whole, and the count of starved blocks stays zero.
/// </summary>
[<Fact>]
let ``a block the ring can fill is given whole and is not starved`` () =
    let _, source = filled 16 10
    let given, block = askedFor source.Source 6
    same [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |] given
    same [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |] block
    same 0 (source.Starved())

/// <summary>
/// A block the ring cannot fill gets the frames the ring had, silence after them (the sentinel the test put in the block is gone), and one starved block is counted; the next block continues where the ring was.
/// </summary>
[<Fact>]
let ``a short ring gives what it has, pads silence, counts one and loses no frame`` () =
    let writer, source = filled 16 10
    askedFor source.Source 6 |> ignore
    let given, block = askedFor source.Source 6
    same [| 7.0f; 8.0f; 9.0f; 10.0f |] given
    same [| 7.0f; 8.0f; 9.0f; 10.0f; 0.0f; 0.0f |] block
    same 1 (source.Starved())
    let more = [| 11.0f; 12.0f |]
    same 2 (Ring.write writer (ReadOnlySpan<float32>(more)))
    let after, _ = askedFor source.Source 6
    same [| 11.0f; 12.0f |] after
    same 2 (source.Starved())

/// <summary>
/// An empty ring gives nothing and counts; a block of no frames is never starved.
/// </summary>
[<Fact>]
let ``an empty ring is silence and a block of no frames is not starved`` () =
    let _, source = filled 16 0
    let given, block = askedFor source.Source 4
    same [||] given
    same [| 0.0f; 0.0f; 0.0f; 0.0f |] block
    same 1 (source.Starved())
    askedFor source.Source 0 |> ignore
    same 1 (source.Starved())

/// <summary>
/// The count saturates at the largest 32-bit integer and never wraps to a negative one: the stage starts two blocks short of it and is starved five times.
/// </summary>
[<Fact>]
let ``the count of starved blocks saturates and does not wrap`` () =
    let _, reader = ringOf 1 8
    let source = RingSource.make (LateStage.identityFrom (Int32.MaxValue - 2)) reader
    let seen = [ for _ in 1..5 -> askedFor source.Source 3 |> ignore; source.Starved() ]
    same [ Int32.MaxValue - 1; Int32.MaxValue; Int32.MaxValue; Int32.MaxValue; Int32.MaxValue ] seen

/// <summary>
/// A stage other than the identity is another struct implementing the same interface: here one that doubles the frames the ring had and keeps its own count of blocks as its state, and the source threads that state from one call to the next.
/// </summary>
[<Fact>]
let ``another stage is another struct of the same interface and its state is threaded`` () =
    let writer, reader = ringOf 1 16
    let source = RingSource.make { BlocksMade = 0 } reader
    Ring.write writer (ReadOnlySpan<float32>([| 1.0f; 2.0f; 3.0f; 4.0f |])) |> ignore
    let first, _ = askedFor source.Source 2
    let second, _ = askedFor source.Source 4
    same [| 2.0f; 4.0f |] first
    same [| 6.0f; 8.0f |] second
    same 2 (source.Starved())

/// <summary>
/// The count is written by the device's thread and read by another: after the device's thread has asked for starved blocks, the reader sees the whole count.
/// </summary>
[<Fact>]
let ``the count is seen from another thread`` () =
    let _, source = filled 16 0

    let work =
        Task.Factory.StartNew(
            Func<unit>(fun () ->
                for _ in 1..1000 do
                    askedFor source.Source 4 |> ignore),
            TaskCreationOptions.LongRunning
        )

    Assert.True(work.Wait(TimeSpan.FromSeconds 60.0), "the reading task did not end within a minute")
    same 1000 (source.Starved())
