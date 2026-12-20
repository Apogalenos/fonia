namespace Fonia.Device

open System
open System.Threading
open Fonia.Output
open Fonia.Primitives

/// <summary>
/// The last managed point of a backend: where it tells a test the bytes it has just written into the system's buffer.
/// </summary>
/// <remarks>
/// A backend takes one as a parameter of its open function and calls Observe from its callback or its loop with the span of the
/// system's buffer after the format function has written it, so that a test holds the very bytes that were handed to the system.
/// It is the last managed point, not the hardware: that the system then plays what it was handed is the system's. No global and
/// no static cell holds one: the value is made by the test and passed in.
/// </remarks>
type ITap =
    /// <summary>Notes the bytes the backend has just handed to the system.</summary>
    /// <param name="written">The bytes, in the granted format; the tap never keeps the span.</param>
    abstract Observe: written: ReadOnlySpan<byte> -> unit

/// <summary>
/// Why a tap could not be made.
/// </summary>
type TapFault = CapacityNegative of capacity: int

/// <summary>
/// A tap and the functions that read back what it noted.
/// </summary>
[<NoEquality; NoComparison>]
type Tapped =
    {
        /// The tap a backend is given.
        Tap: ITap
        /// A copy of the bytes noted so far, in order, up to the capacity; read after the device has stopped.
        Captured: unit -> byte[]
        /// The bytes that did not fit the capacity and were not kept; zero when the capture is complete.
        Lost: unit -> int64
    }

module Tap =

    let silent =
        { new ITap with
            /// <summary>Does nothing.</summary>
            /// <param name="written">The bytes, ignored.</param>
            member _.Observe _ = () }

    /// <summary>
    /// Makes a tap that keeps the first bytes noted, up to a capacity, in storage made now.
    /// </summary>
    /// <param name="capacity">The number of bytes kept, from zero.</param>
    /// <returns>The tap with its readers, or why it cannot be made.</returns>
    /// <remarks>
    /// Observe allocates nothing and takes no lock: it is called from the device's thread only. What it copies is published by a volatile write of the count, and Captured, read from another thread after the device has stopped, reads the count by a volatile read first.
    /// </remarks>
    let make capacity =
        match capacity with
        | negative when negative < 0 -> Error(CapacityNegative capacity)
        | _ ->
            let storage = Array.zeroCreate<byte> capacity
            let kept = ref 0
            let lost = ref 0L

            Ok
                { Tap =
                    { new ITap with
                        /// <summary>Keeps as much of the bytes as the capacity has room for and counts the rest as lost.</summary>
                        /// <param name="written">The bytes, in the granted format; the tap never keeps the span.</param>
                        member _.Observe written =
                            let free = capacity - kept.Value
                            let take = min free written.Length
                            written.Slice(0, take).CopyTo(Span<byte>(storage, kept.Value, take))
                            Volatile.Write(&lost.contents, lost.Value + int64 (written.Length - take))
                            Volatile.Write(&kept.contents, kept.Value + take) }
                  Captured = fun () -> Array.sub storage 0 (Volatile.Read(&kept.contents))
                  Lost = fun () -> Volatile.Read(&lost.contents) }

/// <summary>
/// How a capture differs from the render it should equal.
/// </summary>
type Difference =
    | Identical
    | LengthDiffers of expected: int * captured: int
    | FirstDifference of byteIndex: int * frame: int * expected: byte * captured: byte

module Capture =

    /// <summary>
    /// The bytes an offline render becomes in the granted format: the render's samples through the format function from position zero.
    /// </summary>
    /// <param name="grant">The grant.</param>
    /// <param name="samples">The render's samples, interleaved, the granted channels of each frame.</param>
    /// <returns>The bytes, or the refusal of the format function.</returns>
    let rendered grant samples =
        match grant.GrantedChannels with
        | channels when channels < 1 -> Error(ChannelsNotPositive channels)
        | channels ->
            let frames = Array.length samples / channels
            let bytes = Array.zeroCreate<byte> (int (Frames.byteCount grant frames))

            Frames.pack
                grant
                0UL<sample>
                (ReadOnlySpan<float32>(samples, 0, Array.length samples))
                (Span<byte>(bytes, 0, Array.length bytes))
            |> Result.map (fun () -> bytes)

    /// <summary>
    /// Compares the bytes a tap captured with the bytes the render becomes.
    /// </summary>
    /// <param name="grant">The grant, which says how many bytes a frame takes.</param>
    /// <param name="expected">The bytes the render becomes.</param>
    /// <param name="captured">The bytes the tap captured.</param>
    /// <returns>Identical; or the first byte that differs in the part both hold, with its frame; or, when that part is the same, the two lengths.</returns>
    let compare grant expected captured =
        let bytesPerFrame = max 1 (int (Frames.byteCount grant 1))
        let common = min (Array.length expected) (Array.length captured)

        match Array.tryFindIndex (fun index -> expected[index] <> captured[index]) (Array.init common id) with
        | Some byteIndex -> FirstDifference(byteIndex, byteIndex / bytesPerFrame, expected[byteIndex], captured[byteIndex])
        | None when Array.length expected <> Array.length captured -> LengthDiffers(Array.length expected, Array.length captured)
        | None -> Identical
