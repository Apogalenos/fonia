namespace Fonia.Device.Android

open System
open System.Threading
open Fonia.Output

/// <summary>
/// What the tap kept: the last managed point of a stream, as values read back after the run.
/// </summary>
[<NoEquality; NoComparison>]
type Tap =
    {
        /// Every byte the system took, in order, in the granted format, up to the room the tap was made with.
        Taken: unit -> byte[]
        /// The number of bytes kept so far.
        Count: unit -> int
        /// Whether the system took more than the tap had room for.
        Overflowed: unit -> bool
        /// The bytes the writing thread had allocated when each write was called, in order, up to the room the tap was made with.
        AllocatedAtWrite: unit -> int64[]
    }

module Tap =

    /// <summary>
    /// Wraps a set of system calls so that what the system takes is kept at the last managed point, after the write has answered.
    /// </summary>
    /// <param name="room">The bytes the tap can keep, and the number of writes whose allocation it can keep.</param>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <returns>The tap and the calls to open the device with.</returns>
    /// <remarks>
    /// The tap is the last point of the library's code before the system: it keeps the bytes the write took, not what the system does with them (that the system then plays what it was handed is the system's, and the listener's ear). The width of a frame is read from the stream's facts when they are read. The wrapper allocates nothing on a write: the room is made once and each write is a block copy and two stores.
    /// </remarks>
    let over room calls =
        let kept = Array.zeroCreate<byte> room
        let keptLength = ref 0
        let overflowed = ref false
        let allocated = Array.zeroCreate<int64> room
        let writes = ref 0
        let width = ref 0

        let read handle =
            let facts = calls.Read handle

            width.Value <-
                match facts.StreamEncoding with
                | Some encoding -> facts.StreamChannels * SampleEncoding.bytesPerSample encoding
                | None -> 0

            facts

        let write handle bytes offset frames timeout =
            let index = writes.Value
            writes.Value <- index + 1

            match index < allocated.Length with
            | true -> allocated.[index] <- GC.GetAllocatedBytesForCurrentThread()
            | false -> ()

            let taken = calls.Write handle bytes offset frames timeout

            match taken > 0 with
            | false -> taken
            | true ->
                let count = taken * width.Value

                match keptLength.Value + count <= kept.Length with
                | true ->
                    Buffer.BlockCopy(bytes, offset, kept, keptLength.Value, count)
                    keptLength.Value <- keptLength.Value + count
                | false -> overflowed.Value <- true

                taken

        { Taken = fun () -> Array.sub kept 0 (Volatile.Read(&keptLength.contents))
          Count = fun () -> Volatile.Read(&keptLength.contents)
          Overflowed = fun () -> Volatile.Read(&overflowed.contents)
          AllocatedAtWrite = fun () -> Array.sub allocated 0 (min (Volatile.Read(&writes.contents)) allocated.Length) },
        { calls with Read = read; Write = write }
