module Fonia.Engine.Tests.PublishedSupport

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// One voice of a published block as the test reads it from the store: the slot, the generation, the begin frame, the dry samples and the ramp.
/// </summary>
type HeardVoice =
    {
        /// <summary>The slot of the voice.</summary>
        HeardSlot: int
        /// <summary>The generation of the instance in the slot.</summary>
        HeardGeneration: int
        /// <summary>The begin frame of the instance.</summary>
        HeardBegin: int64
        /// <summary>The dry samples, one for each frame of the block.</summary>
        HeardDry: float32[]
        /// <summary>The ramp of the instance's source.</summary>
        HeardRamp: SourceRamp
    }

/// <summary>
/// One published block as the test reads it: its first frame, its frames, its bed and its voices in slot order.
/// </summary>
type Published =
    {
        /// <summary>The first frame on the sample clock.</summary>
        PublishedFirst: int64
        /// <summary>The number of frames.</summary>
        PublishedFrames: int
        /// <summary>The bed of the block.</summary>
        PublishedBed: float32[]
        /// <summary>The voiced slots in ascending slot order.</summary>
        PublishedVoices: HeardVoice list
    }

/// <summary>
/// What a run of commands gave: the bed and the journal as before, and the blocks every call published, in order.
/// </summary>
type Played =
    {
        /// <summary>The bed, journal and last engine of the run.</summary>
        Run: Rendered
        /// <summary>The blocks of every call, one call after the other, each call's in order.</summary>
        Blocks: Published list
        /// <summary>For each call, the number of blocks it published.</summary>
        BlocksOfCalls: int list
    }

/// <summary>
/// The buffers lent to the calls of a test, with a number of stores, which must be made.
/// </summary>
/// <param name="length">The longest call.</param>
/// <param name="blocks">The stores lent.</param>
/// <param name="engine">The engine.</param>
/// <returns>The buffers.</returns>
let lentWith length blocks engine =
    match Lent.make length blocks engine with
    | Ok made -> made
    | Error refused -> failwith $"the buffers of the test were refused: %A{refused}"

/// <summary>
/// One store read as a published block: its first frame, frames, bed and voices in slot order.
/// </summary>
/// <param name="store">The store.</param>
/// <returns>The block.</returns>
let publishedOf store =
    let voiceOf slot =
        match DryStore.generation slot store, DryStore.begins slot store, DryStore.ramp slot store with
        | ValueSome generation, ValueSome began, ValueSome ramp ->
            Some
                { HeardSlot = slot
                  HeardGeneration = generation
                  HeardBegin = began
                  HeardDry = (DryStore.dry slot store).ToArray()
                  HeardRamp = ramp }
        | ValueNone, _, _
        | _, ValueNone, _
        | _, _, ValueNone -> None

    { PublishedFirst = DryStore.first store
      PublishedFrames = DryStore.frames store
      PublishedBed = (DryStore.bed store).ToArray()
      PublishedVoices = [ 0 .. DryStore.slotCount store - 1 ] |> List.choose voiceOf }

/// <summary>
/// The blocks the stores of the buffers hold after a call, those that have frames, in order.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <returns>The blocks.</returns>
let publishedBy lent =
    Lent.stores lent
    |> Array.filter (fun store -> DryStore.frames store > 0)
    |> Array.map publishedOf
    |> List.ofArray

/// <summary>
/// Runs commands as Rendered's play does and collects what every call published.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine before the first command.</param>
/// <param name="commands">The commands in order.</param>
/// <returns>The samples, entries, last engine, and the blocks of every call.</returns>
let playPublishing lent engine commands =
    let total =
        commands
        |> List.sumBy (fun command ->
            match command with
            | Advance length -> int (length / 1L<sample>)
            | Deliver _ -> 0)

    let output = Array.zeroCreate<float32> total

    let step (before, offset, entries, blocks, counts) command =
        match command with
        | Deliver scheduled -> Engine.enter [ scheduled ] before, offset, entries, blocks, counts
        | Advance length ->
            let count = int (length / 1L<sample>)
            let next, recorded = calledOnce lent output offset count before
            let made = publishedBy lent
            next, offset + count, entries @ recorded, blocks @ made, counts @ [ List.length made ]

    let ended, _, recorded, blocks, counts = List.fold step (engine, 0, [], [], []) commands

    { Run =
        { Heard = output
          Recorded = recorded
          Ended = ended }
      Blocks = blocks
      BlocksOfCalls = counts }

/// <summary>
/// The per-frame table of the specification (S45) of published blocks: for every frame, the number of Sounding slots, then for each in ascending slot order the slot, the generation, the dry sample's bits and the position's three doubles' bits.
/// </summary>
/// <param name="blocks">The blocks in order.</param>
/// <returns>The bytes of the table.</returns>
let tableOf blocks =
    use bytes = new MemoryStream()
    use writer = new BinaryWriter(bytes)

    for block in blocks do
        for frame in 0 .. block.PublishedFrames - 1 do
            writer.Write(byte (List.length block.PublishedVoices))

            for voice in block.PublishedVoices do
                let struct (x, y, z) = SourceRamp.positionAt voice.HeardRamp (block.PublishedFirst + int64 frame)
                writer.Write(byte voice.HeardSlot)
                writer.Write(uint32 voice.HeardGeneration)
                writer.Write(BitConverter.SingleToUInt32Bits voice.HeardDry[frame])
                writer.Write(BitConverter.DoubleToUInt64Bits x)
                writer.Write(BitConverter.DoubleToUInt64Bits y)
                writer.Write(BitConverter.DoubleToUInt64Bits z)

    writer.Flush()
    bytes.ToArray()

/// <summary>
/// The bytes of a stored file of the score vectors.
/// </summary>
/// <param name="stem">The name of the stored files without their extension.</param>
/// <param name="extension">The extension, with its dot.</param>
/// <returns>The bytes.</returns>
let storedBytesOf stem extension =
    File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"{stem}{extension}"))

/// <summary>
/// The SHA-256 of bytes as the stored files write it: 64 lower-case hexadecimal digits.
/// </summary>
/// <param name="bytes">The bytes.</param>
/// <returns>The digits.</returns>
let hexHashOf bytes = Convert.ToHexString(SHA256.HashData(Array.copy bytes)).ToLowerInvariant()

/// <summary>
/// The hash a stored `.sha256`-style file holds.
/// </summary>
/// <param name="stem">The name of the stored files without their extension.</param>
/// <param name="extension">The extension of the hash file, with its dot.</param>
/// <returns>The 64 digits.</returns>
let storedHashOf stem extension = (Text.Encoding.ASCII.GetString(storedBytesOf stem extension)).Trim()

/// <summary>
/// The bytes of the samples as a stored `.samples` file writes them.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>Four bytes each, little-endian.</returns>
let sampleBytesOf samples =
    samples |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))

/// <summary>
/// The script of a placed score, the engine it names and buffers for all of it with a number of stores.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <param name="blocks">The stores lent.</param>
/// <returns>The script, the engine and the buffers.</returns>
let scriptWith name blocks =
    let script = read keyOfLabel name
    let engine = engineForScript script
    script, engine, lentWith (totalOf script) blocks engine
