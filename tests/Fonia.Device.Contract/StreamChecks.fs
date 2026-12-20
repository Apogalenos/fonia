module Fonia.Device.Contract.StreamChecks

open System
open System.Threading
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Tests.Allocation

/// <summary>
/// Whether the subject's backend has a callback of its own to call, which only a pull backend over a fake has.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>True when a rig opened for a one-frame block carries a callback.</returns>
let private hasCallback subject =
    match subject.Open (Streams.planFor subject [ 1 ]) (Streams.requestOf FloatingPoint32 1 DitherNone) with
    | Ok rig -> rig.Callback.IsSome
    | Error _ -> false

/// <summary>
/// Verifies that the bytes handed equal the format function over what the source gave whatever the block cuts, for a system that dictates the blocks.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyBytesEqualDictated subject =
    let period = subject.Period

    let cuts =
        [
            [ 0; 1; 7; period - 1; period; period + 1; 3 * period ]
            [ 1; 1; 1; 1; 1 ]
            [ period ]
            [ period - 1; period + 1 ]
            [ 3 * period; 0; 1 ]
        ]

    for encoding in Streams.encodings do
        for channels in [ 1; 2 ] do
            for dither in [ DitherNone; DitherTriangular; DitherAutomatic ] do
                for cut in cuts do
                    let rig =
                        Streams.opened subject (Streams.planFor subject cut) (Streams.requestOf encoding channels dither)

                    let grantedChannels = rig.Device.Granted.GrantedChannels
                    let samples = Streams.samplesOf (List.sum cut * grantedChannels)
                    let listening = Streams.listeningToFrames grantedChannels samples
                    Streams.runOnce rig listening.Source
                    Streams.same (Streams.packedOnce rig.Device.Granted samples) (rig.Heard())

/// <summary>
/// Verifies that a source that gives fewer frames than asked is padded with silence, for a system that dictates the blocks.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyPaddedDictated subject =
    let request = Streams.requestOf FloatingPoint32 1 DitherNone
    let short = Streams.opened subject (Streams.planFor subject [ 8; 8 ]) request
    let given = Streams.samplesOf 11
    let listening = Streams.listeningToFrames 1 given
    Streams.runOnce short listening.Source
    let padded = Array.append given (Array.create 5 0.0f)
    Streams.same (Streams.packedOnce short.Device.Granted padded) (short.Heard())
    let silent = Streams.opened subject (Streams.planFor subject [ 4; 4 ]) request
    let empty = Streams.listeningToFrames 1 (Streams.samplesOf 0)
    Streams.runOnce silent empty.Source
    Streams.same (Array.zeroCreate<byte> 32) (silent.Heard())

/// <summary>
/// Verifies that a stopped device started again continues the stream where it stopped, for a system that dictates the blocks.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyContinuesDictated subject =
    let rig =
        Streams.opened subject (Streams.planFor subject [ 5; 7 ]) (Streams.requestOf Integer16 2 DitherTriangular)

    let samples = Streams.samplesOf 48
    let listening = Streams.listeningToFrames 2 samples
    Streams.runOnce rig listening.Source
    Streams.runOnce rig listening.Source
    Streams.same (Streams.packedOnce rig.Device.Granted samples) (rig.Heard())

/// <summary>
/// Verifies that the source is lent whole frames of the granted channels, one span for each block that is not empty, for a system that dictates the blocks.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyLentDictated subject =
    let period = subject.Period
    let blocks = [ 0; 1; 7; period - 1; period; period + 1; 0 ]
    let nonEmpty = blocks |> List.filter (fun block -> block <> 0)

    for channels in [ 1; 2 ] do
        let listening = Streams.listeningToFrames channels (Streams.samplesOf (3 * period * channels))
        let rig = Streams.opened subject (Streams.planFor subject blocks) (Streams.requestOf FloatingPoint32 channels DitherNone)
        Streams.runOnce rig listening.Source
        let observed = listening.Lengths() |> List.filter (fun length -> length <> 0)
        Streams.same (nonEmpty |> List.map (fun block -> block * channels)) observed

/// <summary>
/// Verifies that a starved ring is silence in the bytes and counts one for each starved block, for a system that dictates the blocks.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStarvedDictated subject =
    let request = Streams.requestOf FloatingPoint32 1 DitherNone

    match Ring.make 1 16 with
    | Error fault -> Xunit.Assert.Fail $"the ring refused with %A{fault}"
    | Ok (writer, reader) ->
        let written = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |]
        Ring.write writer (ReadOnlySpan<float32>(written)) |> ignore
        let source = RingSource.make (LateStage.identity ()) reader
        let rig = Streams.opened subject (Streams.planFor subject [ 4; 4; 4 ]) request
        Streams.runOnce rig source.Source
        let expected = Array.append written (Array.zeroCreate<float32> 6)
        Streams.same (Streams.packedOnce rig.Device.Granted expected) (rig.Heard())
        Streams.same 2 (source.Starved())

        match Ring.make 1 8 with
        | Error fault -> Xunit.Assert.Fail $"the ring refused with %A{fault}"
        | Ok (writer, reader) ->
            let frames = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f; 7.0f; 8.0f |]
            Ring.write writer (ReadOnlySpan<float32>(frames)) |> ignore
            let source = RingSource.make (LateStage.identity ()) reader
            let rig = Streams.opened subject (Streams.planFor subject [ 4; 0; 4 ]) request
            Streams.runOnce rig source.Source
            Streams.same (Streams.packedOnce rig.Device.Granted frames) (rig.Heard())
            Streams.same 0 (source.Starved())


/// <summary>
/// Verifies, for a device that sizes its own blocks, that the bytes handed are the stream the source gave, whatever the encoding, the channels, the dither and the number of blocks.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="most">The most frames its blocks have.</param>
let private verifyBytesEqualOwn subject most =
    for encoding in Streams.encodings do
        for channels in [ 1; 2 ] do
            for dither in [ DitherNone; DitherTriangular; DitherAutomatic ] do
                for blocks in [ 0; 1; 2; 5 ] do
                    let rig = Streams.opened subject (Streams.planOfCount subject blocks) (Streams.requestOf encoding channels dither)
                    let grantedChannels = rig.Device.Granted.GrantedChannels
                    let listening = Streams.listeningToFrames grantedChannels (Streams.samplesOf ((blocks + 8) * most * grantedChannels))
                    Streams.runOwn rig listening blocks
                    Streams.holdsStream rig listening most blocks

/// <summary>
/// Verifies, for a device that sizes its own blocks, that a source that gives fewer frames than a block holds is padded with silence, and that a source with nothing gives silence.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="most">The most frames its blocks have.</param>
let private verifyPaddedOwn subject most =
    let request = Streams.requestOf FloatingPoint32 1 DitherNone
    let short = Streams.opened subject (Streams.planOfCount subject 4) request
    let listening = Streams.listeningToFrames 1 (Streams.samplesOf 11)
    Streams.runOwn short listening 4
    Streams.holdsStream short listening most 4
    Streams.same true (Streams.heardFrames short >= 11)
    let silent = Streams.opened subject (Streams.planOfCount subject 4) request
    let empty = Streams.listeningToFrames 1 (Streams.samplesOf 0)
    Streams.runOwn silent empty 4
    Streams.holdsStream silent empty most 4
    Streams.same true (silent.Heard() |> Array.forall (fun byte -> byte = 0uy))
    Streams.same true (Streams.heardFrames silent > 0)

/// <summary>
/// Verifies, for a device that sizes its own blocks, that a stopped device started again continues the stream from the frame its source was asked for last, whatever the device had not yet handed.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="most">The most frames its blocks have.</param>
let private verifyContinuesOwn subject most =
    let rig = Streams.opened subject (Streams.planOfCount subject 2) (Streams.requestOf Integer16 2 DitherTriangular)
    let channels = rig.Device.Granted.GrantedChannels
    let listening = Streams.listeningToFrames channels (Streams.samplesOf (12 * most * channels))
    Streams.runOwn rig listening 2
    Streams.holdsStream rig listening most 2
    let firstRun = rig.Heard()
    let askedBefore = List.sum (Streams.lentFrames channels listening)
    Streams.runOwn rig listening 2
    let both = rig.Heard()
    Streams.same firstRun (Array.sub both 0 (Array.length firstRun))
    let width = int (Frames.byteCount rig.Device.Granted 1)
    let everything = Streams.streamPacked rig.Device.Granted (listening.Given()) (Array.length both / width)
    Streams.startsWith (Array.sub everything (askedBefore * width) (Array.length everything - askedBefore * width)) (Array.sub both (Array.length firstRun) (Array.length both - Array.length firstRun))
    Streams.same true (Array.length both > Array.length firstRun)

/// <summary>
/// Verifies, for a device that sizes its own blocks, that the source is lent whole frames of the granted channels, each span within the bounds the subject declares, and that no block is handed to the system that was not lent for it.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="least">The fewest frames its blocks have.</param>
/// <param name="most">The most frames its blocks have.</param>
let private verifyLentOwn subject least most =
    for channels in [ 1; 2 ] do
        let rig = Streams.opened subject (Streams.planOfCount subject 3) (Streams.requestOf FloatingPoint32 channels DitherNone)
        let listening = Streams.listeningToFrames channels (Streams.samplesOf (12 * most * channels))
        Streams.runOwn rig listening 3
        let spans = listening.Lengths() |> List.filter (fun length -> length <> 0)
        Streams.same [] (spans |> List.filter (fun length -> length % channels <> 0))
        Streams.same [] (spans |> List.filter (fun length -> length / channels < least || length / channels > most))
        Streams.same true (List.length spans >= 3)
        Streams.same true (Streams.heardFrames rig <= List.sum (Streams.lentFrames channels listening))

/// <summary>
/// Verifies, for a device that sizes its own blocks, that a ring with fewer frames than a block holds gives silence after them and counts every block as starved, and that a ring with room for every block is never starved.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="least">The fewest frames its blocks have.</param>
/// <param name="most">The most frames its blocks have.</param>
let private verifyStarvedOwn subject least most =
    let request = Streams.requestOf FloatingPoint32 1 DitherNone

    match Ring.make 1 (4 * most), Ring.make 1 (4 * most) with
    | Ok(emptyingWriter, emptyingReader), Ok(roomyWriter, roomyReader) ->
        let held = Streams.samplesOf (least - 1)
        Ring.write emptyingWriter (ReadOnlySpan<float32>(held)) |> ignore
        let starving = RingSource.make (LateStage.identity ()) emptyingReader
        let short = Streams.opened subject (Streams.planOfCount subject 3) request
        Streams.same (Ok()) (short.Device.Start starving.Source)
        Streams.awaitOrStall (fun () -> starving.Starved() >= 3 && Streams.heardFrames short >= 3 * least) (fun () -> starving.Starved(), Streams.heardFrames short)
        Streams.same (Ok()) (short.Device.Stop())
        Streams.startsWith (Streams.streamPacked short.Device.Granted held (Streams.heardFrames short)) (short.Heard())
        Streams.same true (starving.Starved() >= 3 && starving.Starved() <= 4)
        let written = Streams.samplesOf (4 * most)
        Ring.write roomyWriter (ReadOnlySpan<float32>(written)) |> ignore
        let roomy = RingSource.make (LateStage.identity ()) roomyReader
        let served = Streams.opened subject (Streams.planOfCount subject 2) request
        Streams.same (Ok()) (served.Device.Start roomy.Source)
        Streams.awaitOrStall (fun () -> Streams.heardFrames served >= 2 * least) (fun () -> Streams.heardFrames served)
        Streams.same (Ok()) (served.Device.Stop())
        Streams.same 0 (roomy.Starved())
        Streams.startsWith (Streams.packedOnce served.Device.Granted written) (served.Heard())
    | Error fault, _
    | _, Error fault -> Xunit.Assert.Fail $"the ring refused with %A{fault}"

/// <summary>
/// Verifies that the bytes handed equal the format function over what the source gave whatever the block cuts, the blocks being the system's or the device's own.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyBytesEqual subject =
    match Streams.blockingOf subject with
    | Dictated -> verifyBytesEqualDictated subject
    | OwnBlocks(_, most) -> verifyBytesEqualOwn subject most

/// <summary>
/// Verifies that a source that gives fewer frames than asked is padded with silence, the blocks being the system's or the device's own.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyPadded subject =
    match Streams.blockingOf subject with
    | Dictated -> verifyPaddedDictated subject
    | OwnBlocks(_, most) -> verifyPaddedOwn subject most

/// <summary>
/// Verifies that a stopped device started again continues the stream where it stopped, the blocks being the system's or the device's own.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyContinues subject =
    match Streams.blockingOf subject with
    | Dictated -> verifyContinuesDictated subject
    | OwnBlocks(_, most) -> verifyContinuesOwn subject most

/// <summary>
/// Verifies that the source is lent whole frames of the granted channels, one span for each block that is not empty, the blocks being the system's or the device's own.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyLent subject =
    match Streams.blockingOf subject with
    | Dictated -> verifyLentDictated subject
    | OwnBlocks(least, most) -> verifyLentOwn subject least most

/// <summary>
/// Verifies that a starved ring is silence in the bytes and counts one for each starved block, the blocks being the system's or the device's own.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStarved subject =
    match Streams.blockingOf subject with
    | Dictated -> verifyStarvedDictated subject
    | OwnBlocks(least, most) -> verifyStarvedOwn subject least most

/// <summary>
/// Verifies that the callback's managed body allocates nothing.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyAllocation subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 1 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)

    let source =
        { new IFrameSource with
            /// <summary>Clears the lent span and says it filled its whole length.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The whole length of the span in samples.</returns>
            member _.Fill target =
                target.Clear()
                target.Length }

    Streams.same (Ok ()) (rig.Device.Start source)

    let callback =
        match rig.Callback with
        | Some callback -> callback
        | None -> fun _ -> Xunit.Assert.Fail "the subject has no callback"

    let sizes = [| 1; 7; subject.Period - 1; subject.Period; subject.Period + 1; 3 * subject.Period |]

    for size in sizes do
        callback size
        callback size

    let bytes =
        bytesOf (fun () ->
            for _ in 1 .. 2000 do
                for size in sizes do
                    callback size)

    Streams.same 0L bytes
    Streams.same (Ok ()) (rig.Device.Stop())

let checks =
    [
        { Sentence = Rules.bytesEqual; Applies = (fun _ -> true); Verify = verifyBytesEqual }
        { Sentence = Rules.padded; Applies = (fun _ -> true); Verify = verifyPadded }
        { Sentence = Rules.continues; Applies = (fun _ -> true); Verify = verifyContinues }
        { Sentence = Rules.lent; Applies = (fun _ -> true); Verify = verifyLent }
        { Sentence = Rules.starved; Applies = (fun _ -> true); Verify = verifyStarved }
        { Sentence = Rules.allocation; Applies = hasCallback; Verify = verifyAllocation }
    ]
