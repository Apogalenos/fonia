module Fonia.Place.Tests.HeadBlockTests

open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport

/// <summary>
/// The position along a ramp from (0, 0, 0) to (10, -20, 5) between samples 100 and 200 is the point itself up to the start and from the end, and the straight line between, worked by hand at a quarter, a half and three quarters.
/// </summary>
[<Fact>]
let ``a ramp holds its ends outside and is a straight line between`` () =
    let ramp = rampOf 100L 200L (placeAt 0.0 0.0 0.0) (placeAt 10.0 -20.0 5.0)
    let at sample = SourceRamp.positionAt ramp sample
    same (struct (0.0, 0.0, 0.0)) (at 99L)
    same (struct (0.0, 0.0, 0.0)) (at 100L)
    same (struct (2.5, -5.0, 1.25)) (at 125L)
    same (struct (5.0, -10.0, 2.5)) (at 150L)
    same (struct (7.5, -15.0, 3.75)) (at 175L)
    same (struct (10.0, -20.0, 5.0)) (at 200L)
    same (struct (10.0, -20.0, 5.0)) (at 201L)
    same (struct (3.0, 4.0, 5.0)) (SourceRamp.positionAt (staysAt 3.0 4.0 5.0) 123456L)
    same (struct (3.0, 4.0, 5.0)) (SourceRamp.positionAt (staysAt 3.0 4.0 5.0) -7L)

/// <summary>
/// A ramp that ends at or before its start is refused with both samples.
/// </summary>
[<Fact>]
let ``a ramp that does not end after it starts is refused`` () =
    let refused start ending = SourceRamp.between start ending (placeAt 0.0 0.0 0.0) (placeAt 1.0 1.0 1.0) |> Result.map ignore
    same (Error(RampEndsBeforeItStarts(5L, 5L))) (refused 5L 5L)
    same (Error(RampEndsBeforeItStarts(6L, 5L))) (refused 6L 5L)
    same (Ok()) (refused 5L 6L)

/// <summary>
/// A block is refused with no frame, a voice whose dry sound is not one sample a frame, a segment with no frame, or segments that do not add up to the block, the first fault in slot order.
/// </summary>
[<Fact>]
let ``a block that is not whole is refused with its facts`` () =
    let ramp = staysAt 0.0 0.0 0.0
    let voice frames lengths =
        Sounding
            { VoiceGeneration = 1
              VoiceBegin = 0L
              VoiceDry = Array.zeroCreate frames
              VoiceMotion = lengths |> List.map (fun length -> { SegmentLength = length; SegmentRamp = ramp }) }

    let refused frames slots = DryBlock.create frames 0L slots |> Result.map ignore
    same (Error NoFrames) (refused 0 [])
    same (Error(DryLengthDiffers(1, 10, 9))) (refused 10 [ Silent; voice 9 [ 9 ] ])
    same (Error(SegmentWithoutFrames(0, 1))) (refused 10 [ voice 10 [ 10; 0 ] ])
    same (Error(SegmentWithoutFrames(0, 0))) (refused 10 [ voice 10 [ -1; 11 ] ])
    same (Error(MotionDoesNotCoverBlock(2, 9, 10))) (refused 10 [ Silent; Silent; voice 10 [ 4; 5 ] ])
    same (Error(MotionDoesNotCoverBlock(0, 11, 10))) (refused 10 [ voice 10 [ 4; 7 ] ])
    same (Error(DryLengthDiffers(0, 10, 3))) (refused 10 [ voice 3 [ 3 ]; voice 10 [ 4 ] ])
    same (Ok()) (refused 10 [ voice 10 [ 4; 6 ]; Silent ])
    same (Ok()) (refused 1 [])

    let block = blockOf 10 77L [ Silent; voice 10 [ 10 ] ]
    same 10 (DryBlock.frames block)
    same 77L (DryBlock.first block)
    same 2 (Array.length (DryBlock.slots block))
