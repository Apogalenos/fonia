module Fonia.Files.Tests.ScoreLayoutFileTests

open System
open Xunit
open Fonia.Engine
open Fonia.Files
open Fonia.Output
open Fonia.Place
open Fonia.Wav
open Fonia.Engine.Tests.ReadmeScore

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The grant of some channels of float32 samples at 48000 frames per second.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <returns>The grant.</returns>
let private grantOf channels =
    {
        GrantedRate = 48000
        GrantedChannels = channels
        GrantedEncoding = FloatingPoint32
        GrantedDither = Undithered
        RateDifference = None
        ChannelDifference = None
        EncodingDifference = None
        DitherDifference = None
    }

/// <summary>
/// The layout of a standard value, or a failed test.
/// </summary>
/// <param name="made">The standard layout's result.</param>
/// <returns>The layout.</returns>
let private standard made =
    match made with
    | Ok layout -> layout
    | Error fault -> failwithf "the layout was refused with %A" fault

let private placed =
    [ Score.writtenAtSecond 0.0 (Score.startPlaced 4 1 (-1.0, 0.0, -2.0) [ "pitch", 220.0 ])
      Score.writtenAtSecond 0.0 (Score.glideTo 1 (1.0, 0.0, -2.0) (InSeconds 0.2))
      Score.atSecond 0.25 (Score.release 1) ]

/// <summary>
/// A score on one, two and six channels is written as a file that reads back with as many channels, the frames bit for bit and the places of the layout, and the same journal.
/// </summary>
/// <param name="channels">The channels of the layout.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(6)>]
let ``a score on one, two and six channels is a file that reads back with its frames and places`` channels =
    let layout, places =
        match channels with
        | 1 -> standard StandardLayout.mono, StatedPlaces [ FrontCentre ]
        | 2 -> standard StandardLayout.stereo, StatedPlaces [ FrontLeft; FrontRight ]
        | _ -> standard StandardLayout.fivePointOne, StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ]

    match
        Score.renderOnLayout 48000 4 0.01 4096 definitions placed 12000 layout Score.listenerAtOrigin,
        ScoreLayoutFile.render (grantOf channels) 4 0.01 4096 definitions placed 12000 layout Score.listenerAtOrigin
    with
    | Ok(frames, journal), Ok(bytes, fileJournal) ->
        same (List.length journal.Entries) (List.length fileJournal.Entries)

        match WavReader.readDescribed bytes with
        | Error error -> Assert.Fail $"the file was not read: %A{error}"
        | Ok contents ->
            same places contents.ContentsPlaces
            same channels (Recording.channelCount contents.ContentsRecording)
            same 12000 (Recording.frameCount contents.ContentsRecording)

            let read = Recording.channels contents.ContentsRecording

            for channel in 0 .. channels - 1 do
                for frame in 0 .. 11999 do
                    if BitConverter.SingleToUInt32Bits(Array.item frame (Array.item channel read)) <> BitConverter.SingleToUInt32Bits(Array.item (frame * channels + channel) frames) then
                        Assert.Fail $"channel {channel} frame {frame} differs"
    | other -> Assert.Fail $"the score was not written: %A{other |> fst |> Result.map ignore} %A{other |> snd |> Result.map ignore}"

/// <summary>
/// Headphones are two channels of a file with no stated places, and the Core Audio 7.1 order is refused by the writer, nothing reordered.
/// </summary>
[<Fact>]
let ``headphones are a plain pair and an order the mask cannot hold is refused`` () =
    let frames =
        match Score.renderOnLayout 48000 4 0.01 4096 definitions placed 3000 Headphones Score.listenerAtOrigin with
        | Ok(found, _) -> found
        | Error fault -> failwithf "the score was not rendered: %A" fault

    match ScoreLayoutFile.render (grantOf 2) 4 0.01 4096 definitions placed 3000 Headphones Score.listenerAtOrigin with
    | Ok(bytes, _) ->
        match WavReader.readDescribed bytes with
        | Ok contents ->
            same NoStatedPlaces contents.ContentsPlaces
            same 3000 (Recording.frameCount contents.ContentsRecording)

            let read = Recording.channels contents.ContentsRecording
            let bitsOf samples = samples |> Array.map BitConverter.SingleToUInt32Bits
            same (bitsOf (Array.init 3000 (fun frame -> Array.item (2 * frame) frames))) (bitsOf (Array.item 0 read))
            same (bitsOf (Array.init 3000 (fun frame -> Array.item (2 * frame + 1) frames))) (bitsOf (Array.item 1 read))
        | Error error -> Assert.Fail $"the file was not read: %A{error}"
    | Error fault -> Assert.Fail $"headphones were not written: %A{fault}"

    match ScoreLayoutFile.render (grantOf 8) 4 0.01 4096 definitions placed 3000 (standard StandardLayout.sevenPointOneCoreAudio) Score.listenerAtOrigin with
    | Error(LayoutFileNotWritten(SpeakerFileNotWritten(NotFramed(PlacesRefused(OrderNotExpressible _))))) -> ()
    | other -> Assert.Fail $"an order that is not expressible was expected: %A{other |> Result.map ignore}"
