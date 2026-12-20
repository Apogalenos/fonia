module Fonia.Files.Tests.SpeakerFileTests

open System
open Xunit
open Fonia.Files
open Fonia.Output
open Fonia.Place
open Fonia.Wav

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
/// A layout from a list of channels in degrees, or a failed test.
/// </summary>
/// <param name="channels">The channels.</param>
/// <returns>The layout.</returns>
let private layoutOf channels =
    match Layout.ofDegrees channels with
    | Ok layout -> layout
    | Error fault -> failwithf "the layout was refused with %A" fault

/// <summary>
/// A layout of one loudspeaker at an azimuth in degrees, positive to the left.
/// </summary>
/// <param name="azimuth">The azimuth.</param>
/// <returns>The layout.</returns>
let private soleAt azimuth =
    layoutOf [ LoudspeakerAt(azimuth * 1.0<degree>, 0.0<degree>) ]

/// <summary>
/// The layout of a standard value, or a failed test.
/// </summary>
/// <param name="made">The standard layout's result.</param>
/// <returns>The layout.</returns>
let private standard made =
    match made with
    | Ok layout -> layout
    | Error fault -> failwithf "the layout was refused with %A" fault

/// <summary>
/// The places the file function names for a layout.
/// </summary>
/// <param name="layout">The layout.</param>
/// <returns>The places or the fault.</returns>
let private placed layout = SpeakerFile.placesOf layout

/// <summary>
/// The stored layouts have the places of the Windows masks, in their order.
/// </summary>
[<Fact>]
let ``the stored layouts have the places of the channel masks`` () =
    same (Ok(StatedPlaces [ FrontCentre ])) (placed (standard StandardLayout.mono))
    same (Ok(StatedPlaces [ FrontLeft; FrontRight ])) (placed (standard StandardLayout.stereo))
    same (Ok(StatedPlaces [ FrontLeft; FrontRight; BackLeft; BackRight ])) (placed (standard StandardLayout.quadraphonic))
    same (Ok(StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ])) (placed (standard StandardLayout.fivePointOne))
    same (Ok(StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; SideLeft; SideRight ])) (placed (standard StandardLayout.sevenPointOneWindows))

/// <summary>
/// The sectors of the rule: front under 60 degrees, side up to 100, back beyond, centre on the axis.
/// </summary>
[<Fact>]
let ``a loudspeaker is front, side or back by its angle from the front`` () =
    for azimuth, position in
        [ 0.0, FrontCentre
          30.0, FrontLeft
          -30.0, FrontRight
          59.0, FrontLeft
          61.0, SideLeft
          90.0, SideLeft
          -90.0, SideRight
          99.0, SideLeft
          101.0, BackLeft
          135.0, BackLeft
          -135.0, BackRight
          180.0, BackCentre ] do
        same (Ok(StatedPlaces [ position ])) (placed (soleAt azimuth))

/// <summary>
/// A loudspeaker above the horizontal plane is a top position of the mask, and one below it has no position among the ones recorded for a file, so the layout is refused with the channel.
/// </summary>
[<Fact>]
let ``a loudspeaker above the plane is a top and one below the plane is refused`` () =
    same (Ok(StatedPlaces [ TopFrontCentre ])) (placed (layoutOf [ LoudspeakerAt(0.0<degree>, 45.0<degree>) ]))
    same (Error(ChannelAboveOrBelow 0)) (placed (layoutOf [ LoudspeakerAt(0.0<degree>, -45.0<degree>) ]))

/// <summary>
/// The sectors of the rule for a raised loudspeaker: centre on the axis or overhead, front when it is ahead of the listener, back otherwise.
/// </summary>
[<Fact>]
let ``a raised loudspeaker is a top front or a top back by its azimuth and a top centre overhead`` () =
    for azimuth, elevation, position in
        [ 0.0, 30.0, TopFrontCentre
          180.0, 30.0, TopBackCentre
          30.0, 30.0, TopFrontLeft
          -30.0, 30.0, TopFrontRight
          89.0, 30.0, TopFrontLeft
          -89.0, 30.0, TopFrontRight
          91.0, 30.0, TopBackLeft
          -91.0, 30.0, TopBackRight
          110.0, 30.0, TopBackLeft
          -110.0, 30.0, TopBackRight
          0.0, 90.0, TopCentre
          45.0, 90.0, TopCentre ] do
        same (Ok(StatedPlaces [ position ])) (placed (layoutOf [ LoudspeakerAt(azimuth * 1.0<degree>, elevation * 1.0<degree>) ]))

/// <summary>
/// The standard layouts with height have the places of the mask in the order of its bits, and the masks of Microsoft's bits summed: the top front pair is bits twelve and fourteen, the top back pair bits fifteen and seventeen.
/// </summary>
[<Fact>]
let ``the standard layouts with height have the places and the masks of the channel mask`` () =
    let five = [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ]
    let sevenPlaces = five @ [ SideLeft; SideRight ]

    for made, positions, mask in
        [ StandardLayout.fivePointOneTwo, five @ [ TopFrontLeft; TopFrontRight ], 0x503Fu
          StandardLayout.fivePointOneFour, five @ [ TopFrontLeft; TopFrontRight; TopBackLeft; TopBackRight ], 0x2D03Fu
          StandardLayout.sevenPointOneFour, sevenPlaces @ [ TopFrontLeft; TopFrontRight; TopBackLeft; TopBackRight ], 0x2D63Fu ] do
        same (Ok(StatedPlaces positions)) (placed (standard made))
        same (Ok mask) (ChannelMask.ofPositions positions)

/// <summary>
/// A frame of 7.1.4 is written with the mask of its places and read back with them.
/// </summary>
[<Fact>]
let ``a seven one four frame is written with its places and read back`` () =
    match SpeakerFile.ofSamples (grantOf 12) (standard StandardLayout.sevenPointOneFour) (ReadOnlyMemory(Array.create 12 0.25f)) with
    | Error fault -> failwithf "refused with %A" fault
    | Ok bytes ->
        match WavReader.readDescribed bytes with
        | Ok contents ->
            same
                (StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; SideLeft; SideRight; TopFrontLeft; TopFrontRight; TopBackLeft; TopBackRight ])
                contents.ContentsPlaces
        | Error error -> failwithf "unreadable %A" error

/// <summary>
/// A channel with no stated place among stated ones cannot be left out of a mask, so the layout is refused with the channel.
/// </summary>
[<Fact>]
let ``a channel with no stated place is refused`` () =
    same (Error(PlaceNotStatedInLayout 2)) (placed (layoutOf [ LoudspeakerAt(30.0<degree>, 0.0<degree>); LoudspeakerAt(-30.0<degree>, 0.0<degree>); PlaceNotStated ]))

/// <summary>
/// Headphones have no loudspeaker positions.
/// </summary>
[<Fact>]
let ``headphones are refused`` () =
    same (Error LayoutIsHeadphones) (placed Headphones)

/// <summary>
/// A 5.1 layout and one frame are the file built by hand: sixty-eight bytes of header with the mask 0x3F, then the six samples.
/// </summary>
[<Fact>]
let ``a 5.1 frame is written as the file built by hand`` () =
    let frame = [| 0.5f; -0.5f; 0.5f; -0.5f; 0.5f; -0.5f |]

    let expected =
        Array.concat
            [ "RIFF"B; [| 0x54uy; 0uy; 0uy; 0uy |]; "WAVE"B
              "fmt "B; [| 0x28uy; 0uy; 0uy; 0uy |]
              [| 0xFEuy; 0xFFuy; 0x06uy; 0x00uy; 0x80uy; 0xBBuy; 0x00uy; 0x00uy; 0x00uy; 0x94uy; 0x11uy; 0x00uy |]
              [| 0x18uy; 0x00uy; 0x20uy; 0x00uy; 0x16uy; 0x00uy; 0x20uy; 0x00uy |]
              [| 0x3Fuy; 0x00uy; 0x00uy; 0x00uy |]
              [| 0x03uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |]
              "data"B; [| 0x18uy; 0uy; 0uy; 0uy |]
              [| 0x00uy; 0x00uy; 0x00uy; 0x3Fuy; 0x00uy; 0x00uy; 0x00uy; 0xBFuy; 0x00uy; 0x00uy; 0x00uy; 0x3Fuy; 0x00uy; 0x00uy; 0x00uy; 0xBFuy; 0x00uy; 0x00uy; 0x00uy; 0x3Fuy; 0x00uy; 0x00uy; 0x00uy; 0xBFuy |] ]

    match SpeakerFile.ofSamples (grantOf 6) (standard StandardLayout.fivePointOne) (ReadOnlyMemory frame) with
    | Ok bytes -> same expected (bytes.ToArray())
    | Error fault -> failwithf "refused with %A" fault

/// <summary>
/// The stereo and mono layouts are written in the extensible form, since only it names a place, and read back with their places.
/// </summary>
[<Fact>]
let ``a stereo frame is written with its places and read back`` () =
    match SpeakerFile.ofSamples (grantOf 2) (standard StandardLayout.stereo) (ReadOnlyMemory [| 0.25f; -0.25f |]) with
    | Error fault -> failwithf "refused with %A" fault
    | Ok bytes ->
        match WavReader.readDescribed bytes with
        | Ok contents -> same (StatedPlaces [ FrontLeft; FrontRight ]) contents.ContentsPlaces
        | Error error -> failwithf "unreadable %A" error

/// <summary>
/// The Core Audio 7.1 order, side pair before back pair, is not the order of the mask's bits, so it is refused and nothing is swapped.
/// </summary>
[<Fact>]
let ``the Core Audio 7.1 order is refused as not expressible`` () =
    let frame = Array.create 8 0.5f

    same
        (Error(SpeakerFileNotWritten(NotFramed(PlacesRefused(OrderNotExpressible [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; SideLeft; SideRight ])))))
        (SpeakerFile.ofSamples (grantOf 8) (standard StandardLayout.sevenPointOneCoreAudio) (ReadOnlyMemory frame) |> Result.map (fun bytes -> bytes.ToArray()))

/// <summary>
/// A grant of other channels than the layout has is refused.
/// </summary>
[<Fact>]
let ``a grant of other channels than the layout has is refused`` () =
    same
        (Error(LayoutChannelsDiffer(6, 2)))
        (SpeakerFile.ofSamples (grantOf 2) (standard StandardLayout.fivePointOne) (ReadOnlyMemory(Array.create 2 0.0f)) |> Result.map (fun bytes -> bytes.ToArray()))

/// <summary>
/// Headphones are refused by the file function with the fault of the places.
/// </summary>
[<Fact>]
let ``headphones are refused by the file function`` () =
    same
        (Error(LayoutNotExpressed LayoutIsHeadphones))
        (SpeakerFile.ofSamples (grantOf 2) Headphones (ReadOnlyMemory(Array.create 2 0.0f)) |> Result.map (fun bytes -> bytes.ToArray()))
