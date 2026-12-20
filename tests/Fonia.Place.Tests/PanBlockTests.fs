module Fonia.Place.Tests.PanBlockTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The two forms of writing a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// The two channels of a pan law.
/// </summary>
type private Channel =
    | LeftChannel
    | RightChannel

/// <summary>
/// The position of a number, which the test knows is a number.
/// </summary>
/// <param name="fraction">The number.</param>
/// <returns>The position.</returns>
let private positionOf fraction =
    match PanPosition.create fraction with
    | Ok position -> position
    | Error fault -> failwith $"{fraction} was refused: %A{fault}"

/// <summary>
/// The gains of a law at a number.
/// </summary>
/// <param name="law">The law.</param>
/// <param name="fraction">The position, a number.</param>
/// <returns>The gains.</returns>
let private gainsAt law fraction = PanLaw.gains law (positionOf fraction)

/// <summary>
/// The bit patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

let private lengths = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 64; 67 ]

let private half = BitConverter.SingleToUInt32Bits 0.5f

let private pins =
    [| 0.0f
       1.0f
       0.5f
       BitConverter.UInt32BitsToSingle(half - 1u)
       BitConverter.UInt32BitsToSingle(half + 1u)
       -0.0f
       -0.25f
       1.25f |]

/// <summary>
/// A seeded sweep of positions of a length, pinned with the ends, the centre and the values around them.
/// </summary>
/// <param name="length">The number of positions.</param>
/// <param name="seed">The seed of the sweep.</param>
/// <returns>The positions.</returns>
let private positionsOf length seed =
    let random = Random seed

    Array.init length (fun index ->
        match index < Array.length pins with
        | true -> pins[index]
        | false -> float32 (random.NextDouble() * 2.0 - 0.5))

/// <summary>
/// The scalar gains of one channel of a law over a block.
/// </summary>
/// <param name="channel">The channel.</param>
/// <param name="law">The law.</param>
/// <param name="positions">The positions.</param>
/// <returns>The gains of the channel.</returns>
let private scalarOf channel law positions =
    positions
    |> Array.map (fun position ->
        let gains = gainsAt law position

        match channel with
        | LeftChannel -> gains.LeftGain
        | RightChannel -> gains.RightGain)

/// <summary>
/// Writes one channel of a law over a block with one of the two forms.
/// </summary>
/// <param name="form">The form that writes the block.</param>
/// <param name="channel">The channel.</param>
/// <param name="law">The law.</param>
/// <param name="positions">The positions.</param>
/// <param name="target">The block written; it may be the positions themselves.</param>
let private write form channel law positions target =
    let source = ReadOnlySpan<float32>(positions, 0, Array.length positions)
    let written = Span<float32>(target, 0, Array.length target)

    match form, channel with
    | ByLanes, LeftChannel -> PanBlock.leftLanes law source written
    | ByLanes, RightChannel -> PanBlock.rightLanes law source written
    | ByNumbers, LeftChannel -> PanBlock.leftNumbers law source written
    | ByNumbers, RightChannel -> PanBlock.rightNumbers law source written

/// <summary>
/// Checks one channel of a law over every pinned length in both forms and in place.
/// </summary>
/// <param name="law">The law.</param>
/// <param name="channel">The channel.</param>
let private checkLaw law channel =
    for length in lengths do
        let positions = positionsOf length 20261219
        let expected = scalarOf channel law positions |> patternsOf

        for form in [ ByNumbers; ByLanes ] do
            let fresh = Array.create length -99.0f
            write form channel law positions fresh
            same expected (patternsOf fresh)

            let inPlace = Array.copy positions
            write form channel law inPlace inPlace
            same expected (patternsOf inPlace)

/// <summary>
/// The linear pan gains of a block are bit for bit the scalar gains at every position.
/// </summary>
[<Fact>]
let ``the linear pan gains of a block match the scalar gains bit for bit`` () =
    for channel in [ LeftChannel; RightChannel ] do
        checkLaw Linear channel

/// <summary>
/// The equal-power pan gains of a block are bit for bit the scalar gains at every position.
/// </summary>
[<Fact>]
let ``the equal-power pan gains of a block match the scalar gains bit for bit`` () =
    for channel in [ LeftChannel; RightChannel ] do
        checkLaw EqualPower channel

/// <summary>
/// The in-between pan gains of a block are bit for bit the scalar gains at every position.
/// </summary>
[<Fact>]
let ``the in-between pan gains of a block match the scalar gains bit for bit`` () =
    for channel in [ LeftChannel; RightChannel ] do
        checkLaw InBetween channel
