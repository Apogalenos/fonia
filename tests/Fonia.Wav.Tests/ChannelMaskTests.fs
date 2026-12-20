module Fonia.Wav.Tests.ChannelMaskTests

open Xunit
open Fonia.Wav

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private fivePointOne = [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ]
let private sevenPointOneWindows = fivePointOne @ [ SideLeft; SideRight ]
let private sevenPointOneRearLast = fivePointOne @ [ SideLeft; SideRight ]

/// <summary>
/// The bit numbers of the channel-mask page by hand: FL 0 to SR 10 and the top positions 11 to 17 (values 0x1 to 0x20000).
/// </summary>
/// <param name="position">A position.</param>
/// <returns>Its mask value stated by hand.</returns>
let private byHand position =
    match position with
    | FrontLeft -> 0x1u
    | FrontRight -> 0x2u
    | FrontCentre -> 0x4u
    | LowFrequency -> 0x8u
    | BackLeft -> 0x10u
    | BackRight -> 0x20u
    | FrontLeftOfCentre -> 0x40u
    | FrontRightOfCentre -> 0x80u
    | BackCentre -> 0x100u
    | SideLeft -> 0x200u
    | SideRight -> 0x400u
    | TopCentre -> 0x800u
    | TopFrontLeft -> 0x1000u
    | TopFrontCentre -> 0x2000u
    | TopFrontRight -> 0x4000u
    | TopBackLeft -> 0x8000u
    | TopBackCentre -> 0x10000u
    | TopBackRight -> 0x20000u

/// <summary>
/// The mask of 5.1 in the order of the bits is 0x3F.
/// </summary>
[<Fact>]
let ``the mask of 5.1 in the order of the bits is 0x3F`` () =
    same (Ok 0x3Fu) (ChannelMask.ofPositions fivePointOne)

/// <summary>
/// The mask of 7.1 home theatre with the back pair before the side pair is 0x63F.
/// </summary>
[<Fact>]
let ``the mask of 7.1 home theatre with the back pair before the side pair is 0x63F`` () =
    same (Ok 0x63Fu) (ChannelMask.ofPositions sevenPointOneWindows)

/// <summary>
/// The mask of the quadraphonic example is 0x33.
/// </summary>
[<Fact>]
let ``the mask of the quadraphonic example is 0x33`` () =
    same (Ok 0x33u) (ChannelMask.ofPositions [ FrontLeft; FrontRight; BackLeft; BackRight ])

/// <summary>
/// Each position alone has the mask value counted from the page.
/// </summary>
[<Fact>]
let ``each position alone has the mask value counted from the page`` () =
    for position in [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; FrontLeftOfCentre; FrontRightOfCentre; BackCentre; SideLeft; SideRight; TopCentre; TopFrontLeft; TopFrontCentre; TopFrontRight; TopBackLeft; TopBackCentre; TopBackRight ] do
        same (Ok(byHand position)) (ChannelMask.ofPositions [ position ])

/// <summary>
/// The positions of a mask come back in the order of its bits.
/// </summary>
[<Fact>]
let ``the positions of a mask come back in the order of its bits`` () =
    same (Ok fivePointOne) (ChannelMask.positionsOf 0x3Fu)
    same (Ok sevenPointOneWindows) (ChannelMask.positionsOf 0x63Fu)

/// <summary>
/// A mask with a bit the sources do not record is refused naming the lowest such bit.
/// </summary>
[<Fact>]
let ``a mask with a bit the sources do not record is refused naming the lowest such bit`` () =
    same (Error(BitNotRecorded 18)) (ChannelMask.positionsOf 0x40000u)
    same (Error(BitNotRecorded 31)) (ChannelMask.positionsOf 0x8000_0001u)

/// <summary>
/// No channels have no mask.
/// </summary>
[<Fact>]
let ``no channels have no mask`` () =
    same (Error NoPositionsStated) (ChannelMask.ofPositions [])
    same (Error NoPositionsStated) (ChannelMask.permutationToMaskOrder [])
    same (Ok []) (ChannelMask.positionsOf 0u)

/// <summary>
/// A position given twice is refused naming it.
/// </summary>
[<Fact>]
let ``a position given twice is refused naming it`` () =
    same (Error(PositionRepeated FrontCentre)) (ChannelMask.ofPositions [ FrontLeft; FrontCentre; FrontRight; FrontCentre ])

/// <summary>
/// An order against the bits is refused with the order the mask imposes and swaps nothing.
/// </summary>
[<Fact>]
let ``an order against the bits is refused with the order the mask imposes and swaps nothing`` () =
    let cinema = [ FrontLeft; FrontCentre; FrontRight; BackLeft; BackRight; LowFrequency ]
    same (Error(OrderNotExpressible fivePointOne)) (ChannelMask.ofPositions cinema)

/// <summary>
/// 7.1 with the side pair before the back pair is refused as not expressible.
/// </summary>
[<Fact>]
let ``7.1 with the side pair before the back pair is refused as not expressible`` () =
    let sidesFirst = [ FrontLeft; FrontRight; FrontCentre; LowFrequency; SideLeft; SideRight; BackLeft; BackRight ]
    same (Error(OrderNotExpressible sevenPointOneRearLast)) (ChannelMask.ofPositions sidesFirst)

/// <summary>
/// The permutation of an order in the bits is the identity.
/// </summary>
[<Fact>]
let ``the permutation of an order in the bits is the identity`` () =
    same (Ok [ 0; 1; 2; 3; 4; 5 ]) (ChannelMask.permutationToMaskOrder fivePointOne)

/// <summary>
/// The permutation of the cinema order names the caller's index at each place of the file.
/// </summary>
[<Fact>]
let ``the permutation of the cinema order names the caller's index at each place of the file`` () =
    let cinema = [ FrontLeft; FrontCentre; FrontRight; BackLeft; BackRight; LowFrequency ]
    same (Ok [ 0; 2; 1; 5; 3; 4 ]) (ChannelMask.permutationToMaskOrder cinema)

/// <summary>
/// The permutation of a repeated position is refused.
/// </summary>
[<Fact>]
let ``the permutation of a repeated position is refused`` () =
    same (Error(PositionRepeated BackLeft)) (ChannelMask.permutationToMaskOrder [ BackLeft; FrontLeft; BackLeft ])
