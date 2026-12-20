module Fonia.Device.Windows.Tests.FormatDamageTests

open Xunit
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.FormatTests
open Fonia.Device.Windows.Tests.Support

/// <summary>
/// A copy of some bytes with a run of bytes written at an offset.
/// </summary>
/// <param name="offset">Where in the copy the run starts.</param>
/// <param name="replacement">The bytes to write.</param>
/// <param name="bytes">The bytes to copy.</param>
/// <returns>The damaged copy.</returns>
let private replacing offset replacement bytes =
    let damaged = Array.copy bytes
    Array.blit replacement 0 damaged offset replacement.Length
    damaged

/// <summary>
/// An extensible format cut to fewer than sixteen bytes is too short, with its length stated.
/// </summary>
[<Fact>]
let ``an extensible format cut to fewer than 16 bytes is too short`` () =
    for length in 0 .. 15 do
        same (Error(TooShort length)) (MixFormat.parse (Array.take length stereoFloatExtensible))

/// <summary>
/// An extensible format cut to sixteen or seventeen bytes asks for its forty bytes, as every cut from eighteen to thirty-nine does.
/// </summary>
[<Fact>]
let ``an extensible format cut to 16 or 17 bytes asks for its 40 bytes as every cut from 18 to 39 does`` () =
    for length in 16 .. 39 do
        same (Error(ExtensionTruncated(length, 40))) (MixFormat.parse (Array.take length stereoFloatExtensible))

/// <summary>
/// An extensible format whose extension size is not twenty-two is refused with the size it states.
/// </summary>
[<Fact>]
let ``an extensible format whose extension size is not 22 is refused with the size stated`` () =
    for size in [ 0uy; 21uy; 23uy ] do
        let damaged = replacing 16 [| size; 0x00uy |] stereoFloatExtensible
        same (Error(ExtensionSizeWrong(int size))) (MixFormat.parse damaged)

/// <summary>
/// A rate above the signed 32-bit range is refused with the rate as written.
/// </summary>
[<Fact>]
let ``a rate above the signed 32-bit range is refused with the rate as written`` () =
    for replacement, expected in
        [ [| 0x00uy; 0x00uy; 0x00uy; 0x80uy |], 0x80000000u
          [| 0xFFuy; 0xFFuy; 0xFFuy; 0xFFuy |], 0xFFFFFFFFu ] do
        let damaged = replacing 4 replacement stereoFloatExtensible
        same (Error(RateOutOfRange expected)) (MixFormat.parse damaged)

/// <summary>
/// A block alignment one off the channels and the container is refused with both numbers.
/// </summary>
[<Fact>]
let ``a block alignment one off the channels and the container is refused with both numbers`` () =
    let higher = replacing 12 [| 0x09uy |] stereoFloatExtensible
    same (Error(BlockAlignDisagrees(9, 8))) (MixFormat.parse higher)
    let lower = replacing 12 [| 0x07uy |] stereoFloatExtensible
    same (Error(BlockAlignDisagrees(7, 8))) (MixFormat.parse lower)

/// <summary>
/// A byte rate one off the rate and the block alignment is refused with the stated and computed rates.
/// </summary>
[<Fact>]
let ``a byte rate one off the rate and the block alignment is refused with the stated and computed rates`` () =
    let higher = replacing 8 [| 0x01uy; 0xDCuy; 0x05uy; 0x00uy |] stereoFloatExtensible
    same (Error(ByteRateDisagrees(384001u, 384000u))) (MixFormat.parse higher)
    let lower = replacing 8 [| 0xFFuy; 0xDBuy; 0x05uy; 0x00uy |] stereoFloatExtensible
    same (Error(ByteRateDisagrees(383999u, 384000u))) (MixFormat.parse lower)

/// <summary>
/// A plain tag outside float and integer names its samples as itself, with no mask and the container as its valid bits.
/// </summary>
[<Fact>]
let ``a plain tag outside float and integer names its samples as itself and drops the extensible mask and valid bits`` () =
    for tag, expected in [ 0uy, 0; 2uy, 2; 0x50uy, 0x50 ] do
        let damaged = replacing 0 [| tag; 0x00uy |] stereoFloatExtensible
        same
            (Ok
                { Samples = OtherSamples expected
                  Channels = 2
                  Rate = 48000
                  ContainerBits = 32
                  ValidBits = 32
                  ChannelMask = 0u })
            (MixFormat.parse damaged)

/// <summary>
/// An extensible float whose sub-format lies outside the standard base is samples named by Data1 alone.
/// </summary>
[<Fact>]
let ``an extensible float whose sub-format has Data2 not zero is samples named by Data1 alone`` () =
    let damaged = replacing 28 [| 0x01uy |] stereoFloatExtensible
    same
        (Ok
            { Samples = OtherSamples 3
              Channels = 2
              Rate = 48000
              ContainerBits = 32
              ValidBits = 32
              ChannelMask = 3u })
        (MixFormat.parse damaged)

/// <summary>
/// A plain format of sixteen bytes without an extension size is read with its container as its valid bits.
/// </summary>
[<Fact>]
let ``a plain format of 16 bytes without an extension size is read with its container as its valid bits`` () =
    same
        (Ok
            { Samples = IeeeFloat
              Channels = 1
              Rate = 44100
              ContainerBits = 32
              ValidBits = 32
              ChannelMask = 0u })
        (MixFormat.parse (Array.take 16 monoFloatPlain))

/// <summary>
/// A plain format whose extension size claims more bytes than it has says how many it needs.
/// </summary>
[<Fact>]
let ``a plain format whose extension size claims more bytes than it has says how many it needs`` () =
    let damaged = replacing 16 [| 0x05uy; 0x00uy |] monoFloatPlain
    same (Error(ExtensionTruncated(18, 23))) (MixFormat.parse damaged)

/// <summary>
/// Any single byte of the extensible format set to any value never throws and gives either a format or a fault.
/// </summary>
[<Fact>]
let ``a single damaged byte anywhere in the extensible format never throws and gives a result`` () =
    for position in 0 .. 39 do
        for value in 0 .. 255 do
            let damaged = Array.copy stereoFloatExtensible
            damaged[position] <- byte value
            match MixFormat.parse damaged with
            | Ok _
            | Error _ -> ()
