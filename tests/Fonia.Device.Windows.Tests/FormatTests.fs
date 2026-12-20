module Fonia.Device.Windows.Tests.FormatTests

open System
open Xunit
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support

let stereoFloatExtensible =
    [| 0xFEuy; 0xFFuy
       0x02uy; 0x00uy
       0x80uy; 0xBBuy; 0x00uy; 0x00uy
       0x00uy; 0xDCuy; 0x05uy; 0x00uy
       0x08uy; 0x00uy
       0x20uy; 0x00uy
       0x16uy; 0x00uy
       0x20uy; 0x00uy
       0x03uy; 0x00uy; 0x00uy; 0x00uy
       0x03uy; 0x00uy; 0x00uy; 0x00uy
       0x00uy; 0x00uy
       0x10uy; 0x00uy
       0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |]

let monoFloatPlain =
    [| 0x03uy; 0x00uy
       0x01uy; 0x00uy
       0x44uy; 0xACuy; 0x00uy; 0x00uy
       0x10uy; 0xB1uy; 0x02uy; 0x00uy
       0x04uy; 0x00uy
       0x20uy; 0x00uy
       0x00uy; 0x00uy |]

let stereoFloat =
    { Samples = IeeeFloat
      Channels = 2
      Rate = 48000
      ContainerBits = 32
      ValidBits = 32
      ChannelMask = 3u }

/// <summary>
/// The usual mix format of a shared-mode endpoint is read field by field.
/// </summary>
[<Fact>]
let ``a float stereo extensible format is read`` () =
    same (Ok stereoFloat) (MixFormat.parse stereoFloatExtensible)

/// <summary>
/// A plain structure of the float tag has no mask and its container is its valid bits.
/// </summary>
[<Fact>]
let ``a plain float format is read with no mask and the container as its valid bits`` () =
    same
        (Ok
            { Samples = IeeeFloat
              Channels = 1
              Rate = 44100
              ContainerBits = 32
              ValidBits = 32
              ChannelMask = 0u })
        (MixFormat.parse monoFloatPlain)

/// <summary>
/// The structure written for a format is the documented bytes, and reading them gives the format back.
/// </summary>
[<Fact>]
let ``a format is written as the documented extensible bytes and read back`` () =
    same stereoFloatExtensible (MixFormat.toBytes stereoFloat)
    same (Ok stereoFloat) (MixFormat.parse (MixFormat.toBytes stereoFloat))

/// <summary>
/// The tag and the sub-format decide what the samples are: 16-bit and 24-bit integer formats are read as integers, a tag or a sub-format nobody here names as itself.
/// </summary>
[<Fact>]
let ``the samples of a format are told by its tag or its sub-format`` () =
    let pcm16 = { stereoFloat with Samples = IntegerPcm; ContainerBits = 16; ValidBits = 16 }
    same (Ok pcm16) (MixFormat.parse (MixFormat.toBytes pcm16))
    let pcm24 = { stereoFloat with Samples = IntegerPcm; ContainerBits = 32; ValidBits = 24 }
    same (Ok pcm24) (MixFormat.parse (MixFormat.toBytes pcm24))
    let odd = { stereoFloat with Samples = OtherSamples 0x11 }
    same (Ok odd) (MixFormat.parse (MixFormat.toBytes odd))
    let plainOdd = Array.copy monoFloatPlain
    plainOdd[0] <- 0x55uy
    same (Ok(OtherSamples 0x55)) (MixFormat.parse plainOdd |> Result.map _.Samples)
    let plainPcm = Array.copy monoFloatPlain
    plainPcm[0] <- 0x01uy
    same (Ok IntegerPcm) (MixFormat.parse plainPcm |> Result.map _.Samples)

/// <summary>
/// The format written computes the byte rate and the block alignment from the channels, the rate and the container, so the pair the system checks agree.
/// </summary>
[<Fact>]
let ``the written block alignment and byte rate follow from the channels the rate and the container`` () =
    for channels, rate, bits in [ 1, 8000, 16; 2, 44100, 32; 6, 96000, 32; 8, 192000, 32 ] do
        let bytes = MixFormat.toBytes { stereoFloat with Channels = channels; Rate = rate; ContainerBits = bits; ValidBits = bits }
        same 40 bytes.Length
        same (uint16 (channels * bits / 8)) (BitConverter.ToUInt16(bytes, 12))
        same (uint32 (rate * channels * bits / 8)) (BitConverter.ToUInt32(bytes, 8))

/// <summary>
/// Formats of every channel count and rate that the structure can hold are written and read back unchanged.
/// </summary>
[<Fact>]
let ``formats of many channel counts and rates are written and read back`` () =
    for channels in [ 0; 1; 2; 3; 6; 8; 255 ] do
        for rate in [ 0; 1; 8000; 44100; 48000; 192000; 1000000 ] do
            for mask in [ 0u; 3u; 0x63Fu; 0xFFFFFFFFu ] do
                let format = { stereoFloat with Channels = channels; Rate = rate; ChannelMask = mask }
                same (Ok format) (MixFormat.parse (MixFormat.toBytes format))
