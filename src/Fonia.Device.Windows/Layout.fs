namespace Fonia.Device.Windows

open System
open System.Runtime.InteropServices

/// <summary>
/// WAVEFORMATEX of mmreg.h, packed to one byte as the header does, eighteen bytes.
/// </summary>
[<Struct; StructLayout(LayoutKind.Sequential, Pack = 1)>]
type WaveFormatEx =
    {
        /// The format tag.
        FormatTag: uint16
        /// The channels of a frame.
        Channels: uint16
        /// The frames a second.
        SamplesPerSec: uint32
        /// The bytes a second.
        AvgBytesPerSec: uint32
        /// The bytes of a frame.
        BlockAlign: uint16
        /// The bits of the container of a sample.
        BitsPerSample: uint16
        /// The bytes that follow the structure.
        ExtraSize: uint16
    }

/// <summary>
/// WAVEFORMATEXTENSIBLE of mmreg.h, packed to one byte, forty bytes.
/// </summary>
[<Struct; StructLayout(LayoutKind.Sequential, Pack = 1)>]
type WaveFormatExtensible =
    {
        /// The plain format.
        Format: WaveFormatEx
        /// The bits of a sample that hold information.
        ValidBitsPerSample: uint16
        /// The speaker positions.
        ChannelMask: uint32
        /// The sub-format identifier.
        SubFormat: Guid
    }

/// <summary>
/// PROPERTYKEY of wtypes.h: a format identifier and a property identifier, twenty bytes.
/// </summary>
[<Struct; StructLayout(LayoutKind.Sequential)>]
type PropertyKey =
    {
        /// The format identifier.
        FormatId: Guid
        /// The property identifier.
        PropertyId: uint32
    }

/// <summary>
/// PROPVARIANT of propidl.h as far as the probe reads it: the type tag, three reserved words, and the two pointer-sized words that hold the largest member of its union; 24 bytes on a 64-bit machine.
/// </summary>
[<Struct; StructLayout(LayoutKind.Sequential)>]
type PropertyVariant =
    {
        /// The type tag.
        Type: uint16
        /// Reserved.
        First: uint16
        /// Reserved.
        Second: uint16
        /// Reserved.
        Third: uint16
        /// The first pointer-sized word of the union: the string pointer of a string.
        Pointer: nativeint
        /// The second pointer-sized word of the union.
        Further: nativeint
    }
