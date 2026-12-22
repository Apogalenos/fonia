namespace Fonia.Device

open Fonia

/// <summary>
/// How the samples of a format are written.
/// </summary>
type SampleFormat =
    | WholeSamples of bits: int
    | FloatingSamples of bits: int
    | SampleFormatNotStated

/// <summary>
/// The audio chip behind an output, as far as the system says.
/// </summary>
type AudioChip =
    | ChipNamed of maker: string * model: string
    | ChipNumbered of maker: int * device: int
    | ChipNotStated

/// <summary>
/// How an output is connected.
/// </summary>
type Connection =
    | BuiltIn
    | Usb
    | DisplayPort
    | Hdmi
    | Bluetooth
    | AirPlay
    | Thunderbolt
    | Pci
    | Virtual
    | Aggregate
    | OtherConnection of stated: string
    | ConnectionNotStated

/// <summary>
/// The format a program is granted on an output.
/// </summary>
type ProgramFormat =
    {
        /// The frames of a second.
        ProgramFrequency: int<Hz>
        /// The channels of a frame.
        ProgramChannels: int
        /// How a sample is written.
        ProgramSamples: SampleFormat
    }

/// <summary>
/// The time between a sample handed to the device and the sound leaving it, as the system states it.
/// </summary>
type OutputDelay =
    {
        /// The delay in frames.
        DelayFrames: int
        /// The delay in seconds, at the output's frequency.
        DelayTime: float<s>
    }

/// <summary>
/// The details of an output, as far as its system states them.
/// </summary>
type OutputDescription =
    {
        /// The device's name.
        DeviceName: string option
        /// The device's maker.
        DeviceMaker: string option
        /// The audio chip.
        Chip: AudioChip
        /// How it is connected.
        Connection: Connection
        /// The frames of a second the device runs at.
        Frequency: int<Hz> option
        /// How the hardware's own samples are written.
        HardwareSamples: SampleFormat
        /// The hardware's own channels.
        HardwareChannels: int option
        /// The format a program is granted.
        Program: ProgramFormat option
        /// The frames of the device's buffer.
        HardwareBuffer: int option
        /// The delay of the output.
        Delay: OutputDelay option
    }

/// <summary>
/// Why an output was not described or followed.
/// </summary>
type DescriptionFault =
    | NoOutputDevice
    | DescriptionRefused of refused: DeviceFault
    | NoDescriptionForThisSystem of system: string

module AudioChip =

    let private makers =
        Map [ 0x10EC, "Realtek"; 0x1013, "Cirrus Logic" ]

    let private models =
        Map
            [ (0x10EC, 0x0887), "ALC887"
              (0x10EC, 0x0892), "ALC892"
              (0x10EC, 0x1220), "ALC1220"
              (0x1013, 0x4206), "CS4206"
              (0x1013, 0x4208), "CS4208" ]

    /// <summary>
    /// The chip a codec number states: the maker's number in its upper sixteen bits and the device's in its lower.
    /// </summary>
    /// <param name="number">The number of the codec, the vendor identification of High Definition Audio.</param>
    /// <returns>The chip by name when both numbers are known, by its numbers otherwise, and not stated for a number of zero.</returns>
    /// <remarks>
    /// The numbers and names are facts of the codec tables of the Linux kernel's sound drivers, sound/pci/hda/patch_realtek.c and patch_cirrus.c (the HDA_CODEC_ENTRY rows), and of the maker numbers of the PCI identification repository (10ec Realtek, 1013 Cirrus Logic).
    /// </remarks>
    let ofCodec number =
        let maker = int (number >>> 16)
        let device = int (number &&& 0xFFFFu)

        match number, Map.tryFind maker makers, Map.tryFind (maker, device) models with
        | 0u, _, _ -> ChipNotStated
        | _, Some name, Some model -> ChipNamed(name, model)
        | _ -> ChipNumbered(maker, device)

module OutputDescription =

    /// <summary>
    /// The bits of a second the hardware's own format carries.
    /// </summary>
    /// <param name="description">The description.</param>
    /// <returns>The bits of a second, when the samples, the channels and the frequency are all stated.</returns>
    let bitRate description =
        let bits =
            match description.HardwareSamples with
            | WholeSamples bits
            | FloatingSamples bits -> Some bits
            | SampleFormatNotStated -> None

        match bits, description.HardwareChannels, description.Frequency with
        | Some bits, Some channels, Some frequency -> Some(int64 bits * int64 channels * int64 (frequency / 1<Hz>))
        | _ -> None

    /// <summary>
    /// A description that states nothing.
    /// </summary>
    /// <returns>Every field not stated.</returns>
    let unstated () =
        { DeviceName = None
          DeviceMaker = None
          Chip = ChipNotStated
          Connection = ConnectionNotStated
          Frequency = None
          HardwareSamples = SampleFormatNotStated
          HardwareChannels = None
          Program = None
          HardwareBuffer = None
          Delay = None }
