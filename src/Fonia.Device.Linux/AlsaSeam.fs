namespace Fonia.Device.Linux

open Fonia.Device

/// <summary>
/// The calls the ALSA backend makes of the library, named for the failure that reports them.
/// </summary>
type AlsaCall =
    | ProbeDevice
    | OpenPcm
    | SetParameters
    | DropPcm
    | ClosePcm

/// <summary>
/// What a call of the library came to when it did not succeed.
/// </summary>
type AlsaOutcome =
    | AlsaLibraryAbsent of name: string
    | AlsaReturned of status: AlsaStatus

/// <summary>
/// A failed call of ALSA and what it came to.
/// </summary>
type AlsaFailure =
    {
        /// The call that failed.
        FailedAlsaCall: AlsaCall
        /// What it came to.
        AlsaOutcome: AlsaOutcome
    }

/// <summary>
/// What a device says it takes, before anything is set on it.
/// </summary>
type Capabilities =
    {
        /// The lowest rate in hertz.
        LowestRate: int
        /// The highest rate in hertz.
        HighestRate: int
        /// The most channels.
        MostChannels: int
    }

/// <summary>
/// What a device is asked for: float32 interleaved samples, a rate, the channels, and the sizes of its period and buffer in frames when the caller cares.
/// </summary>
type AlsaAsk =
    {
        /// The rate in hertz.
        PcmRate: int
        /// The channels.
        PcmChannels: int
        /// The frames of a period, or nothing for the device's own.
        PeriodAsked: int option
        /// The frames of the buffer, or nothing for the device's own.
        BufferAsked: int option
    }

/// <summary>
/// A device the library opened, with what it granted.
/// </summary>
type OpenedPcm =
    {
        /// The device's handle.
        Pcm: nativeint
        /// The rate the device gave.
        PcmRateGiven: int
        /// The channels the device gave.
        PcmChannelsGiven: int
        /// The frames of a period it gave.
        PeriodGiven: int
        /// The frames of the buffer it gave.
        BufferGiven: int
    }

/// <summary>
/// What happened to an ALSA device, or what a call of it could not do.
/// </summary>
type AlsaEvent =
    | PcmRecovered of status: AlsaStatus
    | PcmLost of status: AlsaStatus
    | PcmStartRefused of failure: AlsaFailure
    | PcmStopRefused of failure: AlsaFailure

/// <summary>
/// ALSA's calls as a record of functions: the seam at which the library, or a fake, is put.
/// </summary>
/// <remarks>
/// The real record is made by `AlsaSystem.calls` over `DllImport`. The two calls of the write loop return numbers, not results, because the loop makes them for every period and a result would be an allocation: a write answers the frames it took or a negative `errno`, a recovery answers zero or a negative `errno`.
/// </remarks>
[<NoEquality; NoComparison>]
type AlsaCalls =
    {
        /// Opens a device by name for playback, reads what it takes and closes it.
        Probe: string -> Result<Capabilities, AlsaFailure>
        /// Opens a device by name for playback in blocking mode, sets float32 interleaved at the rate and channels asked, the sizes of the period and buffer when asked, and prepares it.
        Open: string -> AlsaAsk -> Result<OpenedPcm, AlsaFailure>
        /// Writes frames from an address; answers the frames written or a negative `errno`.
        Write: nativeint -> nativeint -> int -> int
        /// Recovers a device after the `errno` a write answered; answers zero or a negative `errno`.
        Recover: nativeint -> int -> int
        /// The frames between the last one written and the one the speaker is playing; answers the frames or a negative `errno`.
        Delay: nativeint -> int
        /// Drops what the device holds.
        Drop: nativeint -> Result<unit, AlsaFailure>
        /// Closes the device.
        Close: nativeint -> Result<unit, AlsaFailure>
        /// The means to run the calling thread ahead of ordinary ones.
        Urgency: Urgency
    }
