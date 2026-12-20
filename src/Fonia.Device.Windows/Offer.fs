namespace Fonia.Device.Windows

open Fonia.Output
open Fonia.Device

/// <summary>
/// Why a mix format cannot be played on.
/// </summary>
type MixRefusal =
    | NoChannels
    | NoRate
    | SamplesNotFloat32 of samples: SampleKind * containerBits: int * validBits: int
    | MaskDisagrees of mask: uint32 * channels: int
    | NoPeriod of period: int64

/// <summary>
/// What happened to a device of the backend, as the backend accounts for it: the changes of the endpoint and the failures.
/// </summary>
type SystemEvent =
    | DefaultEndpointChanged of now: string
    | MixFormatChanged of now: MixFormat
    | EndpointUnreadable of failure: Failure
    | Invalidated of failure: Failure
    | CallFailed of failure: Failure
    | StartRefused of failure: Failure
    | StopRefused of failure: Failure
    | EventNeverFired of waits: int
    | WaitFailed of code: int
    | PaddingBeyondBuffer of padding: int * buffer: int
    | NotPrioritised of win32: int
    | LoopStillInside
    | LoopFaulted of exceptionType: string * message: string

module Offer =

    /// <summary>
    /// Whether a mix format is one the backend can hand float32 frames to.
    /// </summary>
    /// <param name="reading">What the endpoint reports.</param>
    /// <returns>Unit, or why the format is refused.</returns>
    /// <remarks>
    /// Handled: IEEE float of 32 bits in a 32-bit container, whatever the channel count and rate, with a mask that is zero or names as many speakers as there are channels. Everything else is a typed refusal: integer formats (16, 24 and 32 bits, which `Frames.pack` could serve and which the shared-mode engine does not use as its mix format on any Windows this plan recalls), 64-bit float, and formats of a tag nobody here names. Nothing is converted by the system (no AUTOCONVERTPCM): ADR-0004 rules C and F.
    /// </remarks>
    let check reading =
        let mix = reading.Mix
        let speakers = System.Numerics.BitOperations.PopCount mix.ChannelMask

        match mix.Channels, mix.Rate with
        | 0, _ -> Error NoChannels
        | _, 0 -> Error NoRate
        | _ ->
            match mix.Samples, mix.ContainerBits, mix.ValidBits with
            | IeeeFloat, 32, 32 when mix.ChannelMask <> 0u && speakers <> mix.Channels -> Error(MaskDisagrees(mix.ChannelMask, mix.Channels))
            | IeeeFloat, 32, 32 when reading.DefaultPeriod < 1L -> Error(NoPeriod reading.DefaultPeriod)
            | IeeeFloat, 32, 32 -> Ok()
            | samples, container, valid -> Error(SamplesNotFloat32(samples, container, valid))

    /// <summary>
    /// What a device offers, from what the system reports of it.
    /// </summary>
    /// <param name="reading">What the system reports, which `check` has passed.</param>
    /// <returns>One rate, the mix format's; up to its channels, and its channels when none is asked; float32 only.</returns>
    /// <remarks>
    /// The shared-mode engine takes the mix format and no other without a converter of the system's, which Fonia does not use (ADR-0004 rules C, E and F), so the engine is made for the mix format's rate and channels. A request for fewer channels is granted, and opening refuses it with the grant.
    /// </remarks>
    let destination reading =
        {
            RatesOffered = OnlyRate reading.Mix.Rate
            NaturalRate = reading.Mix.Rate
            ChannelsOffered = reading.Mix.Channels
            NaturalChannels = reading.Mix.Channels
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }

    /// <summary>
    /// The frames of a period given in units of a hundred nanoseconds, rounded up.
    /// </summary>
    /// <param name="rate">The frames a second.</param>
    /// <param name="period">The period in units of a hundred nanoseconds.</param>
    /// <returns>The frames.</returns>
    let periodFrames rate period =
        int ((int64 rate * period + 9_999_999L) / 10_000_000L)

    /// <summary>
    /// What a later reading of the default render endpoint means to a device opened on an earlier one.
    /// </summary>
    /// <param name="opened">What the device was opened on.</param>
    /// <param name="now">What the system reports now.</param>
    /// <returns>The event, or nothing when it is the same endpoint with the same mix format.</returns>
    let change opened now =
        match now with
        | Error failure -> Some(EndpointUnreadable failure)
        | Ok reading when reading.EndpointId <> opened.EndpointId -> Some(DefaultEndpointChanged reading.EndpointId)
        | Ok reading when reading.Mix <> opened.Mix -> Some(MixFormatChanged reading.Mix)
        | Ok _ -> None

    /// <summary>
    /// What the port's host is told of an event of the backend.
    /// </summary>
    /// <param name="reading">What the endpoint reported when the device was opened.</param>
    /// <param name="event">The event.</param>
    /// <returns>The port's event, or nothing for an event that is the backend's own account of a failure and has no place in the port.</returns>
    /// <remarks>
    /// Another default endpoint is DefaultOutputChanged; another mix format is FormatChanged with the destination that format offers; an endpoint that cannot be read and a device the system invalidated are DeviceRemoved; a source that threw is CallbackFaulted. A refused start or stop, a failed call of a turn, an event that never fired, a failed wait, a padding beyond the buffer, a refused priority and a loop still inside are told to the tools by the account: the port gives the host their effect in its state and its faults.
    /// </remarks>
    let portEvent reading event =
        match event with
        | DefaultEndpointChanged _ -> Some Fonia.Device.DeviceEvent.DefaultOutputChanged
        | MixFormatChanged now -> Some(Fonia.Device.DeviceEvent.FormatChanged(destination { reading with Mix = now }))
        | EndpointUnreadable _
        | Invalidated _ -> Some Fonia.Device.DeviceEvent.DeviceRemoved
        | LoopFaulted(exceptionType, message) -> Some(Fonia.Device.DeviceEvent.CallbackFaulted(exceptionType, message))
        | CallFailed _
        | StartRefused _
        | StopRefused _
        | EventNeverFired _
        | WaitFailed _
        | PaddingBeyondBuffer _
        | NotPrioritised _
        | LoopStillInside -> None
