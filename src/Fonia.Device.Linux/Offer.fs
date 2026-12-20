namespace Fonia.Device.Linux

open Fonia.Output

module Offer =

    /// <summary>
    /// What a device offers, from what the server says of its default sink.
    /// </summary>
    /// <param name="sink">What the server reports of the sink.</param>
    /// <returns>One rate, the sink's; up to its channels, two when it has at least two; float32 only.</returns>
    /// <remarks>
    /// The server would take any rate and resample, and PulseAudio and PipeWire both do (docs/spikes/linux-audio-probe.md); Fonia does not use that converter (ADR-0004 rules C, E and F): the engine is made for the sink's rate and the stream is handed float32.
    /// </remarks>
    let destination sink =
        {
            RatesOffered = OnlyRate sink.SinkRate
            NaturalRate = sink.SinkRate
            ChannelsOffered = sink.SinkChannels
            NaturalChannels = min 2 sink.SinkChannels
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }

    /// <summary>
    /// What an ALSA device offers, from what it says it takes.
    /// </summary>
    /// <param name="preferred">The rate the host's render specification names, in hertz.</param>
    /// <param name="capabilities">What the device takes.</param>
    /// <returns>Rates up to its highest; up to thirty-two channels and two when it has two or more; float32 only; the natural rate is the preferred rate held between the device's lowest and its highest.</returns>
    /// <remarks>
    /// No rate is built into the backend (ADR-0004 rule A): a range device has no rate of its own, so the host's specification names the one it renders at. A plug device resamples whatever it is given and a hardware device takes only its own rates, so the rate is a request the device may answer with another; the backend refuses a stream whose rate came back different (ADR-0004 rules B and C).
    /// </remarks>
    let alsa preferred capabilities =
        let channels = max 1 (min 32 capabilities.MostChannels)

        {
            RatesOffered = RatesUpTo capabilities.HighestRate
            NaturalRate = max capabilities.LowestRate (min capabilities.HighestRate preferred)
            ChannelsOffered = channels
            NaturalChannels = min 2 channels
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }
