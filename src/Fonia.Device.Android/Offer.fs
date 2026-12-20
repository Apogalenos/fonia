namespace Fonia.Device.Android

open Fonia.Output

module Offer =

    /// <summary>
    /// What to ask the system for a request of the caller.
    /// </summary>
    /// <param name="request">The caller's request.</param>
    /// <returns>The three requests unchanged, so that the system's grant is the answer, and the low-latency mode.</returns>
    let ask request =
        {
            AskRate = request.AskedRate
            AskChannels = request.AskedChannels
            AskEncoding = request.AskedEncoding
            AskPerformance = LowLatency
        }

    /// <summary>
    /// What an open stream offers: exactly what it was granted.
    /// </summary>
    /// <param name="facts">What the stream reports.</param>
    /// <param name="encoding">The stream's encoding.</param>
    /// <returns>The destination.</returns>
    let destination facts encoding =
        {
            RatesOffered = OnlyRate facts.StreamRate
            NaturalRate = facts.StreamRate
            ChannelsOffered = facts.StreamChannels
            NaturalChannels = facts.StreamChannels
            EncodingsOffered = [ encoding ]
            NaturalEncoding = encoding
        }

    /// <summary>
    /// The format granted for a request at an open stream.
    /// </summary>
    /// <param name="request">The caller's request.</param>
    /// <param name="facts">What the stream reports.</param>
    /// <param name="encoding">The stream's encoding.</param>
    /// <returns>The pure grant of the stream's offer, with the channels made to be the stream's own when the pure grant would give fewer than it has.</returns>
    /// <remarks>
    /// The pure grant accepts any count of channels up to what is offered; a stream has the count it has, so a request for fewer is not met and says why.
    /// </remarks>
    let grant request facts encoding =
        let granted = Request.grant request (destination facts encoding)

        match granted.GrantedChannels = facts.StreamChannels, request.AskedChannels with
        | true, _ -> granted
        | false, ChannelsOf asked ->
            { granted with
                GrantedChannels = facts.StreamChannels
                ChannelDifference = Some(ChannelCountNotOffered asked) }
        | false, ChannelsAutomatic -> { granted with GrantedChannels = facts.StreamChannels }
