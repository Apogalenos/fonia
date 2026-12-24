namespace Fonia.Device.CoreAudio

open System
open System.Threading
open Fonia.Device

/// <summary>
/// What a spread is made of: the device behind it, the level and what is told of the frames the source gives.
/// </summary>
type private Spreading =
    {
        /// The device's port, of however many channels it was granted.
        Behind: IDevice
        /// The factor each sample is multiplied by.
        Level: float32
        /// Told, at the end of each block, the frames the source gave in it.
        Note: int -> unit
    }

module Spread =

    let private scratchFrames = 8192

    /// <summary>
    /// Makes a port that takes one channel and plays it on every channel of the device behind it, scaled by a level, and tells what the source gave.
    /// </summary>
    /// <param name="spreading">The device behind, the level and what is told of the frames given.</param>
    /// <returns>The port with a grant of one channel: the source's frames are copied to each channel of the device's frame, and what the source did not give is silence.</returns>
    /// <remarks>
    /// The engine renders one channel and nothing here spreads it (the player refuses an engine of one channel on a device of two): the copy is stated here, once, as the rule of the output format states one channel copied to two. The source is asked in chunks of at most 8 192 frames into a buffer made with the device, so a block of any size is served and the callback allocates nothing; a chunk that comes back short ends the block, and the rest of the block is silence.
    /// </remarks>
    let private spreadOnto spreading =
        let channels = spreading.Behind.Granted.GrantedChannels
        let level = spreading.Level
        let scratch = Array.zeroCreate<float32> scratchFrames

        { new IDevice with
            /// <summary>What the inner device offers, as one channel.</summary>
            member _.Offered =
                { spreading.Behind.Offered with
                    ChannelsOffered = 1
                    NaturalChannels = 1 }

            /// <summary>The inner device's grant, with one channel.</summary>
            member _.Granted = { spreading.Behind.Granted with GrantedChannels = 1 }

            /// <summary>The inner device's state.</summary>
            /// <returns>The state.</returns>
            member _.State() = spreading.Behind.State()

            /// <summary>Starts the inner device with a source that spreads the one channel.</summary>
            /// <param name="source">Where the frames of one channel come from.</param>
            /// <returns>The inner device's answer.</returns>
            member _.Start source =
                spreading.Behind.Start
                    { new IFrameSource with
                        /// <summary>Fills the block in chunks, copying each frame to every channel.</summary>
                        /// <param name="target">The block lent, of the device's channels.</param>
                        /// <returns>The frames the source gave, which is every frame of the block it could fill.</returns>
                        member _.Fill target =
                            let frames = target.Length / channels
                            let mutable given = 0
                            let mutable filling = true

                            for written in 0 .. scratchFrames .. frames - 1 do
                                match filling with
                                | false -> ()
                                | true ->
                                    let wanted = min scratchFrames (frames - written)
                                    let got = max 0 (min wanted (source.Fill(Span<float32>(scratch, 0, wanted))))

                                    for index in 0 .. got - 1 do
                                        let sample = scratch[index] * level

                                        for channel in 0 .. channels - 1 do
                                            target[(written + index) * channels + channel] <- sample

                                    given <- given + got
                                    filling <- got = wanted

                            target.Slice(given * channels).Clear()
                            spreading.Note given
                            given }

            /// <summary>Stops the inner device.</summary>
            /// <returns>The inner device's answer.</returns>
            member _.Stop() = spreading.Behind.Stop()

            /// <summary>The inner device's events.</summary>
            /// <returns>The events.</returns>
            member _.TakeEvents() = spreading.Behind.TakeEvents()

            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = spreading.Behind.Ahead()
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency frames = spreading.Behind.Urgency frames
            /// <summary>The inner device's latency.</summary>
            /// <returns>The answer.</returns>
            member _.Latency() = spreading.Behind.Latency() }

    /// <summary>
    /// Makes an opened device that takes one channel and plays it on every channel of the device, scaled by a level.
    /// </summary>
    /// <param name="level">The factor each sample is multiplied by; one leaves every sample as it is, bit for bit.</param>
    /// <param name="opened">The opened device, of however many channels it was granted.</param>
    /// <returns>The same device, whose grant says one channel; its counts are the unit's own.</returns>
    let oneChannel level opened =
        { opened with Port = spreadOnto { Behind = opened.Port; Level = level; Note = ignore } }

    /// <summary>
    /// Makes a port that takes one channel and plays it on every channel of a device that keeps no count of its own, and counts the frames the source gave.
    /// </summary>
    /// <param name="level">The factor each sample is multiplied by; one leaves every sample as it is, bit for bit.</param>
    /// <param name="port">The device's port, of however many channels it was granted.</param>
    /// <returns>The port with a grant of one channel, and a function that reads the frames the source has given so far.</returns>
    /// <remarks>
    /// The count is one cell written by the thread that fills the device's blocks and read by any thread; the frames are the source's, so silence that pads a short block is not counted.
    /// </remarks>
    let oneChannelCounted level port =
        let given = ref 0L

        let note frames =
            Volatile.Write(&given.contents, Volatile.Read(&given.contents) + int64 frames)

        spreadOnto { Behind = port; Level = level; Note = note }, (fun () -> Volatile.Read(&given.contents))
