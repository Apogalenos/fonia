namespace Fonia.Device.Windows

open System
open System.Threading
open Fonia.Device

/// <summary>
/// The port's tap, held where the seam's wrapper reads it.
/// </summary>
type private Watched =
    {
        /// The tap that is told the bytes of every buffer handed back to the system.
        Tap: ITap
    }

module SeamTaps =

    /// <summary>
    /// Wraps the calls so that the bytes of every buffer given back are told to the port's tap, as they stood when the buffer was given back.
    /// </summary>
    /// <param name="tap">The port's tap (P13.S02): the last managed point, where the bytes handed to the system are noted.</param>
    /// <param name="deviceChannels">The channels of a frame of the system's buffer: the mix format's.</param>
    /// <param name="calls">The system's calls.</param>
    /// <returns>The calls, with the stream's take and give wrapped; everything else is the same.</returns>
    /// <remarks>
    /// The tap is told the whole of what was lent and given back: the frames written, as float32 of the mix format's channels, which are the bytes the system plays. A grant of fewer channels is spread by the backend before the give, so these are the wider bytes; they equal the granted format's when the grant has the endpoint's channels. The tap is told nothing for a buffer that was not given back. The wrapper allocates nothing in a turn; the address from a take is kept in a cell of one element between the take and the give of the same turn. The frames of a buffer are the length of what the tap is told divided by the frame's bytes.
    /// </remarks>
    let over tap deviceChannels calls =
        let watched = { Tap = tap }

        let wrap stream =
            let lent = [| 0n |]

            { stream with
                Take =
                    fun frames ->
                        let struct (code, address) = stream.Take frames
                        Volatile.Write(&lent[0], address)
                        struct (code, address)
                Give =
                    fun frames flags ->
                        match Volatile.Read(&lent[0]) with
                        | 0n -> ()
                        | address -> watched.Tap.Observe(ReadOnlySpan<byte>(address.ToPointer(), frames * deviceChannels * 4))

                        stream.Give frames flags }

        { calls with
            OpenStream = fun client signal -> calls.OpenStream client signal |> Result.map wrap }
