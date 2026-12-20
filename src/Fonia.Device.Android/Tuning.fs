namespace Fonia.Device.Android

module Tuning =

    let blocksBetweenLooks = 16

    /// <summary>
    /// The buffer size after a look at the underrun count: one more burst when the count has grown, never past what the stream's capacity holds in whole bursts, never less than it was.
    /// </summary>
    /// <param name="facts">What the stream reports: the burst and the capacity.</param>
    /// <param name="size">The buffer size now, in frames.</param>
    /// <param name="before">The underrun count at the last look.</param>
    /// <param name="now">The underrun count now.</param>
    /// <returns>The size to ask for, in frames; equal to the size when nothing is to change.</returns>
    /// <remarks>
    /// A policy as data: a function of the numbers the system reports, so every case is a line of a test. A stream that reports no burst (zero) is left alone.
    /// </remarks>
    let next facts size before now =
        match facts.FramesPerBurst < 1 with
        | true -> size
        | false ->
            match now - before > 0 with
            | false -> size
            | true ->
                let wholeBursts = facts.BufferCapacity / facts.FramesPerBurst * facts.FramesPerBurst
                let grown = (size / facts.FramesPerBurst + 1) * facts.FramesPerBurst
                max size (min wholeBursts grown)
