namespace Fonia.Device.Linux

open Fonia.Output

/// <summary>
/// How much the server is asked to buffer.
/// </summary>
type Buffering =
    | ServerDefault
    | TargetMilliseconds of milliseconds: int

module Buffering =

    /// <summary>
    /// How much a request asks to buffer.
    /// </summary>
    /// <param name="asked">The sound to be held ahead.</param>
    /// <returns>The server's or the device's own when the request leaves it to the device, and otherwise the length asked, in milliseconds.</returns>
    let ofRequest asked =
        match asked with
        | AheadAutomatic -> ServerDefault
        | AheadOf _ -> TargetMilliseconds(int (ceil (1000.0 * AheadRequest.seconds 0.0 asked)))

    /// <summary>
    /// The buffer attributes to ask for a stream.
    /// </summary>
    /// <param name="rate">The stream's rate in hertz.</param>
    /// <param name="channels">The stream's channels.</param>
    /// <param name="buffering">How much to buffer.</param>
    /// <returns>Nothing asked for the server's default, and for a target that is not positive; otherwise a target length of that many milliseconds, rounded up to a whole frame, and a smallest request of a quarter of it in frames, never less than one, each in bytes of float32 samples.</returns>
    let ask rate channels buffering =
        match buffering with
        | TargetMilliseconds milliseconds when milliseconds > 0 ->
            let frames = int ((int64 rate * int64 milliseconds + 999L) / 1000L)
            let frameBytes = channels * 4

            {
                TargetBytes = Some(frames * frameBytes)
                MinRequestBytes = Some(max 1 (frames / 4) * frameBytes)
            }
        | ServerDefault
        | TargetMilliseconds _ ->
            {
                TargetBytes = None
                MinRequestBytes = None
            }

    /// <summary>
    /// The sizes of the period and the buffer to ask an ALSA device, in frames.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="buffering">How much to buffer.</param>
    /// <returns>The period and the buffer asked: nothing for the device's own, and for a target that is not positive; otherwise a buffer of that many milliseconds rounded up to a whole frame and a period of a quarter of it, never less than one frame.</returns>
    let frames rate buffering =
        match buffering with
        | TargetMilliseconds milliseconds when milliseconds > 0 ->
            let buffer = int ((int64 rate * int64 milliseconds + 999L) / 1000L)
            Some(max 1 (buffer / 4)), Some buffer
        | ServerDefault
        | TargetMilliseconds _ -> None, None
