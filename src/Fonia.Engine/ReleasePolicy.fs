namespace Fonia.Engine

open Fonia.Primitives

/// <summary>
/// Why a release policy is refused.
/// </summary>
type ReleaseRefused =
    | DurationBelowOne of duration: int64<sample>
    | DurationNotConverted of fault: TimeFault

/// <summary>
/// How an instance leaves when it is released: the one way now is a fade to nothing over a duration, after which it is removed.
/// </summary>
/// <remarks>Made only by ReleasePolicy.fadeOut, so the duration is at least one sample. A release shaped by the patch is a later case.</remarks>
type ReleasePolicy = private FadeOut of duration: int64<sample>

module ReleasePolicy =

    /// <summary>
    /// Makes the policy of a fade to nothing.
    /// </summary>
    /// <param name="duration">The samples the fade lasts, at least one.</param>
    /// <returns>The policy, or why it is refused.</returns>
    let fadeOut duration =
        match duration < 1L<sample> with
        | true -> Error(DurationBelowOne duration)
        | false -> Ok(FadeOut duration)

    /// <summary>
    /// Makes the policy of a fade to nothing over a duration written in seconds.
    /// </summary>
    /// <param name="rate">The sample rate the seconds are converted at.</param>
    /// <param name="seconds">The seconds the fade lasts; they become a whole number of samples by R5 and that number is at least one.</param>
    /// <returns>The policy, or why it is refused: a duration that is negative, not a number or too long, or one that rounds below one sample.</returns>
    let fadeOutSeconds rate seconds =
        Duration.samples rate seconds
        |> Result.mapError DurationNotConverted
        |> Result.bind fadeOut

    /// <summary>
    /// The samples a policy's fade lasts.
    /// </summary>
    /// <param name="policy">The policy.</param>
    /// <returns>The duration, at least one.</returns>
    let duration policy =
        match policy with
        | FadeOut samples -> samples

    /// <summary>
    /// The sample at which an instance released at a sample is removed.
    /// </summary>
    /// <param name="policy">The policy.</param>
    /// <param name="releasedAt">The sample the release took effect at.</param>
    /// <returns>The release sample plus the duration, held at the last sample that exists.</returns>
    let removalSample policy releasedAt =
        let last = System.Int64.MaxValue * 1L<sample>
        let samples = duration policy

        match samples > last - releasedAt with
        | true -> last
        | false -> releasedAt + samples
