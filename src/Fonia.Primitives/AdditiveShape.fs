namespace Fonia.Primitives

/// <summary>
/// The shape of an additive oscillator: the note's saw, pulse or triangle as a sum of partials.
/// </summary>
/// <remarks>
/// The pulse's duty is the phase at which the pulse falls, as steps of a turn divided by two to the power thirty-two;
/// a duty of nothing steps is no duty and is refused by compile, as a band-limited pulse's is.
/// </remarks>
[<RequireQualifiedAccess>]
type AdditiveShape =
    | AdditiveSaw
    | AdditivePulse of dutySteps: uint32
    | AdditiveTriangle
