namespace Fonia

module Ease =

    let linear = Fonia.Flow.Ease.linear
    let smooth = Fonia.Flow.Ease.smooth
    let quadraticIn = Fonia.Flow.Ease.quadraticIn
    let quadraticOut = Fonia.Flow.Ease.quadraticOut
    let quadraticInOut = Fonia.Flow.Ease.quadraticInOut
    let cubicIn = Fonia.Flow.Ease.cubicIn
    let cubicOut = Fonia.Flow.Ease.cubicOut
    let cubicInOut = Fonia.Flow.Ease.cubicInOut
    let quinticIn = Fonia.Flow.Ease.quinticIn
    let quinticOut = Fonia.Flow.Ease.quinticOut
    let quinticInOut = Fonia.Flow.Ease.quinticInOut
    let exponentialIn = Fonia.Flow.Ease.exponentialIn
    let exponentialOut = Fonia.Flow.Ease.exponentialOut
    let exponentialInOut = Fonia.Flow.Ease.exponentialInOut
    let sinusoidalIn = Fonia.Flow.Ease.sinusoidalIn
    let sinusoidalOut = Fonia.Flow.Ease.sinusoidalOut
    let sinusoidalInOut = Fonia.Flow.Ease.sinusoidalInOut

    /// <summary>
    /// The ease of a number of steps.
    /// </summary>
    /// <param name="count">The number of steps.</param>
    /// <returns>The ease, or why the count is refused.</returns>
    /// <example>
    /// <code>
    /// let shape = Ease.steps 4
    /// </code>
    /// </example>
    let steps count = Fonia.Flow.Ease.steps count
