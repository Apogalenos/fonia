namespace Fonia.Analysis

module Window =

    /// <summary>
    /// The periodic Hann window, w[n] = 0.5 - 0.5 cos(2 pi n / N) for n from 0 to N - 1.
    /// </summary>
    /// <param name="size">The number of points N.</param>
    /// <returns>The N weights.</returns>
    let hann size =
        let points = PointCount.value size
        Array.init points (fun index -> 0.5 - 0.5 * System.Math.Cos(2.0 * System.Math.PI * float index / float points))
