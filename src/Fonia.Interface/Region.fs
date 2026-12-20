namespace Fonia

/// <summary>
/// A rectangle of plain numbers, in whatever unit the toolkit uses, from the top left corner of its parent downwards and to the right.
/// </summary>
type Region =
    {
        /// The distance of the left edge from the left edge of the origin.
        Left: float
        /// The distance of the top edge from the top edge of the origin.
        Top: float
        /// The width.
        Width: float
        /// The height.
        Height: float
    }

/// <summary>
/// A control and the window (or screen) it is in, both in the same unit and from the same origin.
/// </summary>
type Control =
    {
        /// The window or screen.
        Window: Region
        /// The control's bounds inside it.
        Bounds: Region
    }

/// <summary>
/// How far the sound of a control is from the listener and how wide the virtual screen it lies on is, in metres.
/// </summary>
type Reach =
    {
        /// How far in front of the listener the virtual screen is.
        Distance: float
        /// The distance from the centre of the screen to its left and right edges.
        HalfWidth: float
        /// The distance from the centre of the screen to its top and bottom edges.
        HalfHeight: float
    }

module Region =

    /// <summary>
    /// A rectangle at the origin of a size.
    /// </summary>
    /// <param name="width">The width.</param>
    /// <param name="height">The height.</param>
    /// <returns>The region with its left and top edges at zero.</returns>
    /// <example>
    /// <code>
    /// let window = Region.ofSize 800.0 600.0
    /// </code>
    /// </example>
    let ofSize width height =
        { Left = 0.0
          Top = 0.0
          Width = width
          Height = height }

module Reach =

    let standard =
        { Distance = 1.0
          HalfWidth = 0.5
          HalfHeight = 0.3 }
