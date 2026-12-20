namespace Fonia

open System
open Fonia.Place

module Position =

    /// <summary>
    /// One axis of a control's position, measured from the centre of its window.
    /// </summary>
    /// <param name="windowStart">The window's left or top edge.</param>
    /// <param name="windowSize">The window's width or height.</param>
    /// <param name="boundsStart">The control's left or top edge.</param>
    /// <param name="boundsSize">The control's width or height.</param>
    /// <returns>The offset of the control's centre from the window's centre, held between minus one and plus one, or zero when either cannot be measured.</returns>
    let private axis windowStart windowSize boundsStart boundsSize =
        let half = windowSize / 2.0
        let windowCentre = windowStart + half
        let controlCentre = boundsStart + boundsSize / 2.0

        match half > 0.0 && Double.IsFinite half && Double.IsFinite windowCentre && Double.IsFinite controlCentre with
        | true ->
            let offset = (controlCentre - windowCentre) / half
            max -1.0 (min 1.0 offset) + 0.0
        | false -> 0.0

    /// <summary>
    /// Where a control's sound is across a virtual screen, at no height.
    /// </summary>
    /// <param name="reach">The distance and size of the virtual screen.</param>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener.</returns>
    let private acrossOn reach control =
        let across =
            axis control.Window.Left control.Window.Width control.Bounds.Left control.Bounds.Width

        Point.saturated (across * reach.HalfWidth) 0.0 (-reach.Distance)

    /// <summary>
    /// Where a control's sound is across and up a virtual screen.
    /// </summary>
    /// <param name="reach">The distance and size of the virtual screen.</param>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener.</returns>
    let private acrossAndUpOn reach control =
        let across =
            axis control.Window.Left control.Window.Width control.Bounds.Left control.Bounds.Width

        let up =
            -(axis control.Window.Top control.Window.Height control.Bounds.Top control.Bounds.Height)

        Point.saturated (across * reach.HalfWidth) (up * reach.HalfHeight) (-reach.Distance)

    /// <summary>
    /// Where the sound of a control is, left and right only, on the standard virtual screen.
    /// </summary>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener: to the right in proportion to how far right of the window's centre the control's centre is.</returns>
    let across control =
        acrossOn Reach.standard control

    /// <summary>
    /// Where the sound of a control is, left and right and up and down, on the standard virtual screen.
    /// </summary>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener.</returns>
    let acrossAndUp control =
        acrossAndUpOn Reach.standard control

    /// <summary>
    /// Where the sound of a control is, left and right only, on a virtual screen of the stated reach.
    /// </summary>
    /// <param name="reach">The distance and size of the virtual screen.</param>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener.</returns>
    let acrossBy reach control =
        acrossOn reach control

    /// <summary>
    /// Where the sound of a control is, left and right and up and down, on a virtual screen of the stated reach.
    /// </summary>
    /// <param name="reach">The distance and size of the virtual screen.</param>
    /// <param name="control">The control and its window.</param>
    /// <returns>The point in front of the listener.</returns>
    let acrossAndUpBy reach control =
        acrossAndUpOn reach control
