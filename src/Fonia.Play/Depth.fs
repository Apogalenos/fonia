namespace Fonia

open Fonia.Output
open Fonia.Device

module Depth =

    /// <summary>
    /// The request of a device that is handed sound ahead of time.
    /// </summary>
    /// <param name="seconds">The seconds of sound handed over ahead.</param>
    /// <returns>The request: the device's own rate, channels and encoding, and the seconds.</returns>
    let request seconds =
        { Request.automatic 7UL with AskedAhead = AheadOf seconds }

    /// <summary>
    /// The frames of the ring for a device.
    /// </summary>
    /// <param name="seconds">The seconds of sound to be handed over ahead.</param>
    /// <param name="frames">The frames of the ring on a device that takes them.</param>
    /// <param name="rate">The device's rate in hertz.</param>
    /// <param name="holds">What the device says it holds, which tells whether it takes sound ahead.</param>
    /// <returns>The ring, and on a device that takes no sound ahead the length to be handed over as well, so that as much sound is ready on every system.</returns>
    let ring seconds frames rate holds =
        match holds with
        | PlaysAhead _ -> frames
        | PlaysAsAsked -> frames + int (AheadRequest.seconds 0.0 (AheadOf seconds) * float rate)
