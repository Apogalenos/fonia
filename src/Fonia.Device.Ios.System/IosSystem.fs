namespace Fonia.Device.Ios.System

open Fonia.Device.Ios

module IosSystem =

    /// <summary>
    /// The system's calls on an iOS device or in its simulator: the session through the managed bindings of AVFoundation and the output unit through AudioToolbox.
    /// </summary>
    /// <returns>The record of calls; each call of `observe` and `unobserve` shares the tokens made for this record.</returns>
    let real () =
        let observe, unobserve = SessionSystem.observation ()
        UnitSystem.over SessionSystem.activate SessionSystem.deactivate SessionSystem.readSession observe unobserve

    let description = SessionSystem.description

    /// <summary>
    /// Opens the output of this iOS device or simulator.
    /// </summary>
    /// <param name="category">The category the session is put in.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not.</returns>
    let openDefault category request = IosDevice.openWith (real ()) category request
