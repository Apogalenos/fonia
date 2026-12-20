namespace Fonia.Device.Android

open Fonia.Device
open Fonia.Output

/// <summary>
/// Which of the two ways to the system's audio a stream was opened by.
/// </summary>
type Route =
    | AaudioRoute
    | TrackRoute

/// <summary>
/// A stream opened by the first route that could open it.
/// </summary>
[<NoEquality; NoComparison>]
type Chosen =
    {
        /// The route.
        Route: Route
        /// The opened stream.
        Stream: Opened
    }

/// <summary>
/// Why neither route could open a stream: the fault of each.
/// </summary>
type Unplayable =
    {
        /// Why AAudio could not.
        AaudioFault: OpenFault
        /// Why the fallback could not.
        TrackFault: OpenFault
    }

module Selection =

    /// <summary>
    /// Opens a stream by AAudio, and by the fallback when AAudio cannot.
    /// </summary>
    /// <param name="aaudio">Opens a stream by AAudio.</param>
    /// <param name="track">Opens a stream by the fallback.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The stream and the route, or the fault of each route.</returns>
    /// <remarks>
    /// Any fault of AAudio sends the request to the fallback: an absent library (below API 26, or one that does not load), a refusal of the system, a format the library cannot carry. The fallback is not asked when AAudio opened.
    /// </remarks>
    let openWith aaudio track request =
        match aaudio request with
        | Ok stream -> Ok { Route = AaudioRoute; Stream = stream }
        | Error aaudioFault ->
            match track request with
            | Ok stream -> Ok { Route = TrackRoute; Stream = stream }
            | Error trackFault -> Error { AaudioFault = aaudioFault; TrackFault = trackFault }

    /// <summary>
    /// The fault of the port that a request neither route could open comes to.
    /// </summary>
    /// <param name="offered">What the caller takes the system to offer, as `AaudioDevice.faultOfOpening` takes it.</param>
    /// <param name="request">What the caller asked for.</param>
    /// <param name="unplayable">Why each route could not open the stream.</param>
    /// <returns>One SystemAbsent naming both, once when it is the same name, when both routes are absent; otherwise the fault of the first route that was present and refused, AAudio before the fallback.</returns>
    let faultOf offered request unplayable =
        let aaudio = AaudioDevice.faultOfOpening offered request unplayable.AaudioFault
        let track = AaudioDevice.faultOfOpening offered request unplayable.TrackFault

        match aaudio with
        | SystemAbsent first ->
            match track with
            | SystemAbsent second when second = first -> SystemAbsent first
            | SystemAbsent second -> SystemAbsent $"{first}; {second}"
            | present -> present
        | refused -> refused
