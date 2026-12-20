module Fonia.Place.Tests.LayoutSupport

open System
open Xunit
open Fonia.Place

/// <summary>
/// The arrangement of a layout the test expects to be made.
/// </summary>
/// <param name="made">The result of making a layout.</param>
/// <returns>The arrangement of loudspeakers.</returns>
let arrangementOf made =
    match made with
    | Ok(Loudspeakers arrangement) -> arrangement
    | Ok Headphones -> failwith "headphones, not loudspeakers"
    | Error fault -> failwith $"layout refused: %A{fault}"

/// <summary>
/// The arrangement of channels given in degrees.
/// </summary>
/// <param name="channels">The channels in the device's order.</param>
/// <returns>The arrangement.</returns>
let arrangementOfDegrees channels = arrangementOf (Layout.ofDegrees channels)

/// <summary>
/// A loudspeaker in the horizontal plane at an azimuth.
/// </summary>
/// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
/// <returns>The channel.</returns>
let speaker azimuth = LoudspeakerAt(azimuth * 1.0<degree>, 0.0<degree>)

/// <summary>
/// The shares of a direction at an azimuth and an elevation, by the platform's sine and cosine, as the oracle.
/// </summary>
/// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
/// <param name="elevation">The elevation in degrees.</param>
/// <returns>The share to the right, in front and above.</returns>
let sharesOfDegrees azimuth elevation =
    let radians degrees = degrees * Math.PI / 180.0
    let a, e = radians azimuth, radians elevation
    -(Math.Cos e * Math.Sin a), Math.Cos e * Math.Cos a, Math.Sin e

/// <summary>
/// The aspect of a unit direction given by its shares.
/// </summary>
/// <param name="right">The share to the right.</param>
/// <param name="front">The share in front.</param>
/// <param name="lift">The share above.</param>
/// <returns>Overhead or underfoot when both horizontal shares are exactly zero, else sighted.</returns>
let aspectOfShares right front lift =
    if right = 0.0 && front = 0.0 && lift > 0.0 then Overhead
    elif right = 0.0 && front = 0.0 && lift < 0.0 then Underfoot
    else Sighted { SightRight = right; SightFront = front; SightLift = lift }

/// <summary>
/// The aspect at an azimuth and an elevation, by the platform's sine and cosine.
/// </summary>
/// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
/// <param name="elevation">The elevation in degrees.</param>
/// <returns>The aspect.</returns>
let aspectOfDegrees azimuth elevation =
    let right, front, lift = sharesOfDegrees azimuth elevation
    aspectOfShares right front lift

/// <summary>
/// The aspect of the direction a loudspeaker channel stands in.
/// </summary>
/// <param name="channel">The channel.</param>
/// <returns>The aspect of the loudspeaker's bearing, or none for a channel that is not a loudspeaker.</returns>
let aspectOfChannel channel =
    match channel with
    | Loudspeaker(Bearing.Shares(right, front, lift)) -> Some(aspectOfShares right front lift)
    | LowFrequency
    | NoStatedPlace -> None

/// <summary>
/// Fails the test when two gains differ by more than a bound.
/// </summary>
/// <param name="what">What was compared, for the message.</param>
/// <param name="bound">The largest difference allowed.</param>
/// <param name="expected">The expected gain by hand.</param>
/// <param name="actual">The gain the code produced.</param>
let close what bound expected actual =
    let difference = abs (float (actual + 0.0f) - expected)

    if not (difference <= bound) then
        Assert.Fail $"{what}: {actual} differs from {expected} by {difference}, above the bound {bound}"

/// <summary>
/// The channels of a random layout of loudspeakers in the horizontal plane, with low-frequency and unplaced channels among them.
/// </summary>
/// <param name="next">The seeded generator's next integer from a lowest value up to below a highest.</param>
/// <returns>The channels in a random order, each loudspeaker five degrees or more from the others.</returns>
let randomChannels next =
    let count = next 2 13
    let arc = next 60 361
    let start = next 0 360
    let steps = max count (arc / 5)
    let places = [ 0 .. steps - 1 ] |> List.sortBy (fun _ -> next 0 Int32.MaxValue) |> List.truncate count
    let loudspeakers = places |> List.map (fun place -> speaker (float (start + place * 5)))
    let extras = List.init (next 0 3) (fun _ -> LowFrequencyChannel) @ List.init (next 0 3) (fun _ -> PlaceNotStated)
    loudspeakers @ extras |> List.sortBy (fun _ -> next 0 Int32.MaxValue)

/// <summary>
/// The azimuths of the loudspeakers of channels given in degrees, in channel order.
/// </summary>
/// <param name="channels">The channels.</param>
/// <returns>The azimuth in degrees of each loudspeaker, in turns of a full circle taken from zero to 360.</returns>
let azimuthsOf channels =
    channels
    |> List.choose (fun channel ->
        match channel with
        | LoudspeakerAt(azimuth, _) -> Some(((azimuth / 1.0<degree>) % 360.0 + 360.0) % 360.0)
        | LowFrequencyChannel
        | PlaceNotStated -> None)

/// <summary>
/// The greatest rate at which the gains of the pair bases and gaps of loudspeakers at some azimuths change with the angle.
/// </summary>
/// <param name="azimuths">The azimuths in degrees of the loudspeakers, from zero to 360.</param>
/// <returns>The greatest change of the gain vector's angle for a unit change of the source's angle, per radian.</returns>
/// <remarks>
/// For a pair of loudspeakers an angle theta apart (less than half a turn), the unscaled gains are sin(theta - phi) and
/// sin(phi) over sin(theta) at an angle phi from the first; the normalised gains are (cos psi, sin psi) with
/// tan psi = sin(phi) / sin(theta - phi), and d psi / d phi = sin(theta) / (sin(theta - phi)^2 + sin(phi)^2), whose greatest
/// value over the pair is cot(theta / 2) up to a quarter turn and 1 / sin(theta) beyond. A gap of an angle Theta of half a
/// turn or more gives psi = (pi / 2) phi / Theta, at most one half. A single loudspeaker never changes.
/// </remarks>
let steepest azimuths =
    let sorted = azimuths |> List.sort
    let following = (List.tail sorted) @ [ List.head sorted + 360.0 ]

    List.zip sorted following
    |> List.map (fun (first, second) ->
        let theta = (second - first) * Math.PI / 180.0

        if theta >= Math.PI then 0.5
        elif theta <= Math.PI / 2.0 then 1.0 / Math.Tan(theta / 2.0)
        else 1.0 / Math.Sin theta)
    |> List.max
