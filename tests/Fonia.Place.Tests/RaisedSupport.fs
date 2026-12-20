module Fonia.Place.Tests.RaisedSupport

open System
open System.IO
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// What the independent hull says of a layout.
/// </summary>
type Expected =
    | RefusedAs of string
    | MadeWith of (int * int * int) list * int list

/// <summary>
/// A channel of a stored layout from its token: azimuth and elevation in degrees after a colon, L for a low-frequency channel, U for one with no stated place.
/// </summary>
/// <param name="token">The token.</param>
/// <returns>The channel in degrees.</returns>
let private channelOfToken token =
    match token with
    | "L" -> LowFrequencyChannel
    | "U" -> PlaceNotStated
    | angles ->
        let parts = angles.Split(":")
        LoudspeakerAt(storedNumber parts[0] * 1.0<degree>, storedNumber parts[1] * 1.0<degree>)

/// <summary>
/// The stored layouts of the independent hull: name, channels in degrees and what the oracle says.
/// </summary>
/// <returns>One entry for each line of tests/vectors/hashes/place-raised-layouts.txt.</returns>
let storedLayouts () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "place-raised-layouts.txt"))
    |> Array.map (fun line ->
        let fields = line.Split(" | ")
        let channels = fields[1].Split ' ' |> Array.map channelOfToken |> Array.toList

        let expected =
            if fields[2].StartsWith "refused" then
                RefusedAs(fields[2].Split ' ' |> Array.item 1)
            else
                let faces =
                    fields[2].Split ' '
                    |> Array.skip 1
                    |> Array.map (fun face -> face.Split ',' |> Array.map int |> fun corners -> corners[0], corners[1], corners[2])
                    |> Array.toList

                let imagined =
                    fields[3].Split ' '
                    |> Array.skip 1
                    |> Array.collect (fun text -> text.Split ',')
                    |> Array.filter (fun text -> text <> "")
                    |> Array.map int
                    |> Array.toList

                MadeWith(faces, imagined)

        fields[0], channels, expected)

/// <summary>
/// The channels of the stored layout of a name.
/// </summary>
/// <param name="name">The name in the stored file.</param>
/// <returns>The channels in degrees.</returns>
let storedChannels name =
    storedLayouts () |> Array.find (fun (stored, _, _) -> stored = name) |> fun (_, channels, _) -> channels

/// <summary>
/// The arrangement of the stored layout of a name.
/// </summary>
/// <param name="name">The name in the stored file.</param>
/// <returns>The arrangement.</returns>
let storedArrangement name = name |> storedChannels |> LayoutSupport.arrangementOfDegrees

/// <summary>
/// The channels of a layout of loudspeakers drawn at random above and a little below the horizon, with low-frequency and unplaced channels among them.
/// </summary>
/// <param name="next">The seeded generator's next integer from a lowest value up to below a highest.</param>
/// <returns>The channels in a random order.</returns>
let randomRaisedChannels next =
    let count = next 4 11
    let lowest = if next 0 2 = 0 then 0 else -60

    let loudspeakers =
        List.init count (fun _ -> LoudspeakerAt(float (next -359 361) / 2.0 * 1.0<degree>, float (next lowest 161) / 2.0 * 1.0<degree>))

    let extras = List.init (next 0 3) (fun _ -> LowFrequencyChannel) @ List.init (next 0 3) (fun _ -> PlaceNotStated)
    loudspeakers @ extras |> List.sortBy (fun _ -> next 0 Int32.MaxValue)

/// <summary>
/// The shares of the direction of a channel that is a loudspeaker.
/// </summary>
/// <param name="channel">The channel.</param>
/// <returns>The bearing's shares, or nothing for a channel that is not a loudspeaker.</returns>
let sharesOfChannel channel =
    match channel with
    | Loudspeaker(Bearing.Shares(right, front, lift)) -> Some(right, front, lift)
    | LowFrequency
    | NoStatedPlace -> None

/// <summary>
/// The unit vector of three shares.
/// </summary>
/// <param name="right">The share to the right.</param>
/// <param name="front">The share in front.</param>
/// <param name="lift">The share above.</param>
/// <returns>The shares divided by their length.</returns>
let unitShares right front lift =
    let size = sqrt (right * right + front * front + lift * lift)
    right / size, front / size, lift / size
