[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.RaisedAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.RaisedSupport
open Fonia.Tests.Allocation

/// <summary>
/// The sum of the gains of the channels of one aim added to a total.
/// </summary>
/// <param name="arrangement">The arrangement the aim was made on.</param>
/// <param name="aim">The aim.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="channel">The channel to add next.</param>
/// <param name="total">The sum so far.</param>
/// <returns>The sum.</returns>
[<TailCall>]
let rec private sumOfChannel arrangement aim channels channel total =
    if channel < channels then
        sumOfChannel arrangement aim channels (channel + 1) (total + Projection.aimGain arrangement aim channel)
    else
        total

/// <summary>
/// The sum of the gains of every channel of an arrangement over directions given as flat triples, each aim made once and read once for each channel.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <param name="shares">The directions: right, front and lift of each, one after the other.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="direction">The direction to take next, from zero.</param>
/// <param name="total">The sum so far.</param>
/// <returns>The sum.</returns>
[<TailCall>]
let rec private sumOfGains arrangement shares channels direction total =
    if direction * 3 < Array.length shares then
        let aim = Projection.aimOf arrangement shares[direction * 3] shares[direction * 3 + 1] shares[direction * 3 + 2]
        sumOfGains arrangement shares channels (direction + 1) (sumOfChannel arrangement aim channels 0 total)
    else
        total

/// <summary>
/// An aim made and read for every channel on an arrangement with height allocates not one byte, for the directions of its faces, its edges, straight up, straight down, straight ahead, the zero direction and the directions of a fixed random draw.
/// </summary>
[<Fact>]
let ``an aim of a solid arrangement and the gains read from it allocate nothing`` () =
    let random = Random(7)

    let shares =
        [| yield! [| 0.0; 0.0; 0.0; 0.0; 0.0; 1.0; 0.0; 0.0; -1.0; 0.0; 1.0; 0.0; 1.0; 0.0; 0.0; -1.0; -1.0; -1.0; 0.0; 3.0; 0.5 |]
           for _ in 1..200 do
               yield (random.NextDouble() - 0.5) * 9.0
               yield (random.NextDouble() - 0.5) * 9.0
               yield (random.NextDouble() - 0.5) * 9.0 |]

    let measured =
        [ for name in [ "seven-one-four"; "cube"; "five-one-four"; "octahedron" ] do
              let arrangement = storedArrangement name
              let channels = Layout.channelCount (Loudspeakers arrangement)
              let first = sumOfGains arrangement shares channels 0 0.0f
              let second = ref 0.0f
              let bytes = bytesOf (fun () -> second.Value <- sumOfGains arrangement shares channels 0 0.0f)
              name, bytes, first = second.Value && first > 0.0f ]

    same [] (measured |> List.filter (fun (_, bytes, read) -> bytes <> 0L || not read))
