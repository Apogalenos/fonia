module Fonia.Place.Tests.RaisedProjectionTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.LayoutSupport
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Place.Tests.RaisedSupport

/// <summary>
/// The largest departure of the sum of the squares of the gains from one, as for the layouts in the plane.
/// </summary>
/// <returns>The bound.</returns>
/// <remarks>
/// Every gain is made in double from a sum of squares of one within a few units of 1e-16 (at most thirteen additions and divisions), and narrowed once to float32 within the relative 2^-24: the sum of the squares is within 2^-23 + 1e-14.
/// </remarks>
let private powerBound () = Math.Pow(2.0, -23.0) + 1e-14

/// <summary>
/// The gains of an arrangement for a direction at an azimuth and an elevation, by the platform's sine and cosine.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
/// <param name="elevation">The elevation in degrees.</param>
/// <returns>The gains, one for each channel.</returns>
let private gainsAt arrangement azimuth elevation =
    Projection.gains arrangement (aspectOfDegrees azimuth elevation)

/// <summary>
/// The gains of an arrangement for a direction given by its three shares.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <param name="right">The share to the right.</param>
/// <param name="front">The share in front.</param>
/// <param name="lift">The share above.</param>
/// <returns>The gains, one for each channel.</returns>
let private gainsOfShares arrangement right front lift =
    Projection.gains arrangement (aspectOfShares right front lift)

/// <summary>
/// The names of the layouts whose gains are stored, in the order of the stored hash.
/// </summary>
/// <returns>The names.</returns>
let private hashedNames () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "place-raised-projection.layouts"))
    |> Array.filter (fun name -> name <> "")

/// <summary>
/// The gains of every stored layout with height over the stored sources, among them a path over the top at four azimuths, hash to the stored hash of the independent evaluation in tools/hashes/raised_hashes.py.
/// </summary>
[<Fact>]
let ``the gains of the layouts with height over the stored directions hash to the stored hash of the independent evaluation`` () =
    let inputs = storedInputs "place-raised-projection"
    same 748 (inputs.Length / 2)
    same true ((hashedNames ()).Length >= 12)

    let aspects =
        inputs
        |> Array.chunkBySize 2
        |> Array.map (fun pair ->
            match Bearing.ofDegrees (float pair[0] * 1.0<degree>) (float pair[1] * 1.0<degree>) with
            | Ok(Bearing.Shares(right, front, lift)) -> aspectOfShares right front lift
            | Error fault -> failwith $"refused: %A{fault}")

    let outputs =
        hashedNames ()
        |> Array.collect (fun name -> aspects |> Array.collect (Projection.gains (storedArrangement name)))

    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-raised-projection") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())

/// <summary>
/// A source at a corner of the octahedron sounds from it alone, midway between two corners from both at a root of one half, and in the middle of a face from the three at a root of one third.
/// </summary>
[<Fact>]
let ``the octahedron gives a corner alone an edge in halves and a face in thirds`` () =
    let arrangement = storedArrangement "octahedron"
    let third = 1.0 / sqrt 3.0
    let half = 1.0 / sqrt 2.0
    let expectOn name expected shares =
        let right, front, lift = shares
        let gains = gainsOfShares arrangement right front lift

        expected
        |> List.iteri (fun index wanted -> within $"{name}, channel {index}" 1e-6 wanted gains[index])

    expectOn "front corner" [ 1.0; 0.0; 0.0; 0.0; 0.0; 0.0 ] (0.0, 1.0, 0.0)
    expectOn "edge from front to left" [ half; half; 0.0; 0.0; 0.0; 0.0 ] (-half, half, 0.0)
    expectOn "face of front, left and top" [ third; third; 0.0; 0.0; third; 0.0 ] (-third, third, third)
    expectOn "face of back, right and bottom" [ 0.0; 0.0; third; third; 0.0; third ] (third, -third, -third)

/// <summary>
/// On the cube the top face is cut on the diagonal through its lowest corner, so the source straight above sounds from the two ends of that diagonal alone.
/// </summary>
[<Fact>]
let ``straight above the cube sounds from the two ends of the diagonal the rule cuts on`` () =
    let arrangement = storedArrangement "cube"
    let gains = Projection.gains arrangement Overhead
    let half = 1.0 / sqrt 2.0

    for index in 0..7 do
        within $"cube corner {index}" 1e-6 (if index = 0 || index = 3 then half else 0.0) gains[index]

/// <summary>
/// On 7.1.4 the source straight above sounds from the two top loudspeakers at the ends of the diagonal through the lowest top, and one straight below is shared equally in power by the seven loudspeakers of the horizon.
/// </summary>
[<Fact>]
let ``on seven one four straight above is a diagonal of the tops and straight below is one over the root of seven from the horizon`` () =
    let arrangement = arrangementOf StandardLayout.sevenPointOneFour
    let above = Projection.gains arrangement Overhead
    let below = Projection.gains arrangement Underfoot
    let half = 1.0 / sqrt 2.0
    let seventh = 1.0 / sqrt 7.0

    for index in 0..11 do
        within $"above {index}" 1e-6 (if index = 8 || index = 11 then half else 0.0) above[index]
        within $"below {index}" 1e-6 (if List.contains index [ 0; 1; 2; 4; 5; 6; 7 ] then seventh else 0.0) below[index]

/// <summary>
/// A source on the horizon of 7.1.4 is placed as on the layout in the plane, and the gains step by nothing across the horizon.
/// </summary>
[<Fact>]
let ``across the horizon of seven one four the gains do not step`` () =
    let arrangement = arrangementOf StandardLayout.sevenPointOneFour

    for azimuth in [ 0.0; 10.0; 20.0; 45.0; 60.0; 100.0; 150.0; 180.0; -75.0 ] do
        let above = gainsAt arrangement azimuth 1e-5
        let below = gainsAt arrangement azimuth -1e-5

        for channel in 0..11 do
            if abs (above[channel] - below[channel]) > 1e-3f then
                Assert.Fail $"at {azimuth} degrees channel {channel} steps from {above[channel]} to {below[channel]}"

/// <summary>
/// The sources every property draws on a layout: random directions all round, the loudspeakers' own directions and both poles.
/// </summary>
/// <param name="draw">The seeded generator's next number from zero to one.</param>
/// <param name="arrangement">The arrangement of the layout.</param>
/// <returns>The shares of each direction and, for a loudspeaker's own, its channel and otherwise minus one.</returns>
let private probes draw arrangement =
    let (Arrangement.Channels channels) = arrangement

    let own =
        channels |> List.mapi (fun index channel -> sharesOfChannel channel |> Option.map (fun (r, f, l) -> (r, f, l), index)) |> List.choose id

    let around =
        List.init 200 (fun _ ->
            let r, f, l = draw () - 0.5, draw () - 0.5, draw () - 0.5
            unitShares r f l, -1)

    own @ around @ [ (0.0, 0.0, 1.0), -1; (0.0, 0.0, -1.0), -1 ]

/// <summary>
/// The layouts with height drawn at random that are made, each in general position: no two loudspeakers within five degrees.
/// </summary>
/// <param name="seed">The seed of the generator.</param>
/// <param name="tries">How many layouts to draw.</param>
/// <returns>The channels and the arrangement of each layout that was made, and the generator's next number from zero to one.</returns>
let private drawnLayouts seed tries =
    let random = Random(seed)

    let spaced arrangement =
        let (Arrangement.Channels channels) = arrangement
        let shares = channels |> List.choose sharesOfChannel

        shares
        |> List.indexed
        |> List.forall (fun (index, (ar, af, al)) ->
            shares |> List.skip (index + 1) |> List.forall (fun (br, bf, bl) -> ar * br + af * bf + al * bl <= 0.9962))

    let layouts =
        [ for _ in 1..tries ->
              let channels = randomRaisedChannels (fun lowest highest -> random.Next(lowest, highest))
              channels, Layout.ofDegrees channels ]
        |> List.choose (fun (channels, made) ->
            match made with
            | Ok(Loudspeakers arrangement) when spaced arrangement -> Some(channels, arrangement)
            | Ok(Loudspeakers _)
            | Ok Headphones
            | Error _ -> None)

    layouts, (fun () -> random.NextDouble())

/// <summary>
/// The properties of ADR-0017 over layouts with height drawn at random: gains never negative, squares summing to one, nothing in a channel that is not a loudspeaker's, a loudspeaker's own direction sounding from it alone.
/// </summary>
[<Fact>]
let ``on layouts with height drawn at random the gains are never negative their squares sum to one and a loudspeaker sounds alone`` () =
    let layouts, draw = drawnLayouts 20261217 200
    same true (layouts.Length >= 30)
    same true ((layouts |> List.filter (fun (_, arrangement) -> Arrangement.imagined arrangement <> [])).Length >= 10)
    same true ((layouts |> List.filter (fun (_, arrangement) -> Arrangement.imagined arrangement = [])).Length >= 10)

    for channels, arrangement in layouts do
        let (Arrangement.Channels channelsMade) = arrangement

        for (right, front, lift), own in probes draw arrangement do
            let gains = gainsOfShares arrangement right front lift
            same channelsMade.Length gains.Length
            same true (gains |> Array.forall (fun gain -> gain >= 0.0f))
            let power = gains |> Array.sumBy (fun gain -> float gain * float gain)

            if not (abs (power - 1.0) <= powerBound ()) then
                Assert.Fail $"the squares of {gains} sum to {power} on {channels}"

            channelsMade
            |> List.iteri (fun index channel ->
                match channel with
                | LowFrequency
                | NoStatedPlace -> same 0x00000000u (patternOf gains[index])
                | Loudspeaker _ ->
                    if own >= 0 && index <> own && not (gains[index] <= 1e-9f) then
                        Assert.Fail $"a source at channel {own} sounds {gains[index]} from channel {index} on {channels}")

            if own >= 0 && not (gains[own] >= 1.0f - 1e-7f) then
                Assert.Fail $"a source at channel {own} sounds only {gains[own]} from it on {channels}"

/// <summary>
/// A direction on an edge between two loudspeakers sounds from those two alone, and the gains on its two sides, a ten millionth of a radian either way, differ by almost nothing.
/// </summary>
[<Fact>]
let ``across every edge of the faces of layouts drawn at random the gains are continuous`` () =
    let layouts, _ = drawnLayouts 4242 200
    let nadir = (0.0, 0.0, -1.0)

    let checks =
        [ for channels, arrangement in layouts do
              let (Arrangement.Channels channelsMade) = arrangement
              let shares channel = if channel < 0 then nadir else channelsMade[channel] |> sharesOfChannel |> Option.get

              let edges =
                  Arrangement.faces arrangement
                  |> List.collect (fun (a, b, c) -> [ a, b; a, c; b, c ])
                  |> List.distinct

              for first, second in edges do
                  let (ar, af, al), (br, bf, bl) = shares first, shares second
                  let mr, mf, ml = ar + br, af + bf, al + bl
                  let size = sqrt (mr * mr + mf * mf + ml * ml)

                  if size > 1e-3 then
                      let xr, xf, xl = mr / size, mf / size, ml / size
                      let dr, df, dl = br - ar, bf - af, bl - al
                      let tr, tf, tl = xf * dl - xl * df, xl * dr - xr * dl, xr * df - xf * dr
                      let tsize = sqrt (tr * tr + tf * tf + tl * tl)
                      let step = 1e-7
                      let side sign = unitShares (xr + sign * step * tr / tsize) (xf + sign * step * tf / tsize) (xl + sign * step * tl / tsize)
                      let (pr, pf, pl), (nr, nf, nl) = side 1.0, side (-1.0)
                      let positive = gainsOfShares arrangement pr pf pl
                      let negative = gainsOfShares arrangement nr nf nl

                      for channel in 0 .. positive.Length - 1 do
                          if abs (positive[channel] - negative[channel]) > 1e-4f then
                              Assert.Fail $"on {channels} the gains of channel {channel} step from {positive[channel]} to {negative[channel]} across the edge {first}, {second}"

                      if first >= 0 && second >= 0 then
                          let on = gainsOfShares arrangement xr xf xl
                          let others = on |> Array.indexed |> Array.filter (fun (index, _) -> index <> first && index <> second) |> Array.sumBy snd

                          if not (others <= 1e-6f) then
                              Assert.Fail $"on {channels} the edge {first}, {second} sounds {others} from other loudspeakers"

                          within "edge first" 1e-6 (1.0 / sqrt 2.0) on[first]
                          within "edge second" 1e-6 (1.0 / sqrt 2.0) on[second]

                      yield first, second ]

    same true (checks.Length >= 200)

/// <summary>
/// The gains do not depend on the order of the channels: permuting a layout in general position permutes the gains.
/// </summary>
[<Fact>]
let ``permuting the channels of a layout with height permutes the gains`` () =
    let layouts, draw = drawnLayouts 77 150
    let random = Random(78)
    same true (layouts.Length >= 20)

    for channels, original in layouts do
        let order = [ 0 .. channels.Length - 1 ] |> List.sortBy (fun _ -> random.Next()) |> List.toArray
        let permuted = order |> Array.map (fun index -> List.item index channels) |> Array.toList

        match Layout.ofDegrees permuted with
        | Ok(Loudspeakers shuffled) ->
            for (right, front, lift), _ in probes draw original do
                let gains = gainsOfShares original right front lift
                let permutedGains = gainsOfShares shuffled right front lift

                order
                |> Array.iteri (fun slot index ->
                    if abs (gains[index] - permutedGains[slot]) > 1e-6f then
                        Assert.Fail $"channel {index} sounds {gains[index]} and after permuting {permutedGains[slot]} on {channels}")
        | Ok Headphones
        | Error _ -> Assert.Fail $"a layout that was made is refused in another order: {channels}"

/// <summary>
/// The aim of a direction given by raw shares of any length reads, channel by channel, what the gains of the aspect made from the same shares are, bit for bit, on layouts with height.
/// </summary>
[<Fact>]
let ``the aim of a direction equals the gains of its aspect bit for bit on layouts with height`` () =
    let random = Random(99)

    for name in [ "octahedron"; "cube"; "five-one-four"; "seven-one-four"; "dome-of-three-and-top"; "random-03"; "random-05" ] do
        let arrangement = storedArrangement name
        let count = Layout.channelCount (Loudspeakers arrangement)

        for _ in 1..200 do
            let right, front, lift = (random.NextDouble() - 0.5) * 9.0, (random.NextDouble() - 0.5) * 9.0, (random.NextDouble() - 0.5) * 9.0
            let gains = Projection.gains arrangement (aspectOfOffset right front lift)
            let aim = Projection.aimOf arrangement right front lift
            let read = Array.init count (Projection.aimGain arrangement aim)
            same (gains |> Array.map patternOf) (read |> Array.map patternOf)

        let zero = Projection.aimOf arrangement 0.0 0.0 0.0
        same (Projection.gains arrangement Unplaced |> Array.map patternOf) (Array.init count (Projection.aimGain arrangement zero) |> Array.map patternOf)
