module Fonia.Place.Tests.ArcTests

open System
open System.IO
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The rows of the stored reference of the arc: y, x and the 50-digit turns, read as doubles.
/// </summary>
/// <returns>The rows.</returns>
let private storedRows () =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "place-arc.txt"))
    |> Array.filter (fun line -> line.Trim() <> "")
    |> Array.map (fun line -> line.Split(' ') |> Array.map storedNumber)

/// <summary>
/// The greatest error of the arc, in turns, that the analysis allows.
/// </summary>
/// <returns>The bound.</returns>
/// <remarks>
/// The Taylor series left off after the thirteenth power of an argument of at most tan (pi / 32) leaves 6.8e-17 turns;
/// the ratio and three halvings (each of five roundings) carry a relative error of at most sixteen roundings, 1.8e-15,
/// which after the product by 8 and the series (three more roundings) is at most 2.3e-15 of an angle under a quarter
/// turn, or 2.9e-16 turns; the subtraction from a quarter, a half or a whole adds one rounding of at most 1.1e-16 and
/// the last product by 1 / (2 pi) another: the sum is at most 5.7e-16 turns, and the bound 1e-15 is the next round
/// number above it.
/// </remarks>
let private bound () = 1e-15

/// <summary>
/// The arc of every stored point equals the 50-digit arctangent in turns within the analysed bound.
/// </summary>
[<Fact>]
let ``the arc equals the stored fifty digit arctangent in turns within the analysed bound`` () =
    let rows = storedRows ()
    same true (rows.Length >= 56)

    for row in rows do
        let difference = abs (Arc.turns row[0] row[1] - row[2])

        if not (difference <= bound ()) then
            Assert.Fail $"the arc of ({row[1]}, {row[0]}) is off by {difference}"

/// <summary>
/// The arc at the axes and the diagonals, by hand.
/// </summary>
[<Fact>]
let ``the arc of the axes is a quarter turn apiece and of the origin zero`` () =
    same 0.0 (Arc.turns 0.0 0.0)
    same 0.0 (Arc.turns 0.0 1.0)
    same 0.0 (Arc.turns -0.0 1.0)
    same 0.25 (Arc.turns 1.0 0.0)
    same 0.5 (Arc.turns 0.0 -1.0)
    same 0.5 (Arc.turns -0.0 -1.0)
    same 0.75 (Arc.turns -1.0 0.0)

    for expected, y, x in [ 0.125, 1.0, 1.0; 0.375, 1.0, -1.0; 0.625, -1.0, -1.0; 0.875, -1.0, 1.0 ] do
        same true (abs (Arc.turns y x - expected) <= bound ())

/// <summary>
/// A point just below the first axis is just below a whole turn, and the arc never leaves zero to one.
/// </summary>
[<Fact>]
let ``the arc stays from zero to one however small or large the point`` () =
    for y, x in [ -1e-300, 1.0; 1e-300, 1.0; 1e300, 1e-300; -1e300, -1e-300; 1e-300, -1e300; 3.0, 1e-300 ] do
        let turns = Arc.turns y x
        same true (turns >= 0.0 && turns <= 1.0)

    same true (Arc.turns -1e-300 1.0 > 0.999999)
    same true (Arc.turns 1e-300 1.0 < 1e-299)

/// <summary>
/// The arc grows with the angle all the way round, for points on the circle by the platform's sine and cosine.
/// </summary>
[<Fact>]
let ``the arc grows with the angle through every quadrant`` () =
    let turnsAt step =
        let angle = float step * 2.0 * Math.PI / 7200.0
        Arc.turns (Math.Sin angle) (Math.Cos angle)

    let values = [ 0..7199 ] |> List.map turnsAt
    same true (values |> List.pairwise |> List.forall (fun (before, after) -> after > before))

    for step in [ 0..7199 ] do
        let expected = float step / 7200.0

        if not (abs (turnsAt step - expected) <= 2e-15) then
            Assert.Fail $"the arc at step {step} is {turnsAt step}, not {expected}"
