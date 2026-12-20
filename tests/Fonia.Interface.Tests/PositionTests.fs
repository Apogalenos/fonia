module Fonia.Interface.Tests.PositionTests

open System
open Xunit
open Fonia
open Fonia.Place

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A control of the stated centre and size in the window of 800 by 600 at the origin.
/// </summary>
/// <param name="x">The centre across.</param>
/// <param name="y">The centre down.</param>
/// <returns>The control.</returns>
let private centredAt x y =
    { Window = Region.ofSize 800.0 600.0
      Bounds =
        { Left = x - 50.0
          Top = y - 20.0
          Width = 100.0
          Height = 40.0 } }

/// <summary>
/// The coordinates of a point.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The three coordinates.</returns>
let private coordinates (Point.Coordinates(x, y, z)) = x, y, z

/// <summary>
/// A test that the centre of the window is straight ahead at the stated distance.
/// </summary>
[<Fact>]
let ``the centre of the window is straight ahead at the stated distance`` () =
    same (0.0, 0.0, -1.0) (centredAt 400.0 300.0 |> Position.across |> coordinates)
    same (0.0, 0.0, -1.0) (centredAt 400.0 300.0 |> Position.acrossAndUp |> coordinates)

/// <summary>
/// A test that a control to the right sounds to the right and the far edges and beyond are held at the edge.
/// </summary>
/// <param name="centre">The value the case states.</param>
/// <param name="expected">The value the case states.</param>
[<Theory>]
[<InlineData(0.0, -0.5)>]
[<InlineData(200.0, -0.25)>]
[<InlineData(600.0, 0.25)>]
[<InlineData(800.0, 0.5)>]
[<InlineData(-5000.0, -0.5)>]
[<InlineData(5000.0, 0.5)>]
let ``a control to the right sounds to the right and the far edges and beyond are held at the edge`` (centre: float, expected: float) =
    let x, y, z = centredAt centre 300.0 |> Position.across |> coordinates
    same expected x
    same 0.0 y
    same -1.0 z

/// <summary>
/// A test that a control higher in the window sounds higher with height and not without.
/// </summary>
/// <param name="centre">The value the case states.</param>
/// <param name="expected">The value the case states.</param>
[<Theory>]
[<InlineData(0.0, 0.3)>]
[<InlineData(150.0, 0.15)>]
[<InlineData(450.0, -0.15)>]
[<InlineData(600.0, -0.3)>]
[<InlineData(9000.0, -0.3)>]
let ``a control higher in the window sounds higher with height and not without`` (centre: float, expected: float) =
    let _, withHeight, _ = centredAt 400.0 centre |> Position.acrossAndUp |> coordinates
    let _, without, _ = centredAt 400.0 centre |> Position.across |> coordinates
    same expected withHeight
    same 0.0 without

/// <summary>
/// A test that a window that is not at the origin is measured from its own centre.
/// </summary>
[<Fact>]
let ``a window that is not at the origin is measured from its own centre`` () =
    let control =
        { Window =
            { Left = 100.0
              Top = 50.0
              Width = 200.0
              Height = 100.0 }
          Bounds =
            { Left = 140.0
              Top = 65.0
              Width = 20.0
              Height = 20.0 } }

    same (-0.25, 0.15, -1.0) (control |> Position.acrossAndUp |> coordinates)

/// <summary>
/// A test that a reach states the distance and the size of the screen.
/// </summary>
[<Fact>]
let ``a reach states the distance and the size of the screen`` () =
    let reach =
        { Distance = 2.0
          HalfWidth = 1.0
          HalfHeight = 0.5 }

    same (0.5, 0.0, -2.0) (centredAt 600.0 300.0 |> Position.acrossBy reach |> coordinates)
    same (0.5, 0.5, -2.0) (centredAt 600.0 0.0 |> Position.acrossAndUpBy reach |> coordinates)

/// <summary>
/// A test that a control of no size sits where it is.
/// </summary>
[<Fact>]
let ``a control of no size sits where it is`` () =
    let control =
        { Window = Region.ofSize 800.0 600.0
          Bounds = { Left = 600.0; Top = 300.0; Width = 0.0; Height = 0.0 } }

    same (0.25, 0.0, -1.0) (control |> Position.across |> coordinates)

/// <summary>
/// A test that a window that has no size or a number that is not finite gives the centre.
/// </summary>
[<Fact>]
let ``a window that has no size or a number that is not finite gives the centre`` () =
    let bounds = { Left = 600.0; Top = 100.0; Width = 100.0; Height = 40.0 }
    let none = [ 0.0; -10.0; nan; infinity; -infinity ]

    for size in none do
        let window = Region.ofSize size size
        same (0.0, 0.0, -1.0) ({ Window = window; Bounds = bounds } |> Position.acrossAndUp |> coordinates)

    for bad in [ nan; infinity; -infinity ] do
        let control = { Window = Region.ofSize 800.0 600.0; Bounds = { bounds with Left = bad; Top = bad } }
        same (0.0, 0.0, -1.0) (control |> Position.acrossAndUp |> coordinates)

/// <summary>
/// A test that the mirror of a control sounds as the mirror and a control further right is never further left.
/// </summary>
[<Fact>]
let ``the mirror of a control sounds as the mirror and a control further right is never further left`` () =
    let centres = [ -300.0; 0.0; 37.0; 200.0; 400.0; 431.0; 800.0; 1500.0 ]
    let across centre = centredAt centre 300.0 |> Position.across |> coordinates |> fun (x, _, _) -> x

    for centre in centres do
        same (across centre) (-(across (800.0 - centre)))

    for left, right in List.pairwise centres do
        same true (across left <= across right)

/// <summary>
/// A test that every place over a grid of controls is finite and inside the reach.
/// </summary>
[<Fact>]
let ``every place over a grid of controls is finite and inside the reach`` () =
    let values = [ -1e308; -1000.0; -1.0; 0.0; 1.0; 64.0; 400.0; 799.0; 800.0; 1e6; 1e308; nan; infinity; -infinity ]

    for left in values do
        for top in values do
            for width in values do
                for window in values do
                    let control =
                        { Window = Region.ofSize window window
                          Bounds = { Left = left; Top = top; Width = width; Height = width } }

                    let x, y, z = control |> Position.acrossAndUp |> coordinates
                    same true (Double.IsFinite x && Double.IsFinite y && abs x <= 0.5 && abs y <= 0.3)
                    same -1.0 z
