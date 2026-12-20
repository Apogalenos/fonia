module Fonia.Interface.Tests.SizingTests

open System
open Xunit
open Fonia

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bounds of a control of a size, anywhere.
/// </summary>
/// <param name="width">The width.</param>
/// <param name="height">The height.</param>
/// <returns>The region.</returns>
let private sized width height =
    { Left = 10.0
      Top = 20.0
      Width = width
      Height = height }

/// <summary>
/// A test that the offset of a size follows the stated rule and is held within the limit.
/// </summary>
/// <param name="width">The value the case states.</param>
/// <param name="height">The value the case states.</param>
/// <param name="expected">The value the case states.</param>
[<Theory>]
[<InlineData(64.0, 64.0, 0.0)>]
[<InlineData(128.0, 128.0, -300.0)>]
[<InlineData(32.0, 32.0, 300.0)>]
[<InlineData(128.0, 64.0, -150.0)>]
[<InlineData(64.0, 128.0, -150.0)>]
[<InlineData(16.0, 16.0, 400.0)>]
[<InlineData(1000.0, 1000.0, -400.0)>]
[<InlineData(0.001, 0.001, 400.0)>]
let ``the offset of a size follows the stated rule and is held within the limit`` (width: float, height: float, expected: float) =
    same expected (float (sized width height |> Sizing.cents))

/// <summary>
/// A test that a size that cannot be measured is not moved.
/// </summary>
[<Fact>]
let ``a size that cannot be measured is not moved`` () =
    for width, height in [ 0.0, 40.0; 100.0, 0.0; -5.0, 40.0; 100.0, -1.0; nan, 40.0; 100.0, nan; infinity, 40.0; 100.0, infinity ] do
        same 0.0<cent> (sized width height |> Sizing.cents)

/// <summary>
/// A test that equal sizes give equal offsets wherever the controls are.
/// </summary>
[<Fact>]
let ``equal sizes give equal offsets wherever the controls are`` () =
    let first = { Left = 0.0; Top = 0.0; Width = 120.0; Height = 40.0 }
    let second = { Left = 700.0; Top = 333.0; Width = 120.0; Height = 40.0 }
    same (Sizing.cents first) (Sizing.cents second)

/// <summary>
/// A test that the offset is whole cents and never rises with the size.
/// </summary>
[<Fact>]
let ``the offset is whole cents and never rises with the size`` () =
    let sizes = [ 1.0; 3.0; 8.0; 20.0; 33.0; 50.0; 64.0; 80.0; 100.0; 150.0; 300.0; 5000.0 ]
    let offsets = sizes |> List.map (fun size -> sized size size |> Sizing.cents)

    for offset in offsets do
        same (Math.Round(float offset)) (float offset)

    for earlier, later in List.pairwise offsets do
        same true (later <= earlier)

/// <summary>
/// A test that a rule states its own reference slope and limit.
/// </summary>
[<Fact>]
let ``a rule states its own reference slope and limit`` () =
    let rule =
        { Reference = 100.0
          Slope = 600.0<cent>
          Limit = 1200.0<cent> }

    same -600.0<cent> (sized 200.0 200.0 |> Sizing.centsBy rule)
    same 1200.0<cent> (sized 1.0 1.0 |> Sizing.centsBy rule)
    same 0.0<cent> (sized 100.0 100.0 |> Sizing.centsBy rule)
