module Fonia.Engine.Tests.ReadmePlacedScore

open Fonia.Primitives
open Fonia.Place
open Fonia.Engine
open Fonia.Engine.Tests.ReadmeScore

let placed =
    [ Score.writtenAtSecond 0.0 (Score.startPlaced 4 1 (-1.0, 0.0, -2.0) [ "pitch", 220.0 ])
      Score.writtenAtSecond 0.0 (Score.glideTo 1 (1.0, 0.0, -2.0) (InSeconds 0.2))
      Score.atSecond 0.5 (Score.release 1) ]

/// <summary>
/// The README's placed score rendered to a layout that is made by a standard maker.
/// </summary>
/// <param name="standard">The result of the standard layout's maker.</param>
/// <returns>The layout's refusal, or the render of the score to the layout.</returns>
let onLayout standard =
    standard
    |> Result.map (fun layout -> Score.renderOnLayout 48000 4 0.01 4096 definitions placed 30000 layout Score.listenerAtOrigin)

let stereo = onLayout StandardLayout.stereo
let surround = onLayout StandardLayout.fivePointOne
