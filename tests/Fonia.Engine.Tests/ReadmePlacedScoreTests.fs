module Fonia.Engine.Tests.ReadmePlacedScoreTests

open Xunit
open Fonia.Engine
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ReadmePlacedScore

/// <summary>
/// A render of the README's placed score, whose layout and score were both made.
/// </summary>
/// <param name="rendered">The nested result the README's lines give.</param>
/// <returns>The frames and the journal.</returns>
let private framesAndJournal rendered =
    match rendered with
    | Ok(Ok both) -> both
    | Ok(Error fault) -> failwith $"the README's placed score was not rendered: %A{fault}"
    | Error fault -> failwith $"the README's layout was not made: %A{fault}"

/// <summary>
/// The sum of the squares of one channel over a stretch of frames.
/// </summary>
/// <param name="channels">The channels of the layout.</param>
/// <param name="channel">The channel, from zero.</param>
/// <param name="first">The first frame.</param>
/// <param name="until">The frame after the last.</param>
/// <param name="frames">The interleaved frames.</param>
/// <returns>The energy.</returns>
let private energy channels channel first until frames =
    [ first .. until - 1 ]
    |> List.sumBy (fun frame -> float (Array.item (frame * channels + channel) frames) ** 2.0)

/// <summary>
/// The score of the README gives two channels on stereo and six on 5.1, the same journal in both, and the sound goes from the left to the right.
/// </summary>
[<Fact>]
let ``the placed score of the README gives one frame of every channel of its layout and moves from the left to the right`` () =
    let twoFrames, twoJournal = framesAndJournal stereo
    let sixFrames, sixJournal = framesAndJournal surround
    same (30000 * 2) (Array.length twoFrames)
    same (30000 * 6) (Array.length sixFrames)
    same (List.map (EngineSupport.lineOf true) twoJournal.Entries) (List.map (EngineSupport.lineOf true) sixJournal.Entries)
    same true (energy 2 0 0 2000 twoFrames > energy 2 1 0 2000 twoFrames)
    same true (energy 2 1 7500 9600 twoFrames > energy 2 0 7500 9600 twoFrames)
