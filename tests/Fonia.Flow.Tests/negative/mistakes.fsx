#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"

open Fonia.Flow

let addedHertzToSeconds = Flow.add (Flow.constant (hertz 1.0)) (Flow.constant (seconds 1.0))
let hertzWhereSecondsAreWanted = Flow.between (seconds 1.0) (seconds 2.0) (hertz 1.2) Ease.smooth
let sineOfSeconds = Flow.sine (seconds 0.25)
let scaledFromHertz = Flow.scale (hertz 1.0) (Flow.constant (hertz 1.0))
let betweenHertzAndSeconds = Flow.between (hertz 1.0) (seconds 2.0) (seconds 1.0) Ease.linear
let clampedAcrossUnits = Flow.clamp (hertz 1.0) (hertz 2.0) (Flow.constant (seconds 1.0))
let sequencedAcrossUnits = Flow.constant (hertz 1.0) |> Flow.forSeconds (seconds 1.0) |> Flow.andThen (Flow.constant (seconds 1.0))
let legInHertz = Flow.constant (hertz 1.0) |> Flow.forSeconds (hertz 1.0)
let sketchedInTheWrongUnit = Fonia.Primitives.SampleRate.create 48000 |> Result.map (fun rate -> Flow.sketch UnitName.seconds rate (seconds 1.0) 4 (Flow.constant (hertz 1.0)))
let octaveInOtherUnit = Flow.ratioIn (seconds 1.0) (Flow.constant (hertz 1.0))
