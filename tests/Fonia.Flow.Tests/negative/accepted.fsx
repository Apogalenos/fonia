#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"

open Fonia.Flow

let addedHertz = Flow.add (Flow.constant (hertz 1.0)) (Flow.constant (hertz 1.0))
let betweenSeconds = Flow.between (seconds 1.0) (seconds 2.0) (seconds 1.2) Ease.smooth
let sineOfHertz = Flow.sine (hertz 0.25)
let scaledToHertz = Flow.scale (hertz 1.0) (Flow.sine (hertz 1.0))
let betweenHertz = Flow.between (hertz 1.0) (hertz 2.0) (seconds 1.0) Ease.linear
let clampedHertz = Flow.clamp (hertz 1.0) (hertz 2.0) (Flow.constant (hertz 1.0))
let sequencedHertz = Flow.constant (hertz 1.0) |> Flow.forSeconds (seconds 1.0) |> Flow.andThen (Flow.constant (hertz 1.0))
let legInSeconds = Flow.constant (hertz 1.0) |> Flow.forSeconds (seconds 1.0)
let sketchedInHertz = Fonia.Primitives.SampleRate.create 48000 |> Result.map (fun rate -> Flow.sketch UnitName.hertz rate (seconds 1.0) 4 (Flow.constant (hertz 1.0)))
let ratioOfHertz = Flow.ratioIn (hertz 1200.0) (Flow.sine (hertz 5.0) |> Flow.scale (hertz 50.0))
let ratioOfSeconds = Flow.ratioIn (seconds 1.0) (Flow.constant (seconds 0.5))
printfn "accepted"
