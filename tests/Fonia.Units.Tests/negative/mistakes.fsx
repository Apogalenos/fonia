#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Units.dll"
#r "Fonia.Place.dll"
#r "Fonia.Kernels.dll"
open Fonia
let sineOfSeconds = Fonia.Flow.Flow.sine 5.0<s>
let legOfHertz = Fonia.Flow.Flow.forSeconds 0.3<Hz> (Fonia.Flow.Flow.constant 1.0)
let sineOfCents = Fonia.Flow.Flow.sine 5.0<cent>
let sineOfBeats = Fonia.Flow.Flow.sine 5.0<beat>
let legOfMilliseconds = Fonia.Flow.Flow.forSeconds 300.0<ms> (Fonia.Flow.Flow.constant 1.0)
let legOfBeats = Fonia.Flow.Flow.forSeconds 2.0<beat> (Fonia.Flow.Flow.constant 1.0)
let beatsAreNotBars = 2.0<beat> + 1.0<bar>
let tempoIsNotHertz = 124.0<bpm> + 1.0<Hz>
let metresAreNotHertz = Fonia.Place.ReachOutsideRange 1.5<Hz>
