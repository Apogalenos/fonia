#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Units.dll"
#r "Fonia.Place.dll"
#r "Fonia.Kernels.dll"
open Fonia
let sineOfHertz = Fonia.Flow.Flow.sine 5.0<Hz>
let legOfSeconds = Fonia.Flow.Flow.forSeconds 0.3<s> (Fonia.Flow.Flow.constant 1.0)
let beatsAndBeats = 2.0<beat> + 1.0<beat>
let tempoAndTempo = 124.0<bpm> + 1.0<bpm>
let reach = Fonia.Place.ReachOutsideRange 1.5<m>
printfn "accepted"
