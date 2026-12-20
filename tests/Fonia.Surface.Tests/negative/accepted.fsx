#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let sawOnPort = Synth.saw Port.pitch
let sawHeld = Synth.sawAt 440.0<Hz>
let detuned = Synth.sawAt 440.0<Hz> |> Synth.detune [ 8.0<cent> ]
let swept = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
let steady = Synth.saw Port.pitch |> Filter.lowPassAt 1600.0<Hz> (Q 0.7)
printfn "accepted"
