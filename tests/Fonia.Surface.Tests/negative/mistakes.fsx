#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let quantityWhereAPortIsWanted = Synth.saw 440.0<Hz>
let portWhereAQuantityIsWanted = Synth.sawAt Port.pitch
let secondsAsAFrequency = Synth.sawAt 440.0<s>
let centsAsAFrequency = Synth.sawAt 8.0<cent>
let bareFrequency = Synth.sawAt 440.0
let hertzAsAnOffset = Synth.sawAt 440.0<Hz> |> Synth.detune [ 8.0<Hz> ]
let levelAsACutoff = Synth.saw Port.pitch |> Filter.lowPass Port.level (Q 0.8)
let quantityAsACutoffPort = Synth.saw Port.pitch |> Filter.lowPass 1600.0<Hz> (Q 0.7)
let portAsAFixedCutoff = Synth.saw Port.pitch |> Filter.lowPassAt Port.cutoff (Q 0.7)
let bareQuality = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff 0.8
