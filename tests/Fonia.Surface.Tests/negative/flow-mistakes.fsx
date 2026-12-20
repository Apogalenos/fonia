#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Music.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let toLevel = Steer.towards Port.level (Flow.towards 4000.0<Hz> |> Flow.lasting 1.0<s>)
let toPitchInCents = Steer.modulate Port.pitch (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
let lastingGivenBeats = Flow.towards 4000.0<Hz> |> Flow.lasting 8.0<beat>
let lastingBeatsGivenSeconds = Flow.towards 4000.0<Hz> |> Flow.lastingBeats 2.0<s>
let towardsInSeconds = Steer.towards Port.cutoff (Flow.towards 4.0<s> |> Flow.lasting 1.0<s>)
