#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Music.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let toCutoff = Steer.towards Port.cutoff (Flow.towards 4000.0<Hz> |> Flow.lasting 1.0<s>)
let toPitchInHertz = Steer.modulate Port.pitch (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 3.0<Hz>)
let lastingGivenSeconds = Flow.towards 4000.0<Hz> |> Flow.lasting 8.0<s>
let lastingBeatsGivenBeats = Flow.towards 4000.0<Hz> |> Flow.lastingBeats 2.0<beat>
let towardsInPlain = Steer.towards Port.level (Flow.towards 0.5 |> Flow.lasting 1.0<s>)
printfn "accepted"
