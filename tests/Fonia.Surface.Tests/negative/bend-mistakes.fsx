#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Music.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let bendOfALevel = Steer.bend Port.level (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
let bendOfAPort = Steer.bend (Port.dimensionless "grit") (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
let bendInHertz = Steer.bend Port.pitch (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<Hz>)
let bendInNothing = Steer.bend Port.pitch (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 0.5)
let bendByAName = Steer.bend Port.pitch "vibrato" (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
