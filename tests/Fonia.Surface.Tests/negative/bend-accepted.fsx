#r "Fonia.Primitives.dll"
#r "Fonia.Flow.dll"
#r "Fonia.Music.dll"
#r "Fonia.Place.dll"
#r "Fonia.Units.dll"
#r "Fonia.Kernels.dll"
#r "Fonia.Patch.dll"
#r "Fonia.Surface.dll"
open Fonia
let bendOfThePitch = Steer.bend Port.pitch (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
let bendOfACutoff = Steer.bend Port.cutoff (Layer.named "v") (Flow.sine 0.5<Hz> |> Flow.scale 1200.0<cent>)
let bendOfAPortOfYourOwn = Steer.bend (Port.hertz "grit") (Layer.named "v") (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
printfn "accepted"
