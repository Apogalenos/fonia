#r "Fonia.Primitives.dll"
#r "Fonia.Engine.dll"
open Fonia.Primitives
open Fonia.Engine
let gainHeld = Sounding.levelAt (Unfaded 1.0f) 0L<sample>
printfn "accepted %f" gainHeld
