#r "Fonia.Primitives.dll"
#r "Fonia.Engine.dll"
open Fonia.Primitives
open Fonia.Engine
let gainFromASource = Sounding.levelAt (ParameterSource.Constant 1.0f) 0L<sample>
