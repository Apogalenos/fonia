module Fonia.Surface.Tests.OnlyFoniaOpened

open Xunit
open Fonia
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that a file which opens only Fonia reads the names of the surface and not the older ones of the same names.
/// </summary>
[<Fact>]
let ``a file that opens only Fonia reads Synth.saw, Filter.lowPass and Port.pitch as the surface's`` () =
    let sound = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    same 1 (List.length (Sound.stages sound))
