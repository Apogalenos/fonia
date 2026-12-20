module Fonia.Surface.Tests.LayerTests

open Xunit
open Fonia
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that a layer is its name: two layers of one name are equal and a name's text is given back as written.
/// </summary>
[<Fact>]
let ``a layer is its name`` () =
    same (Layer.named "vibrato") (Layer.named "vibrato")
    same "vibrato" (Layer.label (Layer.named "vibrato"))
    same true (Layer.named "vibrato" <> Layer.named "tremolo")
    same true (Layer.named "vibrato" <> Layer.named "Vibrato")
    same "" (Layer.label (Layer.named ""))
