module Fonia.Surface.Tests.FlowOnlyFoniaOpened

open Xunit
open Fonia
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that a file which opens only Fonia reads Flow, Ease, Layer and Steer as the surface's, and not as the older namespace of flows.
/// </summary>
[<Fact>]
let ``a file that opens only Fonia reads Flow.towards, Ease.smooth, Layer.named and Steer.set as the surface's`` () =
    let move = Flow.towards 4000.0<Hz> |> Flow.lasting 1.0<s> |> Flow.ease Ease.smooth
    let act = Steer.set Port.cutoff 800.0<Hz>
    same 4000.0<Hz> move.Aim
    same "vibrato" (Layer.label (Layer.named "vibrato"))
    same "cutoff" (Act.steered act).SteeredName
