module Fonia.Surface.Tests.EaseTests

open Xunit
open Fonia
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that each ease of the surface is the ease of the older module of the same name, so that a move uses the shape the stored references were made with.
/// </summary>
[<Fact>]
let ``each ease of the surface is the older ease of the same name`` () =
    same Fonia.Flow.Ease.linear Ease.linear
    same Fonia.Flow.Ease.smooth Ease.smooth
    same Fonia.Flow.Ease.quadraticIn Ease.quadraticIn
    same Fonia.Flow.Ease.quadraticOut Ease.quadraticOut
    same Fonia.Flow.Ease.quadraticInOut Ease.quadraticInOut
    same Fonia.Flow.Ease.cubicIn Ease.cubicIn
    same Fonia.Flow.Ease.cubicOut Ease.cubicOut
    same Fonia.Flow.Ease.cubicInOut Ease.cubicInOut
    same Fonia.Flow.Ease.quinticIn Ease.quinticIn
    same Fonia.Flow.Ease.quinticOut Ease.quinticOut
    same Fonia.Flow.Ease.quinticInOut Ease.quinticInOut
    same Fonia.Flow.Ease.exponentialIn Ease.exponentialIn
    same Fonia.Flow.Ease.exponentialOut Ease.exponentialOut
    same Fonia.Flow.Ease.exponentialInOut Ease.exponentialInOut
    same Fonia.Flow.Ease.sinusoidalIn Ease.sinusoidalIn
    same Fonia.Flow.Ease.sinusoidalOut Ease.sinusoidalOut
    same Fonia.Flow.Ease.sinusoidalInOut Ease.sinusoidalInOut

/// <summary>
/// Checks that the eases of the surface are all different from one another, so that no two names stand for one shape by a slip.
/// </summary>
[<Fact>]
let ``the eases of the surface are seventeen different shapes`` () =
    let all =
        [ Ease.linear; Ease.smooth; Ease.quadraticIn; Ease.quadraticOut; Ease.quadraticInOut
          Ease.cubicIn; Ease.cubicOut; Ease.cubicInOut; Ease.quinticIn; Ease.quinticOut
          Ease.quinticInOut; Ease.exponentialIn; Ease.exponentialOut; Ease.exponentialInOut
          Ease.sinusoidalIn; Ease.sinusoidalOut; Ease.sinusoidalInOut ]

    same 17 (List.distinct all |> List.length)

/// <summary>
/// Checks that a count of steps is the older ease of steps, with the same refusals: none below one, none beyond the limit.
/// </summary>
[<Fact>]
let ``steps are the older steps with the same refusals`` () =
    same (Fonia.Flow.Ease.steps 4) (Ease.steps 4)
    same (Fonia.Flow.Ease.steps 1) (Ease.steps 1)
    same (Fonia.Flow.Ease.steps 65536) (Ease.steps 65536)
    same (Fonia.Flow.Ease.steps 0) (Ease.steps 0)
    same (Fonia.Flow.Ease.steps -3) (Ease.steps -3)
    same (Fonia.Flow.Ease.steps 65537) (Ease.steps 65537)
    same true (Ease.steps 0 |> Result.isError)
