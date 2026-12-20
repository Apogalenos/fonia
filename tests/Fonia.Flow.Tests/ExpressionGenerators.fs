module Fonia.Flow.Tests.ExpressionGenerators

open System
open FsCheck.FSharp
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport

let private special = [ nan; infinity; -infinity; 0.0; -0.0; 1.0; -1.0; 0.5; 250.0; 1.2e-300; Double.MaxValue; BitConverter.UInt64BitsToDouble 0x7FF8000000000123UL ]

let anyFloat =
    Gen.frequency
        [ 2, Gen.elements special
          3, Gen.map2 (fun high sign -> BitConverter.UInt64BitsToDouble(uint64 high * 2UL + (if sign then 1UL else 0UL))) (Gen.choose (0, Int32.MaxValue)) (Gen.elements [ true; false ]) ]

let anyNumber = Gen.map Number.ofFloat anyFloat

let anyEase =
    Gen.oneof
        [ Gen.constant Ease.linear
          Gen.constant Ease.smooth
          Gen.map2 (fun degree direction -> Power(degree, direction)) (Gen.elements [ Quadratic; Cubic; Quintic ]) (Gen.elements [ In; Out; InOut ])
          Gen.map Exponential (Gen.elements [ In; Out; InOut ])
          Gen.map Sinusoidal (Gen.elements [ In; Out; InOut ])
          Gen.map (fun count -> stepsOf count) (Gen.elements [ 1; 2; 7; 1000; StepCount.limit ]) ]

/// <summary>
/// An expression of at most the given depth, of any shape, with any numbers.
/// </summary>
/// <param name="depth">The greatest depth.</param>
/// <returns>The generator.</returns>
let rec expressionOf depth =
    let leaf =
        Gen.oneof
            [ Gen.map Constant anyNumber
              Gen.map4 (fun a b c e -> Move(a, b, c, e)) anyNumber anyNumber anyNumber anyEase
              Gen.map3 (fun a b e -> FromNow(a, b, e)) anyNumber anyNumber anyEase ]

    match depth with
    | 0 -> leaf
    | _ ->
        let inner = expressionOf (depth - 1)

        let stretch = Gen.map2 (fun flow duration -> { StretchFlow = flow; StretchDuration = duration }) inner anyNumber

        Gen.frequency
            [ 3, leaf
              1, Gen.map2 (fun frequency amplitude -> Sine(frequency, amplitude)) inner anyNumber
              1, Gen.map2 (fun first second -> Add(first, second)) inner inner
              1, Gen.map2 (fun flow gain -> Modulated(flow, gain)) inner inner
              1, Gen.map2 (fun shape amount -> Scaled(shape, amount)) inner anyNumber
              1, Gen.map3 (fun low high flow -> Clamp(low, high, flow)) anyNumber anyNumber inner
              1, Gen.map2 (fun legs last -> Sequence(legs, last)) (Gen.choose (0, 3) |> Gen.bind (fun count -> Gen.listOfLength count stretch)) inner
              1, Gen.map3 (fun weight first second -> Morph(weight, first, second)) inner inner inner
              1, Gen.map2 (fun exponent octave -> TwoToThe(exponent, octave)) inner (Gen.frequency [ 3, Gen.elements [ Number.ofFloat 1200.0; Number.ofFloat 12.0; Number.ofFloat 1.0 ]; 1, anyNumber ]) ]
