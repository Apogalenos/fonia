module Fonia.Flow.Tests.ClassificationTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.ExpressionGenerators

/// <summary>
/// The number of a float64 as the expression holds it, written out by hand.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

let private still = Constant(n 1.0)

let private moving = Move(n 0.0, n 1.0, n 1.0, Linear)

/// <summary>
/// A leg of one second.
/// </summary>
/// <param name="flow">The flow.</param>
/// <returns>The leg.</returns>
let private legOf flow = { StretchFlow = flow; StretchDuration = n 1.0 }

/// <summary>
/// Cases built by hand: what is class static, static on each leg, and moving.
/// </summary>
[<Fact>]
let ``each form of flow has the class built by hand`` () =
    let cases =
        [ still, Static
          moving, Moving
          FromNow(n 1.0, n 1.0, Linear), Moving
          Sine(Constant(n 1.0), n 1.0), Moving
          Add(still, still), Static
          Add(still, moving), Moving
          Scaled(still, n 2.0), Static
          Scaled(Sine(Constant(n 1.0), n 1.0), n 2.0), Moving
          Modulated(still, still), Static
          Modulated(still, moving), Moving
          Clamp(n 0.0, n 1.0, still), Static
          Clamp(n 0.0, n 1.0, moving), Moving
          Morph(still, still, still), Static
          Morph(still, moving, still), Moving
          Morph(moving, still, still), Moving
          Sequence([], still), Static
          Sequence([ legOf still ], still), StaticByLeg
          Sequence([ legOf still; legOf (Add(still, still)) ], still), StaticByLeg
          Sequence([ legOf moving ], still), Moving
          Sequence([ legOf still ], moving), Moving
          Sequence([ legOf (Sequence([ legOf still ], still)) ], still), StaticByLeg
          Add(Sequence([ legOf still ], still), still), StaticByLeg
          Add(Sequence([ legOf still ], still), Sequence([ legOf still ], still)), StaticByLeg
          Add(Sequence([ legOf still ], still), moving), Moving
          Clamp(n 0.0, n 1.0, Sequence([ legOf still ], still)), StaticByLeg
          TwoToThe(still, n 1200.0), Static
          TwoToThe(moving, n 1200.0), Moving
          TwoToThe(Sequence([ legOf still ], still), n 12.0), StaticByLeg
          Add(TwoToThe(still, n 1.0), moving), Moving ]

    for expression, expected in cases do
        same (expected, expression) (Classification.classify expression, expression)

/// <summary>
/// Whether a move, a sine or a from-now is anywhere in an expression, by a reading independent of the classifier.
/// </summary>
/// <param name="expression">The expression.</param>
/// <returns>True when one is.</returns>
let rec private containsMotion expression =
    match expression with
    | Move _ | FromNow _ | Sine _ -> true
    | Constant _ -> false
    | Add(first, second) | Modulated(first, second) -> containsMotion first || containsMotion second
    | Scaled(flow, _) | Clamp(_, _, flow) | TwoToThe(flow, _) -> containsMotion flow
    | Morph(weight, first, second) -> containsMotion weight || containsMotion first || containsMotion second
    | Sequence(legs, last) -> List.exists (fun leg -> containsMotion leg.StretchFlow) legs || containsMotion last

/// <summary>
/// Whether a sequence with at least one leg is anywhere in an expression.
/// </summary>
/// <param name="expression">The expression.</param>
/// <returns>True when one is.</returns>
let rec private containsLeg expression =
    match expression with
    | Move _ | FromNow _ | Constant _ -> false
    | Sine(frequency, _) -> containsLeg frequency
    | Add(first, second) | Modulated(first, second) -> containsLeg first || containsLeg second
    | Scaled(flow, _) | Clamp(_, _, flow) | TwoToThe(flow, _) -> containsLeg flow
    | Morph(weight, first, second) -> containsLeg weight || containsLeg first || containsLeg second
    | Sequence(legs, last) -> not (List.isEmpty legs) || containsLeg last

/// <summary>
/// For any expression: it is moving exactly when a move, a sine or a from-now is in it; otherwise it is static on each
/// leg exactly when a leg is in it, and static when there is none. The values do not matter.
/// </summary>
[<Property>]
let ``the class follows the nodes in the expression and no value`` () =
    Prop.forAll (Arb.fromGen (Gen.sized (fun size -> expressionOf (min size 4)))) (fun expression ->
        let expected =
            if containsMotion expression then Moving
            elif containsLeg expression then StaticByLeg
            else Static

        Classification.classify expression = expected)

/// <summary>
/// A move from a value to the same value is still a moving flow: the class is by structure, and no value is looked at.
/// </summary>
[<Fact>]
let ``a move to its own start is still moving`` () =
    same Moving (Classification.classify (Move(n 3.0, n 3.0, n 1.0, Linear)))
    same Moving (Classification.classify (Move(n nan, n nan, n 0.0, Smooth)))
