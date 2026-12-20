module Fonia.Flow.Tests.LawTests

open System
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

/// <summary>
/// The meaning of an expression at a time, in float64 and in the plainest form, for the forms that need no kernel:
/// constants, linear moves, sums, products, clamps, morphs and sequences. A morph at a weight of nought or one is exactly one side, so that its ends are the flows themselves, the sign of a zero included. A sequence reads each leg from its own start
/// and cuts it at its duration; a leg whose duration is not above zero lasts no time; the last flow goes on for ever.
/// </summary>
/// <param name="time">The seconds since the start.</param>
/// <param name="expression">The expression.</param>
/// <returns>The value.</returns>
let rec private meaning time expression =
    match expression with
    | Constant(Number.Number value) -> value
    | Move(Number.Number start, Number.Number finish, Number.Number duration, Linear) ->
        let progress = if time <= 0.0 then 0.0 elif time >= duration then 1.0 else time / duration
        start + (finish - start) * progress
    | Add(first, second) -> meaning time first + meaning time second
    | Modulated(flow, gain) -> meaning time flow * meaning time gain
    | Scaled(shape, Number.Number amount) -> meaning time shape * amount
    | Clamp(Number.Number low, Number.Number high, flow) -> max low (min high (meaning time flow))
    | Morph(weight, first, second) ->
        let share = meaning time weight
        if share = 0.0 then meaning time first
        elif share = 1.0 then meaning time second
        else meaning time first * (1.0 - share) + meaning time second * share
    | Sequence(legs, last) ->
        match legs with
        | [] -> meaning time last
        | leg :: rest ->
            let (Number.Number duration) = leg.StretchDuration

            if not (duration > 0.0) then meaning time (Sequence(rest, last))
            elif time < duration then meaning time leg.StretchFlow
            else meaning (time - duration) (Sequence(rest, last))
    | Move _ | Sine _ | FromNow _ | TwoToThe _ -> failwith "the meaning of this form is not in the plain evaluator"

let private dyadicValue = Gen.frequency [ 1, Gen.constant -0.0; 9, Gen.map (fun k -> float k / 8.0) (Gen.choose (-16, 16)) ]

let private dyadicDuration = Gen.elements [ 0.25; 0.5; 1.0; 2.0; 4.0 ]

let private times = [ 0.0; 0.125; 0.25; 0.5; 1.0; 1.5; 2.0; 3.0; 4.0; 5.5; 8.0; 100.0 ]

/// <summary>
/// An expression of constants and linear moves with values that are multiples of an eighth and durations that are
/// powers of two, joined by sums, sequences and morphs of weight nought or one: every operation on it is exact.
/// </summary>
/// <param name="depth">The greatest depth.</param>
/// <returns>The generator.</returns>
let rec private dyadicExpression depth =
    let leaf =
        Gen.oneof
            [ Gen.map (fun value -> Constant(n value)) dyadicValue
              Gen.map3 (fun a b d -> Move(n a, n b, n d, Linear)) dyadicValue dyadicValue dyadicDuration ]

    match depth with
    | 0 -> leaf
    | _ ->
        let inner = dyadicExpression (depth - 1)
        let leg = Gen.map2 (fun flow duration -> { StretchFlow = flow; StretchDuration = n duration }) inner (Gen.elements [ 0.0; -0.0; 0.25; 0.5; 1.0; 2.0; 4.0 ])

        Gen.frequency
            [ 2, leaf
              2, Gen.map2 (fun a b -> Add(a, b)) inner inner
              2, Gen.map2 (fun legs last -> Sequence(legs, last)) (Gen.choose (0, 3) |> Gen.bind (fun count -> Gen.listOfLength count leg)) inner
              1, Gen.map3 (fun weight a b -> Morph(Constant(n weight), a, b)) (Gen.elements [ 0.0; 1.0 ]) inner inner ]

/// <summary>
/// A sum is commutative at every time, and associative on values where the arithmetic is exact.
/// </summary>
[<Property>]
let ``a sum commutes and, on exact values, associates`` () =
    let three = Gen.map3 (fun a b c -> a, b, c) (dyadicExpression 2) (dyadicExpression 2) (dyadicExpression 2)

    Prop.forAll (Arb.fromGen three) (fun (a, b, c) ->
        times
        |> List.forall (fun time ->
            meaning time (Add(a, b)) = meaning time (Add(b, a))
            && meaning time (Add(Add(a, b), c)) = meaning time (Add(a, Add(b, c)))))

/// <summary>
/// With ordinary values the sum is not associative to the bit: the boundary of the law above, stated by cases.
/// </summary>
[<Fact>]
let ``with ordinary values the sum does not associate to the bit`` () =
    for a, b, c in [ 0.1, 0.2, 0.3; 1.0 / 3.0, 0.7, 440.0 ] do
        let left = Add(Add(Constant(n a), Constant(n b)), Constant(n c))
        let right = Add(Constant(n a), Add(Constant(n b), Constant(n c)))
        same false (meaning 0.0 left = meaning 0.0 right)
        same true (meaning 0.0 (Add(Constant(n a), Constant(n b))) = meaning 0.0 (Add(Constant(n b), Constant(n a))))

/// <summary>
/// The sequence maker is associative to the bit, whatever the numbers: a sequence of a sequence is the sequence of all
/// the legs, as an expression.
/// </summary>
[<Property>]
let ``a sequence of a sequence is the sequence of all the legs`` () =
    let gen = Gen.map3 (fun a b c -> a, b, c) anyFloat anyFloat anyFloat

    Prop.forAll (Arb.fromGen gen) (fun (first, second, third) ->
        let leg duration value = Flow.forSeconds (seconds duration) (Flow.constant (hertz value))
        let last = Flow.constant (hertz third)
        let whole = Flow.sequence [ leg first 1.0; leg second 2.0 ] last
        let nested = Flow.sequence [ leg first 1.0 ] (Flow.sequence [ leg second 2.0 ] last)
        let piped = leg first 1.0 |> Flow.andThen (leg second 2.0 |> Flow.andThen last)
        Flow.expression whole = Flow.expression nested && whole = nested && nested = piped)

/// <summary>
/// A leg of no duration, of either sign of zero, is the identity of a sequence to the bit: the flow that follows alone.
/// </summary>
[<Property>]
let ``a leg of no duration is the identity of a sequence`` () =
    Prop.forAll (Arb.fromGen (Gen.map2 (fun a b -> a, b) anyFloat anyFloat)) (fun (value, other) ->
        let following = Flow.constant (hertz other)
        let skipped = Flow.constant (hertz value) |> Flow.forSeconds (seconds 0.0)
        let skippedNegative = Flow.constant (hertz value) |> Flow.forSeconds (seconds -0.0)
        let real = Flow.constant (hertz value) |> Flow.forSeconds (seconds 1.0)
        Flow.sequence [ skipped ] following = following
        && Flow.sequence [ skippedNegative; skipped ] following = following
        && Flow.sequence [ skipped; real; skippedNegative ] following = Flow.sequence [ real ] following)

/// <summary>
/// A sequence a user cannot build (a sequence as the last flow, a leg of no duration, a leg that is itself a sequence)
/// means what its normal form means: the same value at every time. The normal form is itself, and normalising twice is
/// normalising once.
/// </summary>
[<Property>]
let ``a form that is not normal means what its normal form means`` () =
    Prop.forAll (Arb.fromGen (dyadicExpression 3)) (fun expression ->
        let normal = Sequences.normalise expression
        Sequences.normalise normal = normal && times |> List.forall (fun time -> meaning time expression = meaning time normal))

/// <summary>
/// The cut case by hand: a leg that is itself a sequence is cut at the leg's duration, and a flow after it is never
/// reached from inside the inner leg.
/// </summary>
[<Fact>]
let ``an inner leg is cut at the outer duration and the later flow is not reached`` () =
    let leg flow duration = { StretchFlow = flow; StretchDuration = n duration }
    let inner = Sequence([ leg (Constant(n 1.0)) 4.0 ], Constant(n 2.0))
    let cut = Sequence([ leg inner 2.0 ], Constant(n 3.0))
    same 1.0 (meaning 1.0 cut)
    same 3.0 (meaning 2.0 cut)
    same 3.0 (meaning 10.0 cut)
    same 3.0 (meaning 10.0 (Sequences.normalise cut))
    let neverEnds = Sequence([ leg (Constant(n 5.0)) infinity ], Constant(n 6.0))
    same 5.0 (meaning 1.0e300 neverEnds)

/// <summary>
/// A morph at nought is its first flow and at one its second, to the bit, the sign of a zero included.
/// </summary>
[<Property>]
let ``a morph at nought and at one is each side to the bit`` () =
    Prop.forAll (Arb.fromGen (Gen.map2 (fun a b -> a, b) (dyadicExpression 2) (dyadicExpression 2))) (fun (a, b) ->
        let bits = BitConverter.DoubleToUInt64Bits

        times
        |> List.forall (fun time ->
            bits (meaning time (Morph(Constant(n 0.0), a, b))) = bits (meaning time a)
            && bits (meaning time (Morph(Constant(n 1.0), a, b))) = bits (meaning time b)))
