module Fonia.Flow.Tests.FlowTests

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Tests
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport

/// <summary>
/// The number of a float64 as the expression holds it, written out by hand.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

let private special = [ nan; infinity; -infinity; 0.0; -0.0; 1.0; -1.0; 250.0; 1.2e-300; Double.MaxValue ]

let private anyFloat =
    Gen.frequency
        [ 1, Gen.elements special
          3, Gen.map2 (fun high sign -> BitConverter.UInt64BitsToDouble(uint64 high * 2UL + (if sign then 1UL else 0UL))) (Gen.choose (0, Int32.MaxValue)) (Gen.elements [ true; false ]) ]

/// <summary>
/// The example of the brief: a move of the cutoff with a slow vibrato added to it.
/// </summary>
/// <returns>The flow in hertz.</returns>
let private example () =
    Flow.between (hertz 250.0) (hertz 5000.0) (seconds 1.2) Ease.smooth
    |> Flow.add (Flow.sine (hertz 0.25) |> Flow.scale (hertz 120.0))

/// <summary>
/// The example is the expression written out by hand: a piped add takes the piped flow second, so the sum is a sine of a steady frequency scaled to 120 hertz, plus a move.
/// </summary>
[<Fact>]
let ``the example of the brief is the expression built by hand`` () =
    let expected =
        Add(Scaled(Sine(Constant(n 0.25), n 1.0), n 120.0), Move(n 250.0, n 5000.0, n 1.2, Smooth))

    same expected (Flow.expression (example ()))
    let (Flow.Flow viaPattern) = example ()
    same expected viaPattern

/// <summary>
/// Each maker gives the expression the ADR's rule 1 names for it, with durations in seconds as the number of seconds.
/// </summary>
[<Fact>]
let ``each maker gives the expression built by hand`` () =
    let one = Flow.constant (hertz 3.0)
    let two = Flow.constant (hertz 4.0)
    let weight = Flow.sine (hertz 1.0)
    let sineExpression = Sine(Constant(n 1.0), n 1.0)
    same (Constant(n 3.0)) (Flow.expression one)
    same (Move(n 1.0, n 2.0, n 0.5, Linear)) (Flow.expression (Flow.between (hertz 1.0) (hertz 2.0) (seconds 0.5) Ease.linear))
    same sineExpression (Flow.expression weight)
    same (Sine(Constant(n 3.0), n 1.0)) (Flow.expression (Flow.sineOf one))
    same (Add(Constant(n 3.0), Constant(n 4.0))) (Flow.expression (Flow.add one two))
    same (Modulated(Constant(n 3.0), sineExpression)) (Flow.expression (Flow.modulate weight one))
    same (Scaled(sineExpression, n 7.0)) (Flow.expression (Flow.scale (hertz 7.0) weight))
    same (Clamp(n 1.0, n 2.0, Constant(n 3.0))) (Flow.expression (Flow.clamp (hertz 1.0) (hertz 2.0) one))
    same (Sequence([ { StretchFlow = Constant(n 3.0); StretchDuration = n 2.0 } ], Constant(n 4.0))) (Flow.expression (one |> Flow.forSeconds (seconds 2.0) |> Flow.andThen two))
    same (Morph(sineExpression, Constant(n 3.0), Constant(n 4.0))) (Flow.expression (Flow.morph weight one two))
    same (FromNow(n 9.0, n 0.25, Smooth)) (Flow.expression (Flow.fromNow (hertz 9.0) (seconds 0.25) Ease.smooth))

/// <summary>
/// Flows compare by bits: plus and minus zero are different flows, a not-a-number equals itself, two flows of one
/// expression are equal and hash alike.
/// </summary>
[<Fact>]
let ``equality of flows is bitwise on the expression`` () =
    same true (Flow.constant (hertz nan) = Flow.constant (hertz nan))
    same false (Flow.constant (hertz 0.0) = Flow.constant (hertz -0.0))
    same false (Flow.constant (hertz 1.0) = Flow.constant (hertz 2.0))
    same true (Flow.constant (hertz infinity) = Flow.constant (hertz infinity))
    same false (Flow.constant (hertz infinity) = Flow.constant (hertz -infinity))
    same true (example () = example ())
    same (hash (example ())) (hash (example ()))

/// <summary>
/// Whatever floats the makers are given, not a number and the infinities included, two builds of one expression give
/// equal flows with equal hashes, and one build is equal to itself.
/// </summary>
[<Property>]
let ``equal expressions give equal flows whatever the arguments of the makers were`` () =
    Prop.forAll (Arb.fromGen (Gen.map3 (fun a b c -> a, b, c) anyFloat anyFloat anyFloat)) (fun (a, b, c) ->
        let direct = Flow.scale (hertz a) (Flow.sine (hertz b)) |> Flow.add (Flow.between (hertz c) (hertz a) (seconds b) Ease.smooth)
        let indirect = Flow.scale (hertz a) (Flow.sineOf (Flow.constant (hertz b))) |> Flow.add (Flow.between (hertz c) (hertz a) (seconds b) Ease.smooth)
        direct = direct && direct = indirect && hash direct = hash indirect)

/// <summary>
/// Two flows of different expressions are different, however alike the floats: a flow of one value and the same value as
/// the start of a move.
/// </summary>
[<Property>]
let ``different expressions give different flows`` () =
    Prop.forAll (Arb.fromGen anyFloat) (fun a ->
        Flow.constant (hertz a) <> Flow.between (hertz a) (hertz a) (seconds 1.0) Ease.linear
        && Flow.expression (Flow.constant (hertz a)) <> Flow.expression (Flow.fromNow (hertz a) (seconds 1.0) Ease.linear))

/// <summary>
/// Runs a script of the fsharp interpreter against the built assemblies and gives its exit code and its output.
/// </summary>
/// <param name="script">The name of a script copied beside the test assembly.</param>
/// <returns>The exit code and the standard output and error.</returns>
let private interpret script =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(directory, "negative", script)
    let arguments = $"fsi --quiet --lib:\"{directory}\" \"{path}\""

    ChildRun.run script "dotnet" arguments directory [] 120

/// <summary>
/// The ten mistakes of unit, each alone in a script, are each refused by the compiler with a type mismatch, and a
/// refusal is for the unit: a later change to the typed layer cannot accept one without this failing.
/// </summary>
/// <remarks>
/// The interpreter reports the first error of a script only, so each line of mistakes.fsx is run on its own after the
/// header of four lines.
/// </remarks>
[<Fact>]
let ``each mistake of unit is refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "mistakes.fsx"))
    let header = lines |> Array.take 4
    let mistakes = lines |> Array.skip 4 |> Array.filter (fun line -> line.StartsWith "let ")
    same 10 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        same (true, true) (code <> 0, output.Contains "error FS0001"))

/// <summary>
/// The same lines with the units right are accepted and run: the mistakes are refused for their units and for
/// nothing else.
/// </summary>
[<Fact>]
let ``the same lines with the units right are accepted`` () =
    let code, output = interpret "accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
