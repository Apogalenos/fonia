module Fonia.Engine.Tests.SoundingTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Engine
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.SoundingSupport

let private threePorts =
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    product (product (Patch.parameterPort "c" Level 3.0f) (Patch.parameterPort "a" Level 1.0f)) (Patch.parameterPort "b" Level 2.0f)

let private noPort = Patch.constant 0.5f

/// <summary>
/// The value of a source at a clock given in samples.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private at source clock =
    ParameterSource.valueAt source (LanguagePrimitives.Int64WithMeasure clock)

/// <summary>
/// The value of an instance's gain at a clock given in samples.
/// </summary>
/// <param name="gain">The gain.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private levelOf gain clock =
    Sounding.levelAt gain (LanguagePrimitives.Int64WithMeasure clock)

/// <summary>
/// The values of a source at consecutive clocks from zero.
/// </summary>
/// <param name="count">The number of clocks.</param>
/// <param name="source">The source.</param>
/// <returns>The values.</returns>
let private valuesOf count source = Array.init count (int64 >> at source)

/// <summary>
/// The value of the line from one to nought by hand: the start value at its start, the end value at its end, the formula of the ramp in double between, narrowed once.
/// </summary>
/// <param name="startClock">The clock where it starts.</param>
/// <param name="length">The samples it lasts.</param>
/// <param name="clock">The clock asked.</param>
/// <returns>The value.</returns>
let private fallingAt startClock length clock =
    if clock <= startClock then 1.0f
    elif clock >= startClock + length then 0.0f
    else float32 (1.0 + ((0.0 - 1.0) * float (clock - startClock)) / float length)

/// <summary>
/// A start with no argument gives each port its default and the plan's order, whatever the order the ports were written in; the level is a constant one and the state the plan's first.
/// </summary>
[<Fact>]
let ``a start with no argument takes every default in the plan's order`` () =
    let plan = planOfPatch threePorts
    let sounding = startedOf plan []

    same [ 1.0f; 2.0f; 3.0f ] (Sounding.sources sounding |> List.map (fun source -> at source 0L))
    same [ 1.0f; 2.0f; 3.0f ] (Sounding.sources sounding |> List.map (fun source -> at source 100000L))
    same 1.0f (levelOf (Sounding.level sounding) 12345L)
    Assert.True(State.equal (initialOf plan) (Sounding.state sounding))
    same 0L (State.clock (Sounding.state sounding) / 1L<sample>)
    same (List.map _.PortName (Plan.ports plan)) [ "a"; "b"; "c" ]

/// <summary>
/// The arguments name the ports; those not named keep their default, and the sources stand in the plan's order and not in the order of the arguments.
/// </summary>
[<Fact>]
let ``arguments become constants for their ports and the others keep their defaults`` () =
    let sounding = startedOf (planOfPatch threePorts) [ "c", 30.0f; "a", -0.0f ]

    same [ -0.0f; 2.0f; 30.0f ] (Sounding.sources sounding |> List.map (fun source -> at source 7L))
    same [ BitConverter.SingleToUInt32Bits -0.0f; BitConverter.SingleToUInt32Bits 2.0f; BitConverter.SingleToUInt32Bits 30.0f ] (Sounding.sources sounding |> List.map (fun source -> BitConverter.SingleToUInt32Bits(at source 7L)))

    let only = startedOf (planOfPatch threePorts) [ "b", 5.0f ]
    same [ 1.0f; 5.0f; 3.0f ] (Sounding.sources only |> List.map (fun source -> at source 0L))

/// <summary>
/// A plan with no port starts with no argument and has no source.
/// </summary>
[<Fact>]
let ``a plan with no port has no source`` () =
    let sounding = startedOf (planOfPatch noPort) []
    same 0 (List.length (Sounding.sources sounding))

/// <summary>
/// An argument naming no port, or a value that is not finite, is refused with its facts, every refusal in the order of the names; a refused start makes nothing.
/// </summary>
[<Fact>]
let ``a start is refused for an unknown name and for a value that is not finite`` () =
    let plan = planOfPatch threePorts

    let refusals pairs =
        match Sounding.start plan (argumentsOf pairs) with
        | Ok _ -> Assert.Fail "a start was accepted that should have been refused"; []
        | Error found -> found

    same [ UnknownParameter(ParameterName "z") ] (refusals [ "z", 1.0f ])
    same [ ValueNotAllowed(ParameterName "a", Single.PositiveInfinity); UnknownParameter(ParameterName "z") ] (refusals [ "z", 1.0f; "a", Single.PositiveInfinity; "b", 1.0f ])
    same [ ValueNotAllowed(ParameterName "b", Single.NegativeInfinity) ] (refusals [ "b", Single.NegativeInfinity ])
    same [ UnknownParameter(ParameterName "") ] (refusals [ "", Single.NaN ])

    match refusals [ "c", Single.NaN ] with
    | [ ValueNotAllowed(ParameterName "c", value) ] -> Assert.True(Single.IsNaN value)
    | other -> Assert.Fail $"a not-a-number gave %A{other}"

    match Sounding.start (planOfPatch noPort) (argumentsOf [ "x", 1.0f ]) with
    | Error [ UnknownParameter(ParameterName "x") ] -> ()
    | other -> Assert.Fail $"an argument for a plan with no port gave %A{other |> Result.map (fun _ -> ())}"

/// <summary>
/// A set replaces a source from a clock, exactly: the old value before it, the new from it on, the other ports and the old sounding part untouched.
/// </summary>
[<Fact>]
let ``a set jumps at its clock of the instance and nothing else changes`` () =
    let before = startedOf (planOfPatch threePorts) []
    let after = setAt "b" 7.5f 10L before

    same [ 2.0f; 2.0f; 7.5f; 7.5f ] [ at (List.item 1 (Sounding.sources after)) 0L; at (List.item 1 (Sounding.sources after)) 9L; at (List.item 1 (Sounding.sources after)) 10L; at (List.item 1 (Sounding.sources after)) 99L ]
    same [ 1.0f; 3.0f ] [ at (List.item 0 (Sounding.sources after)) 50L; at (List.item 2 (Sounding.sources after)) 50L ]
    same [ 1.0f; 2.0f; 3.0f ] (Sounding.sources before |> List.map (fun source -> at source 50L))
    same 1.0f (levelOf (Sounding.level after) 50L)

/// <summary>
/// A ramp from a constant is a straight line by hand; a ramp from a running line starts at its value there and not at its target.
/// </summary>
[<Fact>]
let ``a ramp starts from the value the port has at its clock`` () =
    let sounding = startedOf (planOfPatch threePorts) [ "a", 1.0f ]
    let line = List.item 0 (Sounding.sources (rampAt "a" 5.0f 10L 4L sounding))
    same [ 1.0f; 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 5.0f ] (Array.map (at line) [| 0L; 10L; 11L; 12L; 13L; 14L; 40L |] |> List.ofArray)

    let rising = rampAt "a" 10.0f 0L 10L (startedOf (planOfPatch threePorts) [ "a", 0.0f ])
    let falling = List.item 0 (Sounding.sources (rampAt "a" 0.0f 5L 5L rising))
    same [ 5.0f; 4.0f; 3.0f; 2.0f; 1.0f; 0.0f; 0.0f ] (Array.map (at falling) [| 5L; 6L; 7L; 8L; 9L; 10L; 11L |] |> List.ofArray)

    let jumped = List.item 2 (Sounding.sources (rampAt "c" -4.0f 8L 0L sounding))
    same [ 3.0f; -4.0f ] [ at jumped 7L; at jumped 8L ]

/// <summary>
/// A set or a ramp that cannot be is refused with its facts: an unknown port, a value that is not finite, a clock before the instance's start, a duration below zero.
/// </summary>
[<Fact>]
let ``a change is refused with its facts and the sounding part stays as it was`` () =
    let sounding = startedOf (planOfPatch threePorts) []
    let name = ParameterName "a"

    same (Error(UnknownParameter(ParameterName "q")) |> Result.map ignore) (Sounding.set (ParameterName "q") 1.0f 0L<sample> sounding |> Result.map ignore)
    same (Error(ValueNotAllowed(name, Single.PositiveInfinity)) |> Result.map ignore) (Sounding.set name Single.PositiveInfinity 0L<sample> sounding |> Result.map ignore)
    same (Error(ValueNotAllowed(name, Single.NegativeInfinity)) |> Result.map ignore) (Sounding.ramp name Single.NegativeInfinity 0L<sample> 5L<sample> sounding |> Result.map ignore)
    same (Error(LineRefused(name, SampleBeforeClock -1L)) |> Result.map ignore) (Sounding.set name 1.0f -1L<sample> sounding |> Result.map ignore)
    same (Error(LineRefused(name, EndBeforeStart(10L, 9L))) |> Result.map ignore) (Sounding.ramp name 1.0f 10L<sample> -1L<sample> sounding |> Result.map ignore)

    match Sounding.set name Single.NaN 0L<sample> sounding with
    | Error(ValueNotAllowed(_, value)) -> Assert.True(Single.IsNaN value)
    | other -> Assert.Fail $"a not-a-number gave %A{other |> Result.map ignore}"

    same [ 1.0f; 2.0f; 3.0f ] (Sounding.sources sounding |> List.map (fun source -> at source 20L))

/// <summary>
/// The fade is the line from the level's value at its clock to nought, worked by hand: one until its clock, the straight line, nought from its end.
/// </summary>
[<Fact>]
let ``a fade is a line to nought from the level at its clock`` () =
    let faded = Sounding.level (fadeAt 100L 50L (startedOf (planOfPatch noPort) []))
    same (Array.init 200 (fun clock -> fallingAt 100 50 clock)) (Array.init 200 (int64 >> levelOf faded))
    same [ 1.0f; 0.5f; 0.0f ] [ levelOf faded 100L; levelOf faded 125L; levelOf faded 150L ]
    same 0.02f (levelOf faded 149L)

    let stepped = Sounding.level (fadeAt 7L 0L (startedOf (planOfPatch noPort) []))
    same [ 1.0f; 1.0f; 0.0f; 0.0f ] [ levelOf stepped 5L; levelOf stepped 6L; levelOf stepped 7L; levelOf stepped 8L ]

/// <summary>
/// A second fade begins from the value the first has at that clock and not from the first's target.
/// </summary>
[<Fact>]
let ``a fade begun during a fade starts from the level's current value`` () =
    let twice = Sounding.level (fadeAt 120L 10L (fadeAt 100L 50L (startedOf (planOfPatch noPort) [])))
    let atChange = fallingAt 100 50 120

    same atChange (levelOf twice 120L)
    same [ 0.0f; 0.0f ] [ levelOf twice 130L; levelOf twice 1000L ]
    same (float32 (float atChange + ((0.0 - float atChange) * 5.0) / 10.0)) (levelOf twice 125L)

/// <summary>
/// A fade that cannot be is refused with the maker's fact, and the level stays.
/// </summary>
[<Fact>]
let ``a fade is refused for a clock before the start and for a duration below zero`` () =
    let sounding = startedOf (planOfPatch noPort) []
    same (Error(FadeRefused(SampleBeforeClock -3L)) |> Result.map ignore) (Sounding.fade -3L<sample> 5L<sample> sounding |> Result.map ignore)
    same (Error(FadeRefused(EndBeforeStart(8L, 7L))) |> Result.map ignore) (Sounding.fade 8L<sample> -1L<sample> sounding |> Result.map ignore)
    same 1.0f (levelOf (Sounding.level sounding) 9L)
