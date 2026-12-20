module Fonia.Engine.Tests.LayeredSourceTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Flow
open Fonia.Engine

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A flow of one constant value, ready to be a source at the clock zero.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The flow source.</returns>
let private constantFlow value =
    match Plan.compile (SampleRate.create 48000 |> Result.defaultWith (fun _ -> failwith "rate")) (Constant(Number.ofFloat value)) with
    | Ok plan -> { FlowPlan = plan; FlowStart = 0L<sample> }
    | Error fault -> failwith $"a plan of the test is refused: %A{fault}"

let private line =
    match Ramp.create 0L<sample> 1.0 10L<sample> 2.0 with
    | Ok ramp -> ParameterSource.Line ramp
    | Error fault -> failwith $"a ramp of the test is refused: %A{fault}"

/// <summary>
/// The names of the modulations of a source, in the order it holds them.
/// </summary>
/// <param name="source">The source.</param>
/// <returns>The names as text.</returns>
let private namesOf source =
    ParameterSource.modulationsOf source |> List.map (fun (LayerName text, _) -> text)

/// <summary>
/// A base with no modulation is the base itself.
/// </summary>
[<Fact>]
let ``a base with no modulation is the base alone`` () =
    same (Ok line) (ParameterSource.layered line [])
    same (Ok(ParameterSource.Constant 0.5f)) (ParameterSource.layered (ParameterSource.Constant 0.5f) [])

/// <summary>
/// One modulation makes a layered source that holds it.
/// </summary>
[<Fact>]
let ``one modulation is held by the layered source`` () =
    match ParameterSource.layered line [ LayerName "vibrato", constantFlow 0.25 ] with
    | Ok source -> same [ "vibrato" ] (namesOf source)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// Two modulations of one name are refused with the name.
/// </summary>
[<Fact>]
let ``two modulations of one name are refused with the name`` () =
    let both = [ LayerName "a", constantFlow 0.25; LayerName "a", constantFlow 0.5 ]
    same (Error(LayerNameRepeated(LayerName "a"))) (ParameterSource.layered line both)

/// <summary>
/// Unsorted modulations are held in the order of their names, by ordinal comparison.
/// </summary>
[<Fact>]
let ``unsorted modulations are held in the order of their names`` () =
    let given = [ "b"; "a"; "B"; "aa" ] |> List.map (fun text -> LayerName text, constantFlow 0.25)

    match ParameterSource.layered line given with
    | Ok source -> same [ "B"; "a"; "aa"; "b" ] (namesOf source)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// A base that is itself layered is refused, whatever the modulations, even none.
/// </summary>
[<Fact>]
let ``a layered base is refused`` () =
    match ParameterSource.layered line [ LayerName "a", constantFlow 0.25 ] with
    | Ok layered ->
        same (Error BaseAlreadyLayered) (ParameterSource.layered layered [ LayerName "b", constantFlow 0.5 ])
        same (Error BaseAlreadyLayered) (ParameterSource.layered layered [])
        same (Error BaseAlreadyLayered) (ParameterSource.layered layered [ LayerName "a", constantFlow 0.5; LayerName "a", constantFlow 0.5 ])
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// Whatever the names and their order, the maker gives them sorted and distinct, or refuses the first name that is there twice, and its value is the base plus each modulation in the order of the names.
/// </summary>
[<Property(MaxTest = 300)>]
let ``the maker keeps the names sorted and distinct whatever the input`` () =
    let names = Gen.elements [ "a"; "b"; "c"; "A"; "ab" ]
    let generated = Gen.listOf (Gen.map (fun text -> text, 0.25) names)

    Prop.forAll (Arb.fromGen generated) (fun input ->
        let given = input |> List.map (fun (text, value) -> LayerName text, constantFlow value)
        let texts = List.map fst input

        match ParameterSource.layered line given, texts with
        | Ok source, [] -> source = line
        | Ok source, _ -> namesOf source = List.sort texts && List.distinct texts = texts
        | Error(LayerNameRepeated(LayerName text)), _ -> List.countBy id texts |> List.exists (fun (held, count) -> held = text && count > 1)
        | Error BaseAlreadyLayered, _ -> false)
