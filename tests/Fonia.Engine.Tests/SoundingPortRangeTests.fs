module Fonia.Engine.Tests.SoundingPortRangeTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Synth
open Fonia.Engine
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.SoundingSupport

let private pitchName = ParameterName "pitch"

let private levelName = ParameterName "x"

let private pitchPlan = planOfPatch (Synth.parameter "pitch" Frequency 440.0)

let private levelPlan = planOfPatch (Synth.parameter "x" Level 1.0)

/// <summary>
/// The refusal each of the three entry points gives for a value of a port, or nothing when it is admitted.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="plan">The plan of the port.</param>
/// <param name="value">The value.</param>
/// <returns>The refusal of a start, of a set and of a ramp, in that order, each as an option.</returns>
let private refusalsOf name plan value =
    let start =
        match Sounding.start plan (Map.ofList [ name, value ]) with
        | Ok _ -> None
        | Error refusals -> Some refusals

    let sounding = startedOf plan []

    let set =
        match Sounding.set name value 10L<sample> sounding with
        | Ok _ -> None
        | Error refusal -> Some refusal

    let ramp =
        match Sounding.ramp name value 10L<sample> 100L<sample> sounding with
        | Ok _ -> None
        | Error refusal -> Some refusal

    start, set, ramp

/// <summary>
/// Fails the test when a value is not refused by each entry point with the typed refusal.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="plan">The plan of the port.</param>
/// <param name="value">The value.</param>
let private refusedEverywhere name plan value =
    let start, set, ramp = refusalsOf name plan value
    let expected = ValueNotAllowed(name, value)

    match start with
    | Some [ refusal ] when refusal = expected -> ()
    | other -> Assert.Fail $"start of {value}: expected {expected}, got %A{other}"

    match set with
    | Some refusal when refusal = expected -> ()
    | other -> Assert.Fail $"set of {value}: expected {expected}, got %A{other}"

    match ramp with
    | Some refusal when refusal = expected -> ()
    | other -> Assert.Fail $"ramp of {value}: expected {expected}, got %A{other}"

/// <summary>
/// Fails the test when a value is refused by any entry point.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="plan">The plan of the port.</param>
/// <param name="value">The value.</param>
let private admittedEverywhere name plan value =
    match refusalsOf name plan value with
    | None, None, None -> ()
    | other -> Assert.Fail $"{value} must be admitted: %A{other}"

/// <summary>
/// A frequency port refuses, at a start, a set and a ramp, a value above or below the range of its role at the rate, and admits the exact ends.
/// </summary>
[<Fact>]
let ``a frequency port is held to half the rate at all three entry points`` () =
    for edge in [ 24000.0f; -24000.0f ] do
        admittedEverywhere pitchName pitchPlan edge

    for outside in [ MathF.BitIncrement 24000.0f; MathF.BitDecrement -24000.0f; 24001.0f; -30000.0f; 1.0e9f ] do
        refusedEverywhere pitchName pitchPlan outside

    for inside in [ MathF.BitDecrement 24000.0f; MathF.BitIncrement -24000.0f; 0.0f; -0.0f; 440.0f ] do
        admittedEverywhere pitchName pitchPlan inside

/// <summary>
/// The range of a frequency port is half of the plan's own rate, whatever it is.
/// </summary>
[<Fact>]
let ``the range of a frequency port is half of the rate of the plan`` () =
    let plan = planOf (Compile.compile (specificationOf { draftFor (Synth.parameter "pitch" Frequency 440.0) with RateHertz = 44100 }))
    admittedEverywhere pitchName plan 22050.0f
    admittedEverywhere pitchName plan -22050.0f
    refusedEverywhere pitchName plan (MathF.BitIncrement 22050.0f)
    refusedEverywhere pitchName plan 23000.0f

/// <summary>
/// A level port admits every finite single-precision value, the exact ends included, and refuses an infinity and a not-a-number.
/// </summary>
[<Fact>]
let ``a level port admits the finite values to the ends and refuses infinities and not-a-number`` () =
    for edge in [ Single.MaxValue; -Single.MaxValue; 0.0f; -0.0f; 1.0e-45f ] do
        admittedEverywhere levelName levelPlan edge

    for outside in [ Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ] do
        let start, set, ramp = refusalsOf levelName levelPlan outside
        Assert.True(start.IsSome && set.IsSome && ramp.IsSome, $"{outside} must be refused everywhere")

/// <summary>
/// An infinity and a not-a-number are refused by a frequency port as well.
/// </summary>
[<Fact>]
let ``a frequency port refuses infinities and not-a-number`` () =
    for outside in [ Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ] do
        let start, set, ramp = refusalsOf pitchName pitchPlan outside
        Assert.True(start.IsSome && set.IsSome && ramp.IsSome, $"{outside} must be refused everywhere")

/// <summary>
/// A refused set or ramp leaves the sounding part as it was, and a refused start names every refusal in the order of the names.
/// </summary>
[<Fact>]
let ``a refusal changes nothing and a start names every value refused`` () =
    let sounding = startedOf pitchPlan [ "pitch", 1000.0f ]

    match Sounding.ramp pitchName 30000.0f 5L<sample> 50L<sample> sounding with
    | Ok _ -> Assert.Fail "a ramp out of range was accepted"
    | Error _ -> same [ 1000.0f ] (Sounding.sources sounding |> List.map (fun source -> ParameterSource.valueAt source 100L<sample>))

    let plan = planOfPatch (Operators.sequence (Operators.alongside (Synth.parameter "a" Frequency 1.0) (Synth.parameter "b" Frequency 1.0)) Patch.multiply)

    match Sounding.start plan (argumentsOf [ "a", 25000.0f; "b", -25000.0f ]) with
    | Error refusals -> same [ ValueNotAllowed(ParameterName "a", 25000.0f); ValueNotAllowed(ParameterName "b", -25000.0f) ] refusals
    | Ok _ -> Assert.Fail "a start out of range was accepted"

let private startsAndCuts =
    [ 0L, []
      7L, [ 4096 ]
      100003L, [ 1000; 2000; 3000 ]
      3L, [ 129; 258 ]
      5L, [ 127; 254; 381 ] ]

/// <summary>
/// The samples the render of phase 3 gives for a held sine at a frequency, at 48000 hertz.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="hertz">The frequency.</param>
/// <returns>The first output.</returns>
let private heldSine length hertz =
    match Render.inBlocks 4096 (specificationOf { draftFor (Synth.sine (Synth.hertz hertz)) with LengthSamples = length }) with
    | Error fault -> failwith $"a render of the test is refused: %A{fault}"
    | Ok rendering ->
        match Rendering.output 0 rendering with
        | Some samples -> samples.ToArray()
        | None -> failwith "a render of the test has no output"

/// <summary>
/// An instance whose pitch is a port renders the steady sine of that pitch from its own sample zero, bit for bit, at several start samples and cuts.
/// </summary>
[<Fact>]
let ``a pitch that is a port renders the steady sine from the instance's own zero in any cut`` () =
    let plan = planOfPatch (Synth.parameter "pitch" Frequency 440.0 |> Synth.sineAt)

    for hertz in [ 440.0f; 1234.5f; 24000.0f; -310.25f ] do
        let expected = heldSine 4500L (float hertz)

        for startedAt, cuts in startsAndCuts do
            let played = play startedAt [] cuts 4500 (startedOf plan [ "pitch", hertz ])
            same (patternsOf expected) (patternsOf played.First)

/// <summary>
/// An instance whose pitch is a port and which ramps from a hundred to twenty thousand hertz renders the driven sine of the independent Python for that ramp, by its hash, at any start sample and cut.
/// </summary>
[<Fact>]
let ``a pitch ramped through a port gives the stored hash of the driven sine`` () =
    let draft = { draftFor (Synth.parameter "pitch" Frequency 100.0 |> Synth.sineAt) with RateHertz = 44101 }
    let plan = planOf (Compile.compile (specificationOf draft))

    for startedAt, cuts in startsAndCuts do
        let changes = [ 0L, rampAt "pitch" 20000.0f 0 1027 ]
        let played = play startedAt changes (List.filter (fun cut -> cut < 1027) cuts) 1027 (startedOf plan [ "pitch", 100.0f ])
        same (storedText "driven-sine-port-ramp.sha256") (hashOf played.First)
