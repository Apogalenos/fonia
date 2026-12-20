module Fonia.Patch.Tests.DrivenTuningTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

let private pitch = Patch.parameterPort "pitch" Frequency 440.0f

let private playedSine = Operators.sequence pitch (Patch.sine (key "s") Tuning.Driven)

/// <summary>
/// A driven node has one more source, the frequency, after the modulator of an operator: so a sine, a saw, a pulse and a triangle read one source and an operator two; a steady or a sweeping tuning adds none.
/// </summary>
[<Fact>]
let ``a driven tuning adds one source to the node`` () =
    let sweep = Tuning.Sweeping(lineBetween 0L 1.0 100L 2.0)

    for tuning, added in [ steady 440.0, 0; sweep, 0; Tuning.Driven, 1 ] do
        same added (Tuning.sources tuning)
        same added (Prim.arity (Prim.Sine(key "a", tuning)))
        same added (Prim.arity (Prim.Saw(key "a", tuning)))
        same added (Prim.arity (Prim.Triangle(key "a", tuning)))
        same added (Prim.arity (Prim.Pulse(key "a", 1000u, tuning)))
        same (1 + added) (Prim.arity (Prim.Operator(key "a", tuning, real32 1.0f)))

/// <summary>
/// A patch of a driven oscillator has the open inputs the sources make: one for a sine, two for an operator, the modulator first and the frequency second.
/// </summary>
[<Fact>]
let ``a driven oscillator patch has its sources as inputs`` () =
    same 1 (Patch.inputCount (Patch.sine (key "s") Tuning.Driven))
    same 1 (Patch.inputCount (Patch.saw (key "s") Tuning.Driven))
    same 1 (Patch.inputCount (Patch.triangle (key "s") Tuning.Driven))
    same 1 (Patch.inputCount (Patch.pulse (key "s") 0.25 Tuning.Driven))
    same 2 (Patch.inputCount (Patch.operator (key "s") Tuning.Driven 1.0f))
    same 0 (Patch.inputCount (Patch.sine (key "s") (steady 440.0)))
    same 1 (Patch.inputCount (Patch.operator (key "s") (steady 440.0) 1.0f))

/// <summary>
/// The hashes of three patches with driven tunings, made by the oracle's Python from the specification alone, are the code's.
/// </summary>
[<Fact>]
let ``patches with a driven tuning have the hashes the oracle's Python gives`` () =
    same "1a84d5293396735662d968f85cc059c586e7fe97c63f9d79df32daa92fb9b864" (PatchHash.hash (Patch.sine (key "s") Tuning.Driven))

    same
        "14168f6171c32499a776d3b8c73d18d285b20d8ccdeda7021aad23fa12ade9c4"
        (PatchHash.hash (Patch.operator (key "o") Tuning.Driven 3.7f))

    let wide =
        Operators.alongside
            (Operators.alongside (Patch.saw (key "w") Tuning.Driven) (Patch.pulse (key "p") (1000000000.0 / 4294967296.0) Tuning.Driven))
            (Patch.triangle (key "t") Tuning.Driven)

    same "0ba76bae71f7055263009046ee952dadbf7b5ee26d0c71e5ad8153b7e5d2f403" (PatchHash.hash wide)

/// <summary>
/// A driven tuning is another patch from the steady one at every oscillator, and prints as the word driven.
/// </summary>
[<Fact>]
let ``a driven tuning differs from the others and prints as driven`` () =
    let hashes =
        [ Patch.sine (key "s") Tuning.Driven
          Patch.sine (key "s") (steady 440.0)
          Patch.sine (key "s") (Tuning.Sweeping(lineBetween 0L 1.0 100L 2.0)) ]
        |> List.map PatchHash.hash

    same 3 (List.length (List.distinct hashes))
    same "patch inputs 1 outputs [1]\n0: input 0\n1: sine \"s\" driven <- 0" (Print.patch (Patch.sine (key "s") Tuning.Driven))

/// <summary>
/// A driven tuning holds no number of the patch: it has no reading to check and no line.
/// </summary>
[<Fact>]
let ``a driven tuning has no reading and no line`` () =
    for prim in [ Prim.Sine(key "a", Tuning.Driven); Prim.Operator(key "a", Tuning.Driven, real32 1.0f) ] do
        same [] (Parameter.lines prim)

    same [] (Parameter.readings (Prim.Sine(key "a", Tuning.Driven)))
    same 1 (List.length (Parameter.readings (Prim.Operator(key "a", Tuning.Driven, real32 1.0f))))

/// <summary>
/// A driven oscillator owns one phase word, like the steady one, and no ring.
/// </summary>
[<Fact>]
let ``a driven oscillator has the state of a steady one`` () =
    for tuning in [ Tuning.Driven; steady 440.0 ] do
        same 1 (List.length (Footprint.initialCells (Prim.Sine(key "a", tuning))))
        same 0 (Footprint.delaySamples (rateOf 48000) (Prim.Sine(key "a", tuning)))
        same true (Prim.ownsMemory (Prim.Saw(key "a", tuning)))

/// <summary>
/// Each driven oscillator compiles from a port to a step that names the slot of the frequency and the rate, the operator naming its modulator first.
/// </summary>
[<Fact>]
let ``the driven oscillators compile to their steps`` () =
    let plan = planOf (compiled playedSine)

    let found =
        Plan.steps plan
        |> List.choose (fun step ->
            match step with
            | Step.DrivenSine(rate, frequency, cell, output) -> Some(rate, frequency, cell, output)
            | _ -> None)

    match found with
    | [ rate, frequency, cell, output ] ->
        same (rateOf 48000) rate
        same 0 cell
        Assert.NotEqual(frequency, output)
    | other -> failwith $"expected one driven sine step: %A{other}"

    let kinds patch =
        Plan.steps (planOf (compiled patch))
        |> List.map (fun step ->
            match step with
            | Step.DrivenSaw _ -> "saw"
            | Step.DrivenPulse _ -> "pulse"
            | Step.DrivenTriangle _ -> "triangle"
            | Step.DrivenOperator _ -> "operator"
            | Step.DrivenSine _ -> "sine"
            | _ -> "")
        |> List.filter (fun name -> name <> "")

    same [ "saw" ] (kinds (Operators.sequence pitch (Patch.saw (key "w") Tuning.Driven)))
    same [ "triangle" ] (kinds (Operators.sequence pitch (Patch.triangle (key "w") Tuning.Driven)))
    same [ "pulse" ] (kinds (Operators.sequence pitch (Patch.pulse (key "w") 0.5 Tuning.Driven)))

    let duties =
        Plan.steps (planOf (compiled (Operators.sequence pitch (Patch.pulse (key "w") 0.5 Tuning.Driven))))
        |> List.choose (fun step ->
            match step with
            | Step.DrivenPulse(duty, _, _, _, _) -> Some duty
            | _ -> None)

    same [ Duty.create 0.5 |> Result.defaultValue (dutyOf 1u) ] duties

    let modulated =
        Operators.sequence (Operators.alongside (Patch.noise (NoiseKey.ofSeed 1UL 2UL)) pitch) (Patch.operator (key "o") Tuning.Driven 2.0f)

    same [ "operator" ] (kinds modulated)

    let slotsOf choose = Plan.steps (planOf (compiled modulated)) |> List.choose choose

    let noiseSlots =
        slotsOf (fun step ->
            match step with
            | Step.Noise(_, output) -> Some output
            | _ -> None)

    let portSlots =
        slotsOf (fun step ->
            match step with
            | Step.ParameterPort(_, output) -> Some output
            | _ -> None)

    let operatorSlots =
        slotsOf (fun step ->
            match step with
            | Step.DrivenOperator(_, index, modulator, frequency, _, _) -> Some(index, modulator, frequency)
            | _ -> None)

    match noiseSlots, portSlots, operatorSlots with
    | [ noise ], [ port ], [ index, modulator, frequency ] ->
        same 2.0f index
        same noise modulator
        same port frequency
    | other -> failwith $"expected one noise, one port and one driven operator step: %A{other}"

/// <summary>
/// A driven pulse with no duty is refused with the duty's fault, as a steady one is.
/// </summary>
[<Fact>]
let ``a driven pulse with no duty is refused`` () =
    let patch = Operators.sequence pitch (Patch.pulse (key "p") 0.0 Tuning.Driven)

    match faultsOf (compiled patch) with
    | [ DutyRefused(_, _) ] -> ()
    | other -> failwith $"expected the duty's fault alone: %A{other}"

/// <summary>
/// A driven oscillator with its frequency left open is refused as an open input, like any node with a source left open.
/// </summary>
[<Fact>]
let ``a driven oscillator without its frequency is refused as an open input`` () =
    same [ InputsOpen 1 ] (faultsOf (compiled (Patch.sine (key "s") Tuning.Driven)))

/// <summary>
/// The additive bank does not take a driven pitch: each driven partial is refused with its node and position, and the others pass.
/// </summary>
[<Fact>]
let ``a bank with a driven partial is refused`` () =
    let partial tuning =
        { PartialSpec.Tuning = tuning
          Loudness = Loudness.Constant(real32 0.5f)
          StartSteps = 0u }

    let bank = Patch.bank (key "b") [ partial (steady 440.0); partial Tuning.Driven; partial (steady 880.0); partial Tuning.Driven ]
    same [ DrivenPartialRefused(0, 1); DrivenPartialRefused(0, 3) ] (faultsOf (compiled bank))
    Assert.True((compiled (Patch.bank (key "b") [ partial (steady 440.0) ])).IsOk)

/// <summary>
/// A move cannot make a driven pitch sweep: its target is absent, as for a node with no steady frequency.
/// </summary>
[<Fact>]
let ``a move cannot sweep a driven oscillator`` () =
    let draft =
        { draftFor playedSine with
            Moves = [ { OfNode = 1; Target = SteadyFrequency; Line = lineBetween 0L 100.0 100L 200.0 } ] }

    same [ MoveTargetAbsent(0, 1, SteadyFrequency) ] (faultsOf (Compile.compile (specificationOf draft)))
