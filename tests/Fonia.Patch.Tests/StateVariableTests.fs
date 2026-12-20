module Fonia.Patch.Tests.StateVariableTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// The bytes of an unsigned 32-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The four bytes.</returns>
let private word value =
    [ value + 0u &&& 0xFFu; (value + 0u >>> 8) &&& 0xFFu; (value + 0u >>> 16) &&& 0xFFu; (value + 0u >>> 24) &&& 0xFFu ]
    |> List.map byte

/// <summary>
/// The bytes of an unsigned 64-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The eight bytes.</returns>
let private double value = List.init 8 (fun index -> byte (value + 0UL >>> (8 * index)))

let private keyS = word 1u @ [ 0x73uy; 0uy ] @ word 0u

/// <summary>
/// A state-variable filter node under the key s.
/// </summary>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <returns>The primitive.</returns>
let private filterOf output quality = Prim.StateVariableFilter(key "s", output, real64 quality)

let private lowpass = filterOf LowPassOutput 0.7

let private noiseKey = NoiseKey.ofSeed 1UL 2UL

/// <summary>
/// The patch of a filter over a noise and a constant cut-off, in the order the table settles: the constant, the noise, the filter.
/// </summary>
/// <param name="prim">The filter.</param>
/// <param name="cutOff">The constant cut-off.</param>
/// <returns>The patch.</returns>
let private overConstant prim cutOff =
    settled
        { Draft.Inputs = 0
          Outputs = [ 2 ]
          Nodes = [ node (Prim.Constant(real32 cutOff)) []; node (Prim.Noise noiseKey) []; node prim [ 1; 0 ] ] }

/// <summary>
/// The patch of a filter over a noise and a cut-off that is a ramp.
/// </summary>
/// <param name="prim">The filter.</param>
/// <returns>The patch.</returns>
let private overRamp prim =
    settled
        { Draft.Inputs = 0
          Outputs = [ 2 ]
          Nodes = [ node (Prim.Noise noiseKey) []; node (Prim.Ramp(lineOf 0.1 0.2)) []; node prim [ 0; 1 ] ] }

/// <summary>
/// The faults a patch is refused with, which it must be.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The faults.</returns>
let private refused patch = faultsOf (compiled patch)

/// <summary>
/// The patch of one filter over as many inputs as it has sources.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>The patch.</returns>
let private alone prim =
    settled
        { Draft.Inputs = 2
          Outputs = [ 2 ]
          Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node prim [ 0; 1 ] ] }

/// <summary>
/// The filter reads two signals, the one it filters and then its cut-off, owns memory under its key, reads no port and is at audio rate.
/// </summary>
[<Fact>]
let ``the state-variable filter reads a signal and a cut-off and owns a memory`` () =
    same 2 (Prim.arity lowpass)
    same true (Prim.ownsMemory lowpass)
    same (Some(key "s")) (Prim.keyOf lowpass)
    same (filterOf LowPassOutput 0.7 |> Prim.withKey (key "t")) (Prim.StateVariableFilter(key "t", LowPassOutput, real64 0.7))
    same None (Prim.portOf lowpass)
    same [ false; false ] ([ 0; 1 ] |> List.map (fun position -> Prim.readsPastAt position lowpass))
    same false (Prim.readsPast lowpass)

    match lowpass with
    | Prim.AudioRate -> ()
    | Prim.ConstantRate
    | Prim.RampRate -> Assert.Fail "the filter is not at audio rate"

/// <summary>
/// The builder makes one node over two inputs, the signal first and the cut-off second, and a filter is never shared: two on the same sources stay two, and the second copy of a name gets the next copy number.
/// </summary>
[<Fact>]
let ``the builder makes one node over two inputs and the filter is never shared`` () =
    let built = Patch.stateVariableFilter (key "s") BandPassOutput 3.0
    same 2 (Patch.inputCount built)
    same [ 2 ] (Patch.outputs built)
    let last = Patch.nodes built |> List.last
    same (Prim.StateVariableFilter(key "s", BandPassOutput, real64 3.0)) last.Prim
    same [ 0; 1 ] last.Sources

    let both = Operators.alongside built built
    same [ key "s"; NodeKey.nextCopy (key "s") ] (Patch.nodes both |> List.choose (fun each -> Prim.keyOf each.Prim))

    let twice =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2; 3 ]
              Nodes =
                [ node (Prim.Constant(real32 0.25f)) []
                  node (Prim.Noise noiseKey) []
                  node lowpass [ 1; 0 ]
                  node (Prim.StateVariableFilter(key "t", LowPassOutput, real64 0.7)) [ 1; 0 ] ] }

    same 4 (List.length (Patch.nodes twice))

/// <summary>
/// A node's bytes are tag 28, the key, the output as a byte (0 low-pass, 1 band-pass, 2 high-pass), the quality as eight bytes, then the two sources.
/// </summary>
[<Fact>]
let ``the filter encodes byte for byte as the specification says`` () =
    let header = [ 0x46uy; 0x4Fuy; 0x4Euy; 0x49uy; 0x41uy; 0x50uy; 0x41uy; 0x54uy ] @ word 2u
    let input port = [ 0uy ] @ word port @ word 0u

    for output, code, quality, pattern in
        [ LowPassOutput, 0uy, 0.7, 0x3FE6666666666666UL
          BandPassOutput, 1uy, 3.0, 0x4008000000000000UL
          HighPassOutput, 2uy, 0.001, 0x3F50624DD2F1A9FCUL ] do
        let bytes = [ 28uy ] @ keyS @ [ code ] @ double pattern @ word 2u @ word 0u @ word 1u
        let expected = header @ word 2u @ word 3u @ input 0u @ input 1u @ bytes @ word 1u @ word 2u
        same (List.toArray expected) (PatchHash.encode (alone (filterOf output quality)))

/// <summary>
/// The hashes of the two patches that draw tag 28 are the ones the independent script writes from the specification.
/// </summary>
[<Fact>]
let ``the hashes of the patches with the filter are the stored ones`` () =
    let three =
        settled
            { Draft.Inputs = 0
              Outputs = [ 4 ]
              Nodes =
                [ node (Prim.Constant(real32 0.125f)) []
                  node (Prim.Noise(NoiseKey.ofSeed 3UL 4UL)) []
                  node (Prim.StateVariableFilter(key "a", LowPassOutput, real64 0.5)) [ 1; 0 ]
                  node (Prim.StateVariableFilter(key "b", BandPassOutput, real64 1000.0)) [ 2; 0 ]
                  node (Prim.StateVariableFilter(key "c", HighPassOutput, real64 0.001)) [ 3; 0 ] ] }

    same "e26196e6cba4f52becb03df7bedcfefa4f03bc5be1ebfba36f1764a04db527ac" (PatchHash.hash (overConstant lowpass 0.25f))
    same "6898cd3e98f8b7a728ee12fef391218eaaeb8fbfc2bd11f40e73f8400cab7490" (PatchHash.hash three)

/// <summary>
/// Changing the key, the output or the quality changes the hash, and no two of the variants meet.
/// </summary>
[<Fact>]
let ``changing one field of the filter changes the hash`` () =
    let variants =
        [ Prim.StateVariableFilter(key "s", LowPassOutput, real64 0.7)
          Prim.StateVariableFilter(key "t", LowPassOutput, real64 0.7)
          Prim.StateVariableFilter(key "s", BandPassOutput, real64 0.7)
          Prim.StateVariableFilter(key "s", HighPassOutput, real64 0.7)
          Prim.StateVariableFilter(key "s", LowPassOutput, real64 0.71)
          Prim.StateVariableFilter(key "s", LowPassOutput, real64 -0.0)
          Prim.StateVariableFilter(key "s", LowPassOutput, real64 0.0) ]

    let hashes = variants |> List.map (alone >> PatchHash.hash)
    same (List.length variants) (List.length (List.distinct hashes))

/// <summary>
/// The text of the filter is fixed here, one for each output.
/// </summary>
[<Fact>]
let ``the filter prints as fixed`` () =
    for output, text in [ LowPassOutput, "lowpass"; BandPassOutput, "bandpass"; HighPassOutput, "highpass" ] do
        let expected =
            String.concat "\n" [ "patch inputs 2 outputs [2]"; "0: input 0"; "1: input 1"; $"2: state-variable \"s\" {text} quality 0.7 <- 0, 1" ]

        same expected (Print.patch (alone (filterOf output 0.7)))

/// <summary>
/// A quality outside 0.001 to 1000 is refused with its facts, a not-a-number too; the edges pass.
/// </summary>
[<Fact>]
let ``a quality out of range is refused and the edges pass`` () =
    for quality in [ 0.0; -1.0; 0.0009; 1000.5; Double.PositiveInfinity ] do
        same
            [ StateVariableRefused(2, [ QualityOutsideRange(quality, 0.001, 1000.0) ]) ]
            (refused (overConstant (filterOf LowPassOutput quality) 0.25f))

    match refused (overConstant (filterOf HighPassOutput Double.NaN) 0.25f) with
    | [ StateVariableRefused(2, [ QualityOutsideRange(quality, 0.001, 1000.0) ]) ] -> Assert.True(Double.IsNaN quality)
    | other -> Assert.Fail $"a not-a-number is refused wrongly: %A{other}"

    for quality in [ 0.001; 0.7071067811865476; 1000.0 ] do
        Assert.True((compiled (overConstant (filterOf BandPassOutput quality) 0.25f)).IsOk)

/// <summary>
/// A constant cut-off in hertz outside 0 to 0.45 of the rate is refused with the filter, the constant's own index, the value and the rate, a not-a-number and the infinities too (they are refused beside the constant's own fault, a level that is not finite); the edges pass.
/// </summary>
[<Fact>]
let ``a constant cut-off out of range is refused and the edges pass`` () =
    let rate = rateOf 48000
    let highest = 21600.0f
    let above = BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest + 1)

    for cutOff in [ 30000.0f; -0.1f; 1.0e30f; above; -Single.Epsilon ] do
        same [ CutOffRefused(2, 0, real32 cutOff, rate) ] (refused (overConstant lowpass cutOff))

    for cutOff in [ Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ] do
        Assert.Contains(CutOffRefused(2, 0, real32 cutOff, rate), refused (overConstant lowpass cutOff))

    for cutOff in [ 0.0f; -0.0f; Single.Epsilon; 0.01f; 440.0f; highest; BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest - 1) ] do
        Assert.True((compiled (overConstant lowpass cutOff)).IsOk)

/// <summary>
/// The range of a constant cut-off depends on the rate by 0.45 of it, by hand: 19845 hertz is the edge at 44100 (0.45 exactly as a float32), 20000 is refused there and held at 48000, 96000 and 192000; 86400 is the edge at 192000; the refusal carries the rate it was made at.
/// </summary>
[<Fact>]
let ``a constant cut-off is judged against the rate of the render by hand`` () =
    let at rate cutOff =
        Compile.compile (specificationOf { draftFor (overConstant lowpass cutOff) with RateHertz = rate })

    same [ CutOffRefused(2, 0, real32 20000.0f, rateOf 44100) ] (faultsOf (at 44100 20000.0f))
    Assert.True((at 44100 19845.0f).IsOk)

    for rate in [ 48000; 88200; 96000; 192000 ] do
        Assert.True((at rate 20000.0f).IsOk, $"20000 hertz at {rate}")

    Assert.True((at 192000 86400.0f).IsOk)
    same [ CutOffRefused(2, 0, real32 90000.0f, rateOf 192000) ] (faultsOf (at 192000 90000.0f))
    same [ CutOffRefused(2, 0, real32 25000.0f, rateOf 48000) ] (faultsOf (at 48000 25000.0f))
    Assert.True((at 96000 25000.0f).IsOk)

/// <summary>
/// A cut-off that moves is never checked by compile: a ramp past the range passes, because the kernel holds it.
/// </summary>
[<Fact>]
let ``a moving cut-off beyond the range is accepted`` () =
    let beyond =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2 ]
              Nodes = [ node (Prim.Noise noiseKey) []; node (Prim.Ramp(lineOf 5.0 -5.0)) []; node lowpass [ 0; 1 ] ] }

    Assert.True((compiled beyond).IsOk)
    Assert.True((compiled (overRamp lowpass)).IsOk)

/// <summary>
/// A bad quality and a bad constant cut-off are reported together, the filter's own maker first; two filters report each in table order, one with its own fault only.
/// </summary>
[<Fact>]
let ``the faults of the quality and of the cut-off come together`` () =
    same
        [ StateVariableRefused(2, [ QualityOutsideRange(0.0, 0.001, 1000.0) ]); CutOffRefused(2, 0, real32 30000.0f, rateOf 48000) ]
        (refused (overConstant (filterOf LowPassOutput 0.0) 30000.0f))

    let two =
        settled
            { Draft.Inputs = 0
              Outputs = [ 3; 4 ]
              Nodes =
                [ node (Prim.Constant(real32 30000.0f)) []
                  node (Prim.Constant(real32 0.25f)) []
                  node (Prim.Noise noiseKey) []
                  node (filterOf LowPassOutput 0.7) [ 2; 0 ]
                  node (Prim.StateVariableFilter(key "t", HighPassOutput, real64 0.0)) [ 2; 1 ] ] }

    let nodes = Patch.nodes two
    let high = nodes |> List.findIndex (fun each -> each.Prim.IsStateVariableFilter && Prim.keyOf each.Prim = Some(key "t"))
    let low = nodes |> List.findIndex (fun each -> each.Prim.IsStateVariableFilter && Prim.keyOf each.Prim = Some(key "s"))
    let loud = nodes |> List.findIndex (fun each -> each.Prim = Prim.Constant(real32 30000.0f))

    same
        [ StateVariableRefused(high, [ QualityOutsideRange(0.0, 0.001, 1000.0) ]); CutOffRefused(low, loud, real32 30000.0f, rateOf 48000) ]
        (refused two)

/// <summary>
/// The filter owns two cells of state, both zero, no ring and no limit on the inner block; the cells count against the budget.
/// </summary>
[<Fact>]
let ``the filter owns two cells of state and no ring`` () =
    same (List.replicate 2 Phase.zero) (Footprint.initialCells lowpass)
    same 0 (Footprint.delaySamples (rateOf 48000) lowpass)
    same 0 (Footprint.blockLimit (rateOf 48000) lowpass)

    let plan = planOf (compiled (overConstant lowpass 0.25f))
    same (List.replicate 2 Phase.zero) (Plan.initialCells plan)
    same [] (Plan.rings plan)
    same Plan.largestInnerBlock (Plan.innerBlockCap plan)

    let cells budget = Compile.compile (specificationOf { draftFor (overConstant lowpass 0.25f) with Budgets = budget })

    Assert.True((cells { Budgets.defaults with MostStateCells = 2 }).IsOk)
    same [ OverBudget(StateCells, 1, 2) ] (faultsOf (cells { Budgets.defaults with MostStateCells = 1 }))

/// <summary>
/// The filter needs one scratch block, and the kernel may overwrite the block of the signal it reads, which is the first source, and no other.
/// </summary>
[<Fact>]
let ``the filter needs one scratch block and works in place on its signal`` () =
    same 1 (Liveness.scratchCount lowpass)
    same [ 0 ] (Liveness.inPlace lowpass)

/// <summary>
/// The plan of a filter over a noise and a constant cut-off, by hand: the constant takes slot 0, the noise slot 1; the filter's output takes the noise's slot, which the
/// kernel may overwrite, and not the constant's, which it reads while it writes; its scratch is a new slot, 2; its cells start at 0.
/// </summary>
[<Fact>]
let ``the plan of a filter over a noise and a constant is as computed by hand`` () =
    let damping =
        match StateVariableDamping.create 0.7 with
        | Ok made -> made
        | Error faults -> failwith $"a quality of the test is refused: %A{faults}"

    let plan = planOf (compiled (overConstant lowpass 0.25f))

    same
        [ Step.Constant(0.25f, 0)
          Step.Noise(noiseKey, 1)
          Step.StateVariable(rateOf 48000, LowPassOutput, damping, 0, 0, 2, 1, 1) ]
        (Plan.steps plan)

    same 3 (Plan.slotCount plan)
    same [ 1 ] (Plan.outputs plan)

/// <summary>
/// With a cut-off that is a ramp read after the noise, the plan names the ramp's slot as the cut-off, and a second filter after the first takes the cells after the first's two.
/// </summary>
[<Fact>]
let ``two filters in a row take two cells each and a ramp is the cut-off`` () =
    let damping quality =
        match StateVariableDamping.create quality with
        | Ok made -> made
        | Error faults -> failwith $"a quality of the test is refused: %A{faults}"

    let two =
        settled
            { Draft.Inputs = 0
              Outputs = [ 3 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (Prim.Ramp(lineOf 0.1 0.2)) []
                  node (Prim.StateVariableFilter(key "a", BandPassOutput, real64 2.0)) [ 0; 1 ]
                  node (Prim.StateVariableFilter(key "b", HighPassOutput, real64 4.0)) [ 2; 1 ] ] }

    let plan = planOf (compiled two)
    same (List.replicate 4 Phase.zero) (Plan.initialCells plan)

    match Plan.steps plan with
    | [ Step.Ramp(_, ramp)
        Step.Noise(_, noise)
        Step.StateVariable(_, BandPassOutput, first, 0, ramp1, scratch1, noise1, output1)
        Step.StateVariable(_, HighPassOutput, second, 2, ramp2, scratch2, band, output2) ] ->
        same (damping 2.0) first
        same (damping 4.0) second
        same (ramp, ramp) (ramp1, ramp2)
        same noise noise1
        same output1 band
        same true (scratch1 <> ramp && scratch1 <> noise && scratch1 <> output1)
        same true (scratch2 <> ramp && scratch2 <> output1 && scratch2 <> output2)
    | other -> Assert.Fail $"the steps are not as expected: %A{other}"
