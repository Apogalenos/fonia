module Fonia.Engine.Tests.RatioLayerTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Flow
open Fonia.Engine
open Fonia.Synth
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.SoundingSupport

let private plan = planOfPatch (Synth.sineAt (Synth.parameter "pitch" Frequency 220.0) |> Synth.ringModulate (Synth.parameter "level" Level 1.0))

let private rate =
    match SampleRate.create 48000 with
    | Ok held -> held
    | Error fault -> failwith $"a rate of the test is refused: %A{fault}"

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf value = BitConverter.SingleToUInt32Bits value

/// <summary>
/// A flow source made from an expression, started at the clock zero.
/// </summary>
/// <param name="expression">The expression, with no move from now.</param>
/// <returns>The flow source.</returns>
let private sourceOf expression =
    match Fonia.Flow.Plan.compile rate expression with
    | Ok compiled -> { FlowPlan = compiled; FlowStart = 0L<sample> }
    | Error fault -> failwith $"a plan of the test is refused: %A{fault}"

/// <summary>
/// The number of a float64 as an expression holds it.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

/// <summary>
/// The ratio of a constant number of cents, as a flow source.
/// </summary>
/// <param name="cents">The cents.</param>
/// <returns>The flow source of two to the power of the cents over 1200.</returns>
let private centsSource cents = sourceOf (TwoToThe(Constant(n cents), n 1200.0))

/// <summary>
/// A flow source of one constant number.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The flow source.</returns>
let private constantSource value = sourceOf (Constant(n value))

/// <summary>
/// The ratio of a constant number of cents, as the single-precision number the kernel gives, written out by hand: the cents over 1200 in single precision, then the kernel.
/// </summary>
/// <param name="cents">The cents.</param>
/// <returns>The ratio.</returns>
let private ratioOf cents = PowerOfTwo.number (cents / 1200.0f)

let private a = LayerName "a"

let private b = LayerName "b"

let private m = LayerName "m"

/// <summary>
/// A source made from a constant base, additive modulations and ratio modulations, which must be accepted.
/// </summary>
/// <param name="baseValue">The base.</param>
/// <param name="additive">The additive modulations.</param>
/// <param name="ratios">The ratio modulations.</param>
/// <returns>The source.</returns>
let private made baseValue additive ratios =
    match ParameterSource.layeredWithRatios (ParameterSource.Constant baseValue) additive ratios with
    | Ok source -> source
    | Error fault -> failwith $"a source of the test is refused: %A{fault}"

/// <summary>
/// The names of the additive modulations of a source, in the order it holds them.
/// </summary>
/// <param name="source">The source.</param>
/// <returns>The names as text.</returns>
let private additiveNames source =
    ParameterSource.modulationsOf source |> List.map (fun (LayerName text, _) -> text)

/// <summary>
/// The names of the ratio modulations of a source, in the order it holds them.
/// </summary>
/// <param name="source">The source.</param>
/// <returns>The names as text.</returns>
let private ratioNames source =
    ParameterSource.ratiosOf source |> List.map (fun (LayerName text, _) -> text)

/// <summary>
/// The value of a source at a clock, as a pattern.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="clock">The clock.</param>
/// <returns>The pattern.</returns>
let private patternAt source clock = bitsOf (ParameterSource.valueAt source (clock * 1L<sample>))

/// <summary>
/// The window a source fills, read as patterns.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The count of samples.</param>
/// <returns>The patterns.</returns>
let private filled source clock length =
    let values = Array.create (length + 2) 7.0f
    ParameterSource.fillBlock source sharedFlows (clock * 1L<sample>) values 1 length
    same (7.0f, 7.0f) (values[0], values[length + 1])
    values[1..length] |> Array.map bitsOf

/// <summary>
/// A source with names in both kinds is held with the additive ones and the ratio ones each in the order of their names, and a source with no ratio is the one the older maker makes.
/// </summary>
[<Fact>]
let ``the maker holds the additive and the ratio modulations each in the order of their names`` () =
    let source = made 1.0f [ b, constantSource 0.5; a, constantSource 0.25 ] [ LayerName "z", centsSource 1.0; LayerName "c", centsSource 2.0 ]
    same [ "a"; "b" ] (additiveNames source)
    same [ "c"; "z" ] (ratioNames source)
    same (ParameterSource.layered (ParameterSource.Constant 1.0f) [ a, constantSource 0.25 ]) (ParameterSource.layeredWithRatios (ParameterSource.Constant 1.0f) [ a, constantSource 0.25 ] [])
    same (Ok(ParameterSource.Constant 1.0f)) (ParameterSource.layeredWithRatios (ParameterSource.Constant 1.0f) [] [])

/// <summary>
/// A name is one layer: a name in both lists, or twice in one of them, is refused with the first such name in order; a layered base is refused; a source with only ratios is a source.
/// </summary>
[<Fact>]
let ``a name is one layer and is refused when it is used twice or in both kinds`` () =
    let base0 = ParameterSource.Constant 1.0f
    same (Error(LayerNameRepeated a)) (ParameterSource.layeredWithRatios base0 [ a, constantSource 0.25 ] [ a, centsSource 1.0 ])
    same (Error(LayerNameRepeated a)) (ParameterSource.layeredWithRatios base0 [ b, constantSource 0.25; a, constantSource 0.5 ] [ a, centsSource 1.0 ])
    same (Error(LayerNameRepeated b)) (ParameterSource.layeredWithRatios base0 [] [ b, centsSource 1.0; b, centsSource 2.0 ])
    same (Error(LayerNameRepeated b)) (ParameterSource.layeredWithRatios base0 [ b, constantSource 0.25; b, constantSource 0.5 ] [])
    same true (Result.isOk (ParameterSource.layeredWithRatios base0 [] [ a, centsSource 1.0 ]))
    same [ "a" ] (ratioNames (made 1.0f [] [ a, centsSource 1.0 ]))

    match ParameterSource.layeredWithRatios base0 [] [ a, centsSource 1.0 ] with
    | Ok layered -> same (Error BaseAlreadyLayered) (ParameterSource.layeredWithRatios layered [] [ b, centsSource 1.0 ])
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The value is the base, then each additive modulation added once in the order of the names, then each ratio multiplied once in the order of the names (S67): written out by hand with the base 300, an additive 7.1, ratios of 700 and of 50 cents. Each other order gives other bits.
/// </summary>
[<Fact>]
let ``the value is the additions in name order and then the multiplications in name order`` () =
    let source = made 300.0f [ m, constantSource 7.1 ] [ a, centsSource 700.0; b, centsSource 50.0 ]
    let sum = 300.0f + float32 7.1
    let byName = (sum * ratioOf 700.0f) * ratioOf 50.0f
    let reversed = (sum * ratioOf 50.0f) * ratioOf 700.0f
    let multipliedFirst = ((300.0f * ratioOf 700.0f) * ratioOf 50.0f) + float32 7.1
    same (bitsOf byName) (patternAt source 0L)
    same (bitsOf byName) (patternAt source 5000L)
    same true (bitsOf byName <> bitsOf reversed)
    same true (bitsOf byName <> bitsOf multipliedFirst)

/// <summary>
/// The order of the multiplications is the order of the names, not of the arrival: the layers sent in either order are the same source.
/// </summary>
[<Fact>]
let ``ratios sent in either order are the same source`` () =
    let forward = made 300.0f [] [ a, centsSource 700.0; b, centsSource 50.0 ]
    let backward = made 300.0f [] [ b, centsSource 50.0; a, centsSource 700.0 ]
    same forward backward

    let viaEvents =
        match ParameterSource.replaced (Ratio a) (centsSource 700.0) (ParameterSource.Constant 300.0f) with
        | Ok first ->
            match ParameterSource.replaced (Ratio b) (centsSource 50.0) first with
            | Ok second -> second
            | Error fault -> failwith $"refused: %A{fault}"
        | Error fault -> failwith $"refused: %A{fault}"

    same forward viaEvents

/// <summary>
/// For any window and any cut, filling a layered source with ratios that move gives, bit for bit, the value of each sample one at a time, in lengths around the stretch of 256 samples and at a clock that is not zero.
/// </summary>
[<Property(MaxTest = 200)>]
let ``a window of a source with ratios is its values sample by sample at any cut`` () =
    let wobble = sourceOf (TwoToThe(Scaled(Sine(Constant(n 5.0), n 1.0), n 50.0), n 1200.0))
    let glide = sourceOf (TwoToThe(Move(n 0.0, n 1200.0, n 0.02, Linear), n 1200.0))
    let source = made 220.0f [ m, sourceOf (Scaled(Sine(Constant(n 0.5), n 1.0), n 4.0)) ] [ a, wobble; b, glide ]
    let lengths = Gen.elements [ 0; 1; 3; 4; 5; 255; 256; 257; 600 ]
    let clocks = Gen.choose (0, 3000)

    Prop.forAll (Arb.fromGen (Gen.zip lengths clocks)) (fun (length, clock) ->
        let window = filled source (int64 clock) length
        let single = Array.init length (fun index -> patternAt source (int64 (clock + index)))
        let halves = Array.append (filled source (int64 clock) (length / 2)) (filled source (int64 (clock + length / 2)) (length - length / 2))
        window = single && window = halves)

/// <summary>
/// A source with no ratio is evaluated as it was: the sum of the additions in the order of the names, window and single value the same bits, and the maker with an empty list of ratios is the older maker's value.
/// </summary>
[<Fact>]
let ``a source with no ratio is the sum it was`` () =
    let additive = made 1.0f [ b, constantSource 3.0e-8; a, constantSource 3.0e-8 ] []
    same (bitsOf 1.0f) (patternAt additive 4L)
    same (bitsOf (1.0f + 3.0e-8f + 3.0e-8f)) (patternAt additive 4L)
    same [ patternAt additive 4L; patternAt additive 5L ] (filled additive 4L 2 |> Array.toList)

/// <summary>
/// A layer is replaced whole: the base keeps both lists, an additive name that is a ratio's, and a ratio name that is an additive one's, are the same name used for the other kind and are refused with the name, all replaces everything, and a new name of either kind is added.
/// </summary>
[<Fact>]
let ``a layer of the other kind under the same name is refused and all replaces both kinds`` () =
    let source = made 1.0f [ m, constantSource 0.5 ] [ a, centsSource 100.0 ]
    same (Error(KindDiffers a)) (ParameterSource.replaced (Modulation a) (constantSource 2.0) source)
    same (Error(KindDiffers m)) (ParameterSource.replaced (Ratio m) (centsSource 5.0) source)

    match ParameterSource.replaced Base (constantSource 3.0) source with
    | Ok replaced ->
        same [ "m" ] (additiveNames replaced)
        same [ "a" ] (ratioNames replaced)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    match ParameterSource.replaced (Modulation b) (constantSource 2.0) source with
    | Ok replaced ->
        same [ "b"; "m" ] (additiveNames replaced)
        same [ "a" ] (ratioNames replaced)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    match ParameterSource.replaced (Ratio b) (centsSource 5.0) source with
    | Ok replaced ->
        same [ "m" ] (additiveNames replaced)
        same [ "a"; "b" ] (ratioNames replaced)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    match ParameterSource.replaced AllLayers (constantSource 9.0) source with
    | Ok replaced -> same (ParameterSource.Flow(constantSource 9.0)) replaced
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The value of the layer a flow replaces, for a move from where the parameter is now: the base's, an additive layer's or nought when it is not there, a ratio layer's or one when it is not there, and the value of the whole for all.
/// </summary>
[<Fact>]
let ``the value of a layer is its own, and the neutral value of its kind when it is absent`` () =
    let source = made 300.0f [ m, constantSource 7.0 ] [ a, centsSource 1200.0 ]
    same 300.0f (ParameterSource.layerValueAt Base source 10L<sample>)
    same 7.0f (ParameterSource.layerValueAt (Modulation m) source 10L<sample>)
    same 2.0f (ParameterSource.layerValueAt (Ratio a) source 10L<sample>)
    same 0.0f (ParameterSource.layerValueAt (Modulation b) source 10L<sample>)
    same 1.0f (ParameterSource.layerValueAt (Ratio b) source 10L<sample>)
    same 614.0f (ParameterSource.layerValueAt AllLayers source 10L<sample>)
    same 1.0f (ParameterSource.layerValueAt (Ratio a) (ParameterSource.Constant 5.0f) 10L<sample>)

/// <summary>
/// A modulation is taken away by its name from whichever list holds it, and a name that is not there is nothing: the source after is the remaining layers, the base alone when none remains.
/// </summary>
[<Fact>]
let ``a modulation is removed by name and the source is what remains`` () =
    let source = made 300.0f [ m, constantSource 7.0 ] [ a, centsSource 1200.0; b, centsSource 100.0 ]

    same (Some(made 300.0f [] [ a, centsSource 1200.0; b, centsSource 100.0 ])) (ParameterSource.withoutModulation m source)
    same (Some(made 300.0f [ m, constantSource 7.0 ] [ b, centsSource 100.0 ])) (ParameterSource.withoutModulation a source)
    same None (ParameterSource.withoutModulation (LayerName "nosuch") source)
    same None (ParameterSource.withoutModulation m (ParameterSource.Constant 300.0f))

    let lastOne = made 300.0f [] [ a, centsSource 1200.0 ]
    same (Some(ParameterSource.Constant 300.0f)) (ParameterSource.withoutModulation a lastOne)
    same None (ParameterSource.withoutModulation m lastOne)

/// <summary>
/// The names of the layers are the names in one set: the ratio list is empty for every source the older makers make, and a source's modulations are never both lists with one name, whatever sequence of replacements and removals made it.
/// </summary>
[<Property(MaxTest = 300)>]
let ``whatever the replacements and removals a name is in at most one list and the lists are sorted`` () =
    let names = Gen.elements [ "a"; "b"; "c"; "A" ]
    let step = Gen.oneof [ Gen.map (fun name -> Choice1Of3(Modulation(LayerName name))) names; Gen.map (fun name -> Choice2Of3(Ratio(LayerName name))) names; Gen.map (fun name -> Choice3Of3(LayerName name)) names ]

    Prop.forAll (Arb.fromGen (Gen.listOf step)) (fun steps ->
        let final =
            steps
            |> List.fold
                (fun source choice ->
                    match choice with
                    | Choice1Of3 layer
                    | Choice2Of3 layer -> ParameterSource.replaced layer (constantSource 1.0) source |> Result.defaultValue source
                    | Choice3Of3 name -> ParameterSource.withoutModulation name source |> Option.defaultValue source)
                (ParameterSource.Constant 1.0f)

        let additive = additiveNames final
        let ratios = ratioNames final
        List.sort additive = additive && List.sort ratios = ratios && List.distinct additive = additive && List.distinct ratios = ratios && List.isEmpty (List.filter (fun name -> List.contains name ratios) additive))

/// <summary>
/// The bend of a pitch that glides: the pitch moves from 220 to 440 hertz in a second and a ratio of the same second moves from nought to 1200 cents, so that the value is the base times two to the power of the cents over 1200 where the base is now: 220 at the first sample (the cents are nought, the ratio exactly one), 330 times the square root of two at the half (within two units in the last place of the double value), 880 exactly at the end (440 times exactly two). An additive vibrato at the base where the glide started would give 311 at the half, and is wrong.
/// </summary>
[<Fact>]
let ``a bend on a gliding pitch is the base where it is now times two to the cents over 1200`` () =
    let started = startedOf plan []
    let glide = Flow.between (Units.hertz 220.0) (Units.hertz 440.0) (Units.seconds 1.0) Ease.linear

    let cents =
        match Flow.ratioIn 1200.0 (Flow.between 0.0 1200.0 (Units.seconds 1.0) Ease.linear) with
        | Ok ratio -> ratio
        | Error fault -> failwith $"the octave of the test is refused: %A{fault}"

    let withGlide =
        match Sounding.sendFlow (ParameterName "pitch") Base (Flow.expressionIn UnitName.hertz glide) InHertz 0L<sample> started with
        | Ok(changed, _) -> changed
        | Error refusal -> failwith $"refused: %A{refusal}"

    let bent =
        match Sounding.sendFlow (ParameterName "pitch") (Ratio(LayerName "bend")) (Flow.expressionIn UnitName.dimensionless cents) NoUnit 0L<sample> withGlide with
        | Ok(changed, _) -> changed
        | Error refusal -> failwith $"refused: %A{refusal}"

    let position = Plan.ports plan |> List.findIndex (fun port -> port.PortName = "pitch")
    let valueAt clock = ParameterSource.valueAt (List.item position (Sounding.sources bent)) (clock * 1L<sample>)
    same (bitsOf 220.0f) (bitsOf (valueAt 0L))
    same (bitsOf 880.0f) (bitsOf (valueAt 48000L))
    let expected = float32 (330.0 * Math.Sqrt 2.0)
    let distance = abs (int64 (bitsOf expected) - int64 (bitsOf (valueAt 24000L)))
    same true (distance <= 2L)
    same true (abs (valueAt 24000L - 311.1f) > 100.0f)
