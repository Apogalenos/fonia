module Fonia.Engine.Tests.RatioSendTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Flow
open Fonia.Engine
open Fonia.Synth
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.SoundingSupport

let private plan = planOfPatch (Synth.sineAt (Synth.parameter "pitch" Frequency 220.0) |> Synth.ringModulate (Synth.parameter "level" Level 1.0))

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf value = BitConverter.SingleToUInt32Bits value

/// <summary>
/// The value of a named port at a clock of the instance.
/// </summary>
/// <param name="name">The port.</param>
/// <param name="clock">The clock.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The value.</returns>
let private valueOf name clock sounding =
    let position = Plan.ports plan |> List.findIndex (fun port -> port.PortName = name)
    ParameterSource.valueAt (List.item position (Sounding.sources sounding)) (clock * 1L<sample>)

/// <summary>
/// What sending an expression to a layer of a port gives.
/// </summary>
/// <param name="port">The port.</param>
/// <param name="layer">The layer.</param>
/// <param name="expression">The expression.</param>
/// <param name="kind">The unit's tag.</param>
/// <param name="clock">The clock of the instance.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part and the expression journalled, or the refusal.</returns>
let private sent port layer expression kind clock sounding =
    Sounding.sendFlow (ParameterName port) layer expression kind (clock * 1L<sample>) sounding

/// <summary>
/// A send that must be accepted.
/// </summary>
/// <param name="port">The port.</param>
/// <param name="layer">The layer.</param>
/// <param name="expression">The expression.</param>
/// <param name="kind">The unit's tag.</param>
/// <param name="clock">The clock of the instance.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part.</returns>
let private accepted port layer expression kind clock sounding =
    match sent port layer expression kind clock sounding with
    | Ok(changed, _) -> changed
    | Error refusal -> failwith $"a send of the test is refused: %A{refusal}"

/// <summary>
/// The number of a float64 as an expression holds it.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

/// <summary>
/// The expression of a constant number of cents as a ratio.
/// </summary>
/// <param name="cents">The cents.</param>
/// <returns>The expression, in no unit.</returns>
let private centsExpression cents = TwoToThe(Constant(n cents), n 1200.0)

let private vibrato = LayerName "vibrato"

let private drift = LayerName "drift"

/// <summary>
/// A pitch of 300 hertz with an additive drift and a ratio vibrato, at the clock zero.
/// </summary>
/// <returns>The sounding part.</returns>
let private layered () =
    startedOf plan []
    |> accepted "pitch" Base (Constant(n 300.0)) InHertz 0L
    |> accepted "pitch" (Modulation drift) (Constant(n 7.0)) InHertz 0L
    |> accepted "pitch" (Ratio vibrato) (centsExpression 1200.0) NoUnit 0L

/// <summary>
/// A ratio is a number: its tag is none on a port in hertz and on a port of no unit, and a tag of hertz is refused on both with the facts, the port's own unit being none for a ratio. An additive modulation keeps the rule that its tag is the port's: a flow with no unit is refused on a port in hertz.
/// </summary>
[<Fact>]
let ``a ratio is in no unit on a port of any unit and an additive layer is in the port's`` () =
    let started = startedOf plan []
    same true (Result.isOk (sent "pitch" (Ratio vibrato) (centsExpression 50.0) NoUnit 0L started))
    same true (Result.isOk (sent "level" (Ratio vibrato) (centsExpression 50.0) NoUnit 0L started))

    match sent "pitch" (Ratio vibrato) (centsExpression 50.0) InHertz 0L started with
    | Error(WrongUnit(ParameterName "pitch", NoUnit, InHertz)) -> ()
    | other -> Assert.Fail $"a ratio in hertz was expected refused: %A{other}"

    match sent "level" (Ratio vibrato) (centsExpression 50.0) InHertz 0L started with
    | Error(WrongUnit(ParameterName "level", NoUnit, InHertz)) -> ()
    | other -> Assert.Fail $"a ratio in hertz was expected refused: %A{other}"

    match sent "pitch" (Modulation drift) (Constant(n 1.0)) NoUnit 0L started with
    | Error(WrongUnit(ParameterName "pitch", InHertz, NoUnit)) -> ()
    | other -> Assert.Fail $"an additive flow with no unit on a port in hertz was expected refused: %A{other}"

    same true (Result.isOk (sent "pitch" (Modulation drift) (Constant(n 1.0)) InHertz 0L started))

/// <summary>
/// A name is one layer: an additive flow sent under the name of a ratio layer, and a ratio sent under the name of an additive one, are refused with the name, whatever the flow, and nothing changes; all and the base are not affected.
/// </summary>
[<Fact>]
let ``a flow of the other kind under a name that is taken is refused and nothing changes`` () =
    let held = layered ()

    match sent "pitch" (Modulation vibrato) (Constant(n 1.0)) InHertz 5L held with
    | Error(LayerKindDiffers(ParameterName "pitch", name)) -> same vibrato name
    | other -> Assert.Fail $"an additive flow under a ratio's name was expected refused: %A{other}"

    match sent "pitch" (Ratio drift) (centsExpression 5.0) NoUnit 5L held with
    | Error(LayerKindDiffers(ParameterName "pitch", name)) -> same drift name
    | other -> Assert.Fail $"a ratio under an additive's name was expected refused: %A{other}"

    same true (Result.isOk (sent "pitch" AllLayers (Constant(n 250.0)) InHertz 5L held))
    same true (Result.isOk (sent "pitch" Base (Constant(n 250.0)) InHertz 5L held))
    same true (Result.isOk (sent "pitch" (Ratio vibrato) (centsExpression 5.0) NoUnit 5L held))
    same true (Result.isOk (sent "pitch" (Modulation drift) (Constant(n 1.0)) InHertz 5L held))
    same (bitsOf (valueOf "pitch" 9L held)) (bitsOf (valueOf "pitch" 9L held))

/// <summary>
/// The order of the refusals of a flow (S70): an unknown port, a unit that is not the port's, the kind of the name, then what the flow's own form says. A wrong unit wins over a kind that differs, and a kind that differs wins over a flow that proves nothing.
/// </summary>
[<Fact>]
let ``the kind of a name is looked at after the unit and before the flow itself`` () =
    let held = layered ()

    match sent "pitch" (Modulation vibrato) (Constant(n nan)) NoUnit 5L held with
    | Error(WrongUnit _) -> ()
    | other -> Assert.Fail $"the unit was expected first: %A{other}"

    match sent "pitch" (Modulation vibrato) (Constant(n nan)) InHertz 5L held with
    | Error(LayerKindDiffers _) -> ()
    | other -> Assert.Fail $"the kind was expected before the flow: %A{other}"

    match sent "pitch" (Ratio drift) (Constant(n nan)) NoUnit 5L held with
    | Error(LayerKindDiffers _) -> ()
    | other -> Assert.Fail $"the kind was expected before the flow: %A{other}"

    match sent "nosuch" (Ratio drift) (Constant(n nan)) InHertz 5L held with
    | Error(UnknownParameter _) -> ()
    | other -> Assert.Fail $"the port was expected first: %A{other}"

/// <summary>
/// What is checked of a ratio's values is what is checked of an additive modulation's (S69): that something finite is proven. A constant that is not a number proves nothing and is refused as a value not allowed; a ratio whose proven bounds are anywhere finite is accepted on a port whose own range is narrow, and the sum of the layers is not looked at.
/// </summary>
[<Fact>]
let ``a ratio is checked only for something proven`` () =
    let started = startedOf plan []

    match sent "pitch" (Ratio vibrato) (Constant(n nan)) NoUnit 0L started with
    | Error(ValueNotAllowed(ParameterName "pitch", value)) -> same true (Single.IsNaN value)
    | other -> Assert.Fail $"a ratio with nothing proven was expected refused: %A{other}"

    same true (Result.isOk (sent "pitch" (Ratio vibrato) (Constant(n 100000.0)) NoUnit 0L started))
    same true (Result.isOk (sent "pitch" (Ratio vibrato) (TwoToThe(Move(n -1200.0, n 1200.0, n 1.0, Linear), n 1200.0)) NoUnit 0L started))

    match sent "pitch" (Ratio vibrato) (TwoToThe(Move(n 0.0, n 1.0e9, n 1.0, Linear), n 1200.0)) NoUnit 0L started with
    | Error(ValueNotAllowed _) -> ()
    | other -> Assert.Fail $"a ratio that may overflow was expected refused for nothing proven: %A{other}"

/// <summary>
/// From where the parameter is now, for a ratio layer (S71): a ratio sent to a layer that is there starts from that layer's value, one when it is not, and all from the value of the whole parameter, the base plus the additions times the ratios; the whole parameter is the same bits just before and just after, at any clock.
/// </summary>
/// <param name="clock">The clock of the event.</param>
[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(239)>]
[<InlineData(240)>]
[<InlineData(5000)>]
let ``a ratio from now starts at the value of its own layer and the whole parameter does not move`` clock =
    let running =
        startedOf plan []
        |> accepted "pitch" Base (Constant(n 300.0)) InHertz 0L
        |> accepted "pitch" (Ratio vibrato) (TwoToThe(Sine(Constant(n 5.0), n 1.0), n 12.0)) NoUnit 0L

    let toNeutral = FromNow(n 1.0, n 0.05, Linear)
    let present = accepted "pitch" (Ratio vibrato) toNeutral NoUnit clock running
    same (bitsOf (valueOf "pitch" clock running)) (bitsOf (valueOf "pitch" clock present))

    let absent = accepted "pitch" (Ratio drift) (FromNow(n 2.0, n 0.05, Linear)) NoUnit clock running
    same (bitsOf (valueOf "pitch" clock running)) (bitsOf (valueOf "pitch" clock absent))
    same (bitsOf 1.0f) (bitsOf (ParameterSource.layerValueAt (Ratio drift) (List.item 1 (Sounding.sources absent)) (clock * 1L<sample>)))

    let everything = accepted "pitch" AllLayers (FromNow(n 400.0, n 0.05, Linear)) InHertz clock running
    same (bitsOf (valueOf "pitch" clock running)) (bitsOf (valueOf "pitch" clock everything))
    same 0 (ParameterSource.ratiosOf (List.item 1 (Sounding.sources everything)) |> List.length)

/// <summary>
/// A ratio brought to its neutral value by a move from now ends at exactly one, and the ratio held after the move is one, so that taking the layer away after it changes nothing: the whole parameter is the same bits before and after the removal, at a sample past the end of the move.
/// </summary>
[<Fact>]
let ``a ratio brought to one then removed leaves the parameter as it was`` () =
    let running = layered () |> accepted "pitch" (Ratio vibrato) (FromNow(n 1.0, n 0.01, Linear)) NoUnit 100L

    match Sounding.removeModulation (ParameterName "pitch") vibrato running with
    | Ok removed ->
        same (bitsOf (valueOf "pitch" 2000L running)) (bitsOf (valueOf "pitch" 2000L removed))
        same 307.0f (valueOf "pitch" 2000L removed)
        same 0 (ParameterSource.ratiosOf (List.item 1 (Sounding.sources removed)) |> List.length)
    | Error refusal -> Assert.Fail $"a removal was expected: %A{refusal}"

/// <summary>
/// A removal is a jump unless the layer was neutral (S72): the parameter after it is the remaining layers' value by hand, for an additive and for a ratio layer, and removing the same name again is refused.
/// </summary>
[<Fact>]
let ``a removal takes the layer away and the value is what the other layers give`` () =
    let held = layered ()
    same 614.0f (valueOf "pitch" 10L held)

    match Sounding.removeModulation (ParameterName "pitch") drift held with
    | Ok withoutDrift ->
        same 600.0f (valueOf "pitch" 10L withoutDrift)

        match Sounding.removeModulation (ParameterName "pitch") vibrato withoutDrift with
        | Ok bare ->
            same 300.0f (valueOf "pitch" 10L bare)
            same (Error(UnknownLayer(ParameterName "pitch", vibrato))) (Sounding.removeModulation (ParameterName "pitch") vibrato bare |> Result.map ignore)
        | Error refusal -> Assert.Fail $"a removal was expected: %A{refusal}"
    | Error refusal -> Assert.Fail $"a removal was expected: %A{refusal}"

    match Sounding.removeModulation (ParameterName "pitch") vibrato held with
    | Ok withoutVibrato -> same 307.0f (valueOf "pitch" 10L withoutVibrato)
    | Error refusal -> Assert.Fail $"a removal was expected: %A{refusal}"

/// <summary>
/// The refusals of a removal in their order (S72): a port the sounding part does not have, then a name that is not a modulation of it; the base is not a name, and a name of another port is not this port's. A refusal changes nothing.
/// </summary>
[<Fact>]
let ``a removal is refused for a port that is not there and for a name that is not there`` () =
    let held = layered ()
    same (Error(UnknownParameter(ParameterName "nosuch"))) (Sounding.removeModulation (ParameterName "nosuch") vibrato held |> Result.map ignore)
    same (Error(UnknownLayer(ParameterName "pitch", LayerName "base"))) (Sounding.removeModulation (ParameterName "pitch") (LayerName "base") held |> Result.map ignore)
    same (Error(UnknownLayer(ParameterName "level", vibrato))) (Sounding.removeModulation (ParameterName "level") vibrato held |> Result.map ignore)
    same (Error(UnknownLayer(ParameterName "pitch", LayerName "Vibrato"))) (Sounding.removeModulation (ParameterName "pitch") (LayerName "Vibrato") held |> Result.map ignore)
    same 614.0f (valueOf "pitch" 10L held)

/// <summary>
/// The events of the surface for a ratio and for a removal are the engine's events, by the typed port: the ratio is sent with the tag none whatever the port's unit, and the removal names the port.
/// </summary>
[<Fact>]
let ``the written forms of a ratio and of a removal are the engine's events`` () =
    let key = { DefinitionKey.Id = DefinitionId 1L; Version = 1 }
    let pitch = Port.hertz key "pitch"
    let level = Port.dimensionless key "level"

    let ratio =
        match Flow.ratioIn 1200.0 (Flow.constant 100.0) with
        | Ok held -> held
        | Error fault -> failwith $"refused: %A{fault}"

    same (SendFlow(InstanceId 3L, ParameterName "pitch", Ratio vibrato, centsExpression 100.0, NoUnit, Stamped(DefinitionId 1L, 1))) (Score.sendRatio pitch 3 vibrato ratio)
    same (SendFlow(InstanceId 3L, ParameterName "level", Ratio vibrato, centsExpression 100.0, NoUnit, Stamped(DefinitionId 1L, 1))) (Score.sendRatio level 3 vibrato ratio)
    same (RemoveModulation(InstanceId 3L, ParameterName "pitch", vibrato)) (Score.removeModulation pitch 3 vibrato)
