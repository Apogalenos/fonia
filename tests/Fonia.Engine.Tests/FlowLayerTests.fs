module Fonia.Engine.Tests.FlowLayerTests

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
/// A flow in no unit sent to a layer of the level port, which must be accepted.
/// </summary>
/// <param name="layer">The layer.</param>
/// <param name="flow">The flow.</param>
/// <param name="clock">The instance's clock.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part.</returns>
let private levelFlow layer flow clock sounding =
    match Sounding.sendFlow (ParameterName "level") layer (Flow.expressionIn UnitName.dimensionless flow) NoUnit (clock * 1L<sample>) sounding with
    | Ok(changed, _) -> changed
    | Error refusal -> failwith $"a flow of the test is refused: %A{refusal}"

/// <summary>
/// A flow in hertz sent to a layer of the pitch port, which must be accepted.
/// </summary>
/// <param name="layer">The layer.</param>
/// <param name="flow">The flow.</param>
/// <param name="clock">The instance's clock.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part and the expression journalled.</returns>
let private pitchFlow layer flow clock sounding =
    match Sounding.sendFlow (ParameterName "pitch") layer (Flow.expressionIn UnitName.hertz flow) InHertz (clock * 1L<sample>) sounding with
    | Ok both -> both
    | Error refusal -> failwith $"a flow of the test is refused: %A{refusal}"

/// <summary>
/// The refusal of a flow sent to the level port, or the sounding part when it is accepted.
/// </summary>
/// <param name="layer">The layer.</param>
/// <param name="flow">The flow.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The refusal, which must be one.</returns>
let private levelRefusal layer flow sounding =
    match Sounding.sendFlow (ParameterName "level") layer (Flow.expressionIn UnitName.dimensionless flow) NoUnit 0L<sample> sounding with
    | Ok _ -> failwith "a flow was accepted that the test expected refused"
    | Error refusal -> refusal

/// <summary>
/// A flow of one value with no unit.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The flow.</returns>
let private oneFlow value = Flow.constant value

let private small = 3.0e-8

/// <summary>
/// The base replaced under two modulations changes the base and keeps both modulations, and the sum is the base then each modulation in the order of the names.
/// </summary>
[<Fact>]
let ``a base replaced under modulations keeps them and sums in the order of their names`` () =
    let started = startedOf plan []
    let withMods = levelFlow (Modulation(LayerName "b")) (oneFlow 0.25) 0L (levelFlow (Modulation(LayerName "a")) (oneFlow 0.5) 0L started)
    same (bitsOf 1.75f) (bitsOf (valueOf "level" 10L (levelFlow Base (oneFlow 1.0) 0L withMods)))
    same (bitsOf 2.75f) (bitsOf (valueOf "level" 10L (levelFlow Base (oneFlow 2.0) 5L withMods)))
    same (bitsOf 1.0f) (bitsOf (valueOf "level" 10L started))

/// <summary>
/// One modulation replaced under a base changes that modulation alone.
/// </summary>
[<Fact>]
let ``a modulation replaced under a base changes only that modulation`` () =
    let started = levelFlow Base (oneFlow 1.0) 0L (startedOf plan [])
    let both = levelFlow (Modulation(LayerName "b")) (oneFlow 0.25) 0L (levelFlow (Modulation(LayerName "a")) (oneFlow 0.5) 0L started)
    same (bitsOf 1.75f) (bitsOf (valueOf "level" 3L both))
    same (bitsOf 2.25f) (bitsOf (valueOf "level" 3L (levelFlow (Modulation(LayerName "a")) (oneFlow 1.0) 2L both)))
    same (bitsOf 1.5f) (bitsOf (valueOf "level" 3L (levelFlow (Modulation(LayerName "b")) (oneFlow 0.0) 2L both)))

/// <summary>
/// Replacing all of a parameter leaves the flow alone: the base and every modulation are gone.
/// </summary>
[<Fact>]
let ``all replaced leaves the one flow and no modulation`` () =
    let started = levelFlow Base (oneFlow 1.0) 0L (startedOf plan [])
    let both = levelFlow (Modulation(LayerName "b")) (oneFlow 0.25) 0L (levelFlow (Modulation(LayerName "a")) (oneFlow 0.5) 0L started)
    let replaced = levelFlow AllLayers (oneFlow 0.125) 4L both
    same (bitsOf 0.125f) (bitsOf (valueOf "level" 9L replaced))
    same 0 (ParameterSource.modulationsOf (List.item 0 (Sounding.sources replaced)) |> List.length)

/// <summary>
/// Layers too small to change a one alone change it together when summed first: the base is added to each in turn, the order of the names, and the result is the one a sum of the rest first would not give, whichever order the modulations were sent in.
/// </summary>
[<Fact>]
let ``the sum is the base plus each modulation in turn in the order of the names, whatever the order they were sent`` () =
    let started = levelFlow Base (oneFlow 1.0) 0L (startedOf plan [])
    let forward = levelFlow (Modulation(LayerName "b")) (oneFlow small) 0L (levelFlow (Modulation(LayerName "a")) (oneFlow small) 0L started)
    let backward = levelFlow (Modulation(LayerName "a")) (oneFlow small) 0L (levelFlow (Modulation(LayerName "b")) (oneFlow small) 0L started)
    same (bitsOf 1.0f) (bitsOf (valueOf "level" 1L forward))
    same (bitsOf 1.0f) (bitsOf (valueOf "level" 1L backward))

/// <summary>
/// A move from now sent to a modulation that is not there yet starts at nought, and the sum does not move.
/// </summary>
[<Fact>]
let ``a new modulation that starts from now starts from nought`` () =
    let started = levelFlow Base (oneFlow 0.75) 0L (startedOf plan [])
    let next = levelFlow (Modulation(LayerName "new")) (Flow.fromNow 0.5 (Units.seconds 0.01) Ease.linear) 100L started
    same (bitsOf (valueOf "level" 100L started)) (bitsOf (valueOf "level" 100L next))
    same (bitsOf 1.25f) (bitsOf (valueOf "level" 1000L next))

/// <summary>
/// A running line, a running flow and the end of a leg: a move from now sent to the base is continuous at the event's sample bit for bit, at the first and last sample of a leg and at the samples around.
/// </summary>
/// <param name="clock">The clock of the event.</param>
[<Theory>]
[<InlineData(0)>]
[<InlineData(1)>]
[<InlineData(239)>]
[<InlineData(240)>]
[<InlineData(479)>]
[<InlineData(480)>]
[<InlineData(481)>]
[<InlineData(590)>]
[<InlineData(591)>]
[<InlineData(5000)>]
let ``a move from now is continuous at the event whether a line, a flow or a leg runs`` clock =
    let line = rampAt "level" 0.3f 0 480 (startedOf plan [])

    let leg =
        Flow.between 0.1 0.9 (Units.seconds 0.0123) Ease.smooth |> Flow.forSeconds (Units.seconds 0.0123)

    let flowing = levelFlow Base (Flow.sequence [ leg; leg ] (Flow.constant 0.6)) 0L (startedOf plan [])
    let target = Flow.fromNow 0.8 (Units.seconds 0.01) Ease.cubicInOut

    for running in [ line; flowing ] do
        let next = levelFlow Base target clock running
        same (bitsOf (valueOf "level" clock running)) (bitsOf (valueOf "level" clock next))

/// <summary>
/// For any line or flow running and any clock, a move from now sent to the base, to a modulation or to everything is continuous in the sum at the event's sample, bit for bit.
/// </summary>
[<Property(MaxTest = 600)>]
let ``a move from now keeps the sum at the event's sample bit for bit`` () =
    let layers = Gen.elements [ Base; Modulation(LayerName "m"); AllLayers ]
    let clocks = Gen.frequency [ 1, Gen.elements [ 0; 1 ]; 6, Gen.choose (0, 3000) ]
    let targets = Gen.elements [ 0.0; 0.5; 1.0; -3.0; 1.0e-7; 250.0 ]
    let durations = Gen.elements [ 0.001; 0.01; 0.1 ]

    Prop.forAll (Arb.fromGen (Gen.zip (Gen.zip layers clocks) (Gen.zip targets durations))) (fun ((layer, clock), (target, duration)) ->
        let running =
            levelFlow (Modulation(LayerName "m")) (Flow.sine (Units.hertz 5.0) |> Flow.scale 0.1) 7L (levelFlow Base (Flow.fromNow 0.4 (Units.seconds 0.02) Ease.smooth) 3L (startedOf plan []))

        let next = levelFlow layer (Flow.fromNow target (Units.seconds duration) Ease.linear) (int64 clock) running
        let before = valueOf "level" (int64 clock) running

        bitsOf before = bitsOf (valueOf "level" (int64 clock) next))

/// <summary>
/// A flow that does not start from where the parameter is now jumps at the event's sample, by the user's choice: a constant over a running line, and a move from a stated value over a flow.
/// </summary>
[<Fact>]
let ``a flow that does not start from now jumps at the event by choice`` () =
    let line = rampAt "level" 2.0f 0 1000 (startedOf plan [])
    let constant = levelFlow Base (Flow.constant 0.3) 500L line
    same (bitsOf 1.5f) (bitsOf (valueOf "level" 500L line))
    same (bitsOf 0.3f) (bitsOf (valueOf "level" 500L constant))
    let moved = levelFlow Base (Flow.between 5.0 6.0 (Units.seconds 0.01) Ease.linear) 700L constant
    same (bitsOf 0.3f) (bitsOf (valueOf "level" 700L constant))
    same (bitsOf 5.0f) (bitsOf (valueOf "level" 700L moved))

/// <summary>
/// A move from now over a parameter that holds minus zero starts at plus zero: the value at the event is minus zero, the move's first value is the start plus the rise times the ease at nought, which is minus zero plus plus zero, and that is plus zero. The sign of a zero is the one place continuity is not bit for bit.
/// </summary>
[<Fact>]
let ``a move from minus zero starts at plus zero`` () =
    let started = startedOf plan [ "level", -0.0f ]
    let next = levelFlow Base (Flow.fromNow 0.5 (Units.seconds 0.01) Ease.linear) 100L started
    same (bitsOf -0.0f) (bitsOf (valueOf "level" 100L started))
    same (bitsOf 0.0f) (bitsOf (valueOf "level" 100L next))
    same (bitsOf 0.0f) (bitsOf (valueOf "level" 99L next))

/// <summary>
/// A move from now whose rise from where the parameter is would not be finite is refused as a flow with no source, and nothing changes.
/// </summary>
[<Fact>]
let ``a move from now with a rise that is not finite is refused`` () =
    let started = startedOf plan [ "level", -3.0e38f ]

    match levelRefusal Base (Flow.fromNow 3.0e38 (Units.seconds 0.01) Ease.linear) started with
    | FlowRefused(ParameterName "level", RiseNotFinite(target, current)) ->
        same 3.0e38 target
        same -3.0e38f current
    | other -> Assert.Fail $"a rise that is not finite was expected: %A{other}"

    same (bitsOf -3.0e38f) (bitsOf (valueOf "level" 5L started))

/// <summary>
/// A flow's values against the port's role: a base whose proven bounds leave the range is refused as a value not allowed, a modulation only when nothing is proven of it, a flow inside the range is accepted.
/// </summary>
[<Fact>]
let ``a flow is checked against the role of its port by the bounds its form proves`` () =
    let started = startedOf plan []
    let tooHigh = Flow.between (Units.hertz 100.0) (Units.hertz 30000.0) (Units.seconds 0.01) Ease.linear

    match Sounding.sendFlow (ParameterName "pitch") Base (Flow.expressionIn UnitName.hertz tooHigh) InHertz 0L<sample> started with
    | Error(ValueNotAllowed(ParameterName "pitch", value)) -> same 30000.0f value
    | other -> Assert.Fail $"a base out of range was expected refused: %A{other}"

    let vibrato = Flow.sine (Units.hertz 5.0) |> Flow.scale (Units.hertz 6.0)
    let sum = Flow.add (Flow.between (Units.hertz 23000.0) (Units.hertz 23999.0) (Units.seconds 0.01) Ease.linear) vibrato

    match Sounding.sendFlow (ParameterName "pitch") Base (Flow.expressionIn UnitName.hertz sum) InHertz 0L<sample> started with
    | Error(ValueNotAllowed(ParameterName "pitch", value)) -> same 24005.0f value
    | other -> Assert.Fail $"a sum whose proven bounds leave the range was expected refused: %A{other}"

    same 1 (pitchFlow (Modulation(LayerName "vibrato")) vibrato 0L started |> fst |> Sounding.sources |> List.item 1 |> ParameterSource.modulationsOf |> List.length)

    match levelRefusal (Modulation(LayerName "huge")) (Flow.constant 4.0e38) started with
    | ValueNotAllowed(ParameterName "level", value) -> same true (Single.IsNaN value)
    | other -> Assert.Fail $"nothing proven was expected refused: %A{other}"

    match levelRefusal Base (Flow.constant 4.0e38) started with
    | ValueNotAllowed(ParameterName "level", value) -> same true (Single.IsNaN value)
    | other -> Assert.Fail $"nothing proven was expected refused: %A{other}"

/// <summary>
/// A flow in another unit than the port's, and a port the sounding part does not have, are refused with the facts.
/// </summary>
[<Fact>]
let ``a flow in another unit and an unknown port are refused with their facts`` () =
    let started = startedOf plan []

    match Sounding.sendFlow (ParameterName "pitch") Base (Flow.expressionIn UnitName.seconds (Flow.constant (Units.seconds 1.0))) UnitKind.InSeconds 0L<sample> started with
    | Error(WrongUnit(ParameterName "pitch", InHertz, UnitKind.InSeconds)) -> ()
    | other -> Assert.Fail $"a wrong unit was expected: %A{other}"

    match Sounding.sendFlow (ParameterName "nosuch") Base (Flow.expressionIn UnitName.hertz (Flow.constant (Units.hertz 1.0))) InHertz 0L<sample> started with
    | Error(UnknownParameter(ParameterName "nosuch")) -> ()
    | other -> Assert.Fail $"an unknown port was expected: %A{other}"

/// <summary>
/// A move from now of no duration is a jump to its target at the event's sample, as a ramp of no duration is.
/// </summary>
[<Fact>]
let ``a move from now of no duration jumps to its target at the event`` () =
    let started = levelFlow Base (oneFlow 1.0) 0L (startedOf plan [])
    let next = levelFlow Base (Flow.fromNow 0.25 (Units.seconds 0.0) Ease.linear) 40L started
    same (bitsOf 1.0f) (bitsOf (valueOf "level" 40L started))
    same (bitsOf 0.25f) (bitsOf (valueOf "level" 40L next))
