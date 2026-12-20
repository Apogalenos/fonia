module Fonia.Surface.Tests.SteerTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Surface.Tests.Support

/// <summary>
/// The steered parameter of a port in hertz, written out by hand.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="role">The port's role.</param>
/// <returns>The parameter with its unit as data in hertz.</returns>
let private hertzSteered name role =
    { SteeredName = name; SteeredRole = role; SteeredUnit = Fonia.Flow.InHertz }

/// <summary>
/// The expression of a flow made by the older module.
/// </summary>
/// <param name="flow">The flow.</param>
/// <returns>The expression with no unit.</returns>
let private expressionOfOld flow = Fonia.Flow.Flow.expression flow

/// <summary>
/// The tempo map of 120 a minute, or a failure of the test when it is refused.
/// </summary>
/// <returns>The map.</returns>
let private steady () =
    match TempoMap.make 120.0<bpm> [] with
    | Ok map -> map
    | Error faults -> failwithf "the oracle's own tempo map was refused: %A" faults

/// <summary>
/// Checks that the steered parameter of an act is the port's name and role, and the unit of the role as data: a cut-off is in hertz, a level has none.
/// </summary>
[<Fact>]
let ``a port as the steered parameter carries its name, its role and its unit`` () =
    same (hertzSteered "cutoff" Fonia.Patch.Role.Frequency) (Steered.ofPort Port.cutoff)
    same (hertzSteered "pitch" Fonia.Patch.Role.Frequency) (Steered.ofPort Port.pitch)
    same { SteeredName = "level"; SteeredRole = Fonia.Patch.Role.Level; SteeredUnit = Fonia.Flow.NoUnit } (Steered.ofPort Port.level)
    same { SteeredName = "grit"; SteeredRole = Fonia.Patch.Role.Factor; SteeredUnit = Fonia.Flow.NoUnit } (Steered.ofPort(Port.dimensionless "grit"))

/// <summary>
/// Checks that towards is an act of the base with the journey of the move, and that the move completes to the older flow.
/// </summary>
[<Fact>]
let ``towards is the base moving, the journey of the move`` () =
    let swell =
        Flow.towards 4000.0<Hz>
        |> Flow.lastingBeats 8.0<beat>
        |> Flow.ease Ease.smooth

    let act = Steer.towards Port.cutoff swell
    same (Act.Towards(Steered.ofPort Port.cutoff, Journey.ofMovement swell)) act
    same (Error [ FlowFault.TempoMissing ]) (Act.expression act)

    same
        (Ok(Some(expressionOfOld (Fonia.Flow.Flow.fromNow 4000.0<Hz> 4.0<s> Fonia.Flow.Ease.smooth))))
        (Act.expressionAt (steady ()) Beats.zero act)

/// <summary>
/// Checks that set is the base set to a value for ever: the older constant flow.
/// </summary>
[<Fact>]
let ``set is the base held at a value`` () =
    let act = Steer.set Port.cutoff 800.0<Hz>
    same (Act.Set(Steered.ofPort Port.cutoff, expressionOfOld (Fonia.Flow.Flow.constant 800.0<Hz>))) act
    same (Ok(Some(expressionOfOld (Fonia.Flow.Flow.constant 800.0<Hz>)))) (Act.expression act)
    same (Ok(Some(expressionOfOld (Fonia.Flow.Flow.constant 0.5)))) (Act.expression (Steer.set Port.level 0.5))

/// <summary>
/// Checks that modulate adds a named layer holding the flow's expression, and that the layer's name is the one given.
/// </summary>
[<Fact>]
let ``modulate is a named layer holding the flow`` () =
    let tremolo = Layer.named "tremolo"
    let flow = Flow.sine 5.0<Hz> |> Flow.scale 0.2

    let act = Steer.modulate Port.level tremolo flow
    same (Act.Modulate(Steered.ofPort Port.level, tremolo, expressionOfOld flow)) act
    same (Ok(Some(expressionOfOld flow))) (Act.expression act)

/// <summary>
/// Checks that unmodulate names the layer taken away and holds no flow.
/// </summary>
[<Fact>]
let ``unmodulate is a named layer taken away`` () =
    let vibrato = Layer.named "vibrato"
    let act = Steer.unmodulate Port.pitch vibrato
    same (Act.Unmodulate(Steered.ofPort Port.pitch, vibrato)) act
    same (Ok None) (Act.expression act)
    same (Ok None) (Act.expressionAt (steady ()) Beats.zero act)
    same true (act <> Steer.unmodulate Port.pitch (Layer.named "other"))
    same true (act <> Steer.unmodulate Port.cutoff vibrato)

/// <summary>
/// Checks that a bend holds the cents flow's expression and the layer, as the type of the act, whatever the engine later does with it.
/// </summary>
[<Fact>]
let ``a bend act holds a layer and the expression of a flow in cents`` () =
    let vibrato = Layer.named "vibrato"
    let wobble = Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>
    let act = Act.Bend(Steered.ofPort Port.pitch, vibrato, expressionOfOld wobble)
    same (Ok(Some(expressionOfOld wobble))) (Act.expression act)
    same (Steered.ofPort Port.pitch) (Act.steered act)

/// <summary>
/// Checks that the steered parameter of every act is the port's.
/// </summary>
[<Fact>]
let ``every act steers the parameter of its port`` () =
    let vibrato = Layer.named "vibrato"
    let flow = Flow.sine 5.0<Hz> |> Flow.scale 3.0<Hz>

    let acts =
        [ Steer.towards Port.pitch (Flow.towards 440.0<Hz> |> Flow.lasting 1.0<s>)
          Steer.set Port.pitch 220.0<Hz>
          Steer.modulate Port.pitch vibrato flow
          Steer.unmodulate Port.pitch vibrato ]

    same [ for _ in acts -> Steered.ofPort Port.pitch ] (acts |> List.map Act.steered)

/// <summary>
/// Checks that acts of ports of different units are one type and so one list, with their times, and that a list of them is compared by equality.
/// </summary>
[<Fact>]
let ``acts in hertz and with no unit make one list`` () =
    let vibrato = Layer.named "vibrato"

    let steering =
        [ 0.0<beat>, Steer.towards Port.cutoff (Flow.towards 4000.0<Hz> |> Flow.lastingBeats 8.0<beat>)
          4.0<beat>, Steer.set Port.level 0.5
          12.0<beat>, Steer.unmodulate Port.pitch vibrato ]

    same 3 (List.length steering)
    same steering steering

/// <summary>
/// Checks that bend is the act of a named layer of a ratio of the pitch: it holds the port, the layer and the expression of the flow in cents, as the type of the act holds them.
/// </summary>
[<Fact>]
let ``bend is the act of a named layer holding the flow in cents`` () =
    let vibrato = Layer.named "vibrato"
    let wobble = Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>
    let act = Steer.bend Port.pitch vibrato wobble
    same (Act.Bend(Steered.ofPort Port.pitch, vibrato, expressionOfOld wobble)) act
    same (Ok(Some(expressionOfOld wobble))) (Act.expression act)
    same true (act <> Steer.bend Port.pitch (Layer.named "other") wobble)
    same true (act <> Steer.bend Port.cutoff vibrato wobble)
    same true (act <> Steer.modulate Port.pitch vibrato (Flow.sine 5.0<Hz> |> Flow.scale 12.0<Hz>))
