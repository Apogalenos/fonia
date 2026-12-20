namespace Fonia

module Steer =

    /// <summary>
    /// A value that must have the unit of a port, tied by a list that holds both.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <param name="value">The value.</param>
    /// <returns>The value, which the compiler has seen to be in the port's unit.</returns>
    let private tied port value = List.head [ value; port.Default ]

    /// <summary>
    /// A flow that must have the unit of a port, tied by a list that holds both.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <param name="flow">The flow.</param>
    /// <returns>The flow, which the compiler has seen to be in the port's unit.</returns>
    let private tiedFlow port flow =
        List.head [ flow; Fonia.Flow.Flow.constant port.Default ]

    /// <summary>
    /// The base of a parameter moves from where it is to a value: the act of a move being specified.
    /// </summary>
    /// <param name="port">The port steered, whose unit the move must have.</param>
    /// <param name="movement">The move, with its length and its ease.</param>
    /// <returns>The act, which holds the move with its unit erased.</returns>
    /// <remarks>
    /// The move is completed where the act is placed, when the length in beats has a tempo.
    /// </remarks>
    /// <example>
    /// <code>
    /// let act = Steer.towards Port.cutoff (Flow.towards 4000.0&lt;Hz&gt; |> Flow.lasting 2.0&lt;s&gt;)
    /// </code>
    /// </example>
    let towards port movement =
        Act.Towards(Steered.ofPort port, Journey.ofMovement { movement with Aim = tied port movement.Aim })

    /// <summary>
    /// The base of a parameter is held at a value.
    /// </summary>
    /// <param name="port">The port steered, whose unit the value must have.</param>
    /// <param name="value">The value, with its unit.</param>
    /// <returns>The act, which holds the constant flow of the value.</returns>
    /// <example>
    /// <code>
    /// let act = Steer.set Port.cutoff 800.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let set port value =
        Act.Set(Steered.ofPort port, Fonia.Flow.Flow.expression (Fonia.Flow.Flow.constant (tied port value)))

    /// <summary>
    /// A named layer is added to a parameter, or replaced if it is there: a flow of the port's unit that is added to the base.
    /// </summary>
    /// <param name="port">The port steered, whose unit the flow must have.</param>
    /// <param name="layer">The layer, written once with `Layer.named`.</param>
    /// <param name="flow">The flow the layer holds.</param>
    /// <returns>The act, which holds the flow's expression with its unit erased.</returns>
    /// <remarks>
    /// When steered through a phrase the layer starts at each note's own start: one voice, one modulator, so two notes that overlap do not share the phase of the modulator.
    /// </remarks>
    /// <example>
    /// <code>
    /// let act = Steer.modulate Port.cutoff (Layer.named "wah") (Flow.sine 2.0&lt;Hz&gt; |> Flow.scale 300.0&lt;Hz&gt;)
    /// </code>
    /// </example>
    let modulate port layer flow =
        Act.Modulate(Steered.ofPort port, layer, Fonia.Flow.Flow.expression (tiedFlow port flow))

    /// <summary>
    /// A named layer is taken away from a parameter.
    /// </summary>
    /// <param name="port">The port steered.</param>
    /// <param name="layer">The layer, which the same value named when it was added.</param>
    /// <returns>The act.</returns>
    /// <example>
    /// <code>
    /// let act = Steer.unmodulate Port.cutoff (Layer.named "wah")
    /// </code>
    /// </example>
    let unmodulate port layer = Act.Unmodulate(Steered.ofPort port, layer)

    /// <summary>
    /// A port that must be in hertz, tied by a list that holds it beside the standard pitch.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The port, which the compiler has seen to be in hertz.</returns>
    let private inHertz port = List.head [ port; Port.pitch ]

    /// <summary>
    /// A named layer of a ratio is added to a parameter in hertz, or replaced if it is there: a bend of the pitch, a flow in cents.
    /// </summary>
    /// <param name="port">The port steered, which must be in hertz: a port with no unit does not compile.</param>
    /// <param name="layer">The layer, written once with `Layer.named`.</param>
    /// <param name="flow">The bend, a flow in cents.</param>
    /// <returns>The act, which holds the flow's expression in cents; where a phrase is compiled it becomes the engine's ratio layer, two to the power of the cents over twelve hundred, which multiplies the base and the additive layers.</returns>
    /// <remarks>
    /// A layer starts at each note's own start when it is steered through a phrase: one voice, one modulator, so two notes that overlap do not share the phase of the modulator. A ratio follows the base: a bend of 12 cents is a hundredth of a semitone above wherever the pitch is, even while it glides. A name is one layer of one kind: `Steer.modulate` and `Steer.bend` of the same name on the same port are refused when the phrase is compiled. A layer is taken away with `Steer.unmodulate`; to take it away without a click, first send it a flow to zero cents and take it away when that move is over, because a layer taken away at a value other than zero jumps.
    /// </remarks>
    /// <example>
    /// <code>
    /// let act = Steer.bend Port.pitch (Layer.named "vibrato") (Flow.sine 5.0&lt;Hz&gt; |> Flow.scale 12.0&lt;cent&gt;)
    /// </code>
    /// </example>
    let bend port layer flow =
        Act.Bend(
            Steered.ofPort (inHertz port),
            layer,
            Fonia.Flow.Flow.expression (List.head [ flow; Fonia.Flow.Flow.constant 0.0<cent> ])
        )
