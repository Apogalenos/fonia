namespace Fonia

module Flow =

    /// <summary>
    /// A move from where the parameter is now to a value: the first step of a move, which then gets its length and its ease.
    /// </summary>
    /// <param name="aim">The value the move ends at, with its unit.</param>
    /// <returns>The move, which starts from where the parameter is now, has no length yet and is linear.</returns>
    /// <remarks>
    /// Stands on the older `Flow.fromNow` once a length is given and the move is completed.
    /// </remarks>
    /// <example>
    /// <code>
    /// let move = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lasting 2.0&lt;s&gt;
    /// </code>
    /// </example>
    let towards aim =
        { Aim = aim
          Beginning = Beginning.Now
          Lasting = None
          Easing = Fonia.Flow.Ease.linear }

    /// <summary>
    /// A move between two stated values: the first step of a move that starts from a value of its own.
    /// </summary>
    /// <param name="start">The value the move starts from.</param>
    /// <param name="finish">The value the move ends at, which is then kept.</param>
    /// <returns>The move, which has no length yet and is linear.</returns>
    /// <remarks>
    /// Stands on the older `Flow.between` once a length is given and the move is completed.
    /// </remarks>
    /// <example>
    /// <code>
    /// let move = Flow.between 200.0&lt;Hz&gt; 4000.0&lt;Hz&gt; |> Flow.lasting 2.0&lt;s&gt;
    /// </code>
    /// </example>
    let between start finish =
        { towards finish with Beginning = Beginning.From start }

    /// <summary>
    /// Gives a move its length in seconds, replacing a length given before.
    /// </summary>
    /// <param name="length">The seconds the move lasts.</param>
    /// <param name="movement">The move.</param>
    /// <returns>The move with its length.</returns>
    /// <example>
    /// <code>
    /// let move = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lasting 0.3&lt;s&gt;
    /// </code>
    /// </example>
    let lasting length movement =
        { movement with Lasting = Some(Interval.Seconds length) }

    /// <summary>
    /// Gives a move its length in beats, replacing a length given before; the beats become seconds only when a tempo is known.
    /// </summary>
    /// <param name="length">The beats the move lasts.</param>
    /// <param name="movement">The move.</param>
    /// <returns>The move with its length, still in beats.</returns>
    /// <example>
    /// <code>
    /// let move = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lastingBeats 8.0&lt;beat&gt;
    /// </code>
    /// </example>
    let lastingBeats length movement =
        { movement with Lasting = Some(Interval.Beats length) }

    /// <summary>
    /// Gives a move the shape of its ease, replacing one given before.
    /// </summary>
    /// <param name="shape">The ease, from the module Ease.</param>
    /// <param name="movement">The move.</param>
    /// <returns>The move with its ease.</returns>
    /// <example>
    /// <code>
    /// let move = Flow.towards 4000.0&lt;Hz&gt; |> Flow.ease Ease.smooth
    /// </code>
    /// </example>
    let ease shape movement = { movement with Easing = shape }

    /// <summary>
    /// A sine of a steady frequency, between minus one and one, with no unit until it is scaled.
    /// </summary>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The flow, which is the older `Flow.sine`.</returns>
    /// <example>
    /// <code>
    /// let shape = Flow.sine 5.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let sine frequency = Fonia.Flow.Flow.sine frequency

    /// <summary>
    /// A flow with no unit scaled to a unit: what one stands for.
    /// </summary>
    /// <param name="amount">The value one stands for, with its unit.</param>
    /// <param name="shape">The flow with no unit.</param>
    /// <returns>The flow in the unit of the amount, which is the older `Flow.scale`.</returns>
    /// <example>
    /// <code>
    /// let wobble = Flow.sine 5.0&lt;Hz&gt; |> Flow.scale 12.0&lt;cent&gt;
    /// </code>
    /// </example>
    let scale amount shape = Fonia.Flow.Flow.scale amount shape

    /// <summary>
    /// The flow of a move, given the unit of its aim as a type.
    /// </summary>
    /// <param name="movement">The move.</param>
    /// <param name="expression">The expression of its journey.</param>
    /// <returns>The flow.</returns>
    let private flowOf movement expression =
        Fonia.Flow.Flow.readLike (Fonia.Flow.Flow.constant movement.Aim) expression

    /// <summary>
    /// Completes a move whose length is in seconds into a flow.
    /// </summary>
    /// <param name="movement">The move.</param>
    /// <returns>The flow, or every fault found together: a length missing, not above nothing, or in beats with no tempo; an aim or a start that is not finite.</returns>
    /// <remarks>
    /// A move from now is the older `Flow.fromNow` of the same aim, length and ease; a move from a stated value is the older `Flow.between`.
    /// </remarks>
    /// <example>
    /// <code>
    /// let flow = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lasting 2.0&lt;s&gt; |> Flow.complete
    /// </code>
    /// </example>
    let complete movement =
        movement
        |> Journey.ofMovement
        |> Journey.expression
        |> Result.map (flowOf movement)

    /// <summary>
    /// Completes a move into a flow at a position of a tempo map: a length in beats becomes the exact seconds between its two boundaries, rounded once.
    /// </summary>
    /// <param name="map">The tempo map of the phrase.</param>
    /// <param name="position">The position in beats the move starts at.</param>
    /// <param name="movement">The move.</param>
    /// <returns>The flow, or every fault found together.</returns>
    /// <example>
    /// <code>
    /// let flow =
    ///     TempoMap.make 120.0&lt;bpm&gt; []
    ///     |> Result.map (fun map ->
    ///         Flow.towards 4000.0&lt;Hz&gt;
    ///         |> Flow.lastingBeats 8.0&lt;beat&gt;
    ///         |> Flow.completeAt map Beats.zero)
    /// </code>
    /// </example>
    let completeAt map position movement =
        movement
        |> Journey.ofMovement
        |> Journey.expressionAt map position
        |> Result.map (flowOf movement)
