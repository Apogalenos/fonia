namespace Fonia.Device

/// <summary>
/// What a figure of latency covers.
/// </summary>
/// <remarks>
/// Queue: the frames handed to the system ahead of time that wait before those the other figures cover.
/// </remarks>
type Covers =
    | Buffer
    | Device
    | SafetyOffset
    | Stream
    | Queue

/// <summary>
/// An amount of time as the system gives it: in frames, or in seconds.
/// </summary>
type Amount =
    | InFrames of frames: int
    | InSeconds of seconds: float

/// <summary>
/// One figure the system reports, and what it covers.
/// </summary>
type Figure =
    {
        /// What the figure covers.
        Covers: Covers
        /// How much.
        Amount: Amount
    }

/// <summary>
/// Why a list of figures is not a latency.
/// </summary>
type LatencyRefusal =
    | NoFigure
    | FigureNotPositive of figure: Figure
    | FigureNotFinite of figure: Figure

/// <summary>
/// The latency a system reports: at least one figure, each positive and finite.
/// </summary>
/// <remarks>
/// The representation is private: the one maker, Latency.create, checks the invariant once.
/// </remarks>
type Latency =
    private
        {
            /// The figures, in the order given.
            Parts: Figure list
        }

module Latency =

    /// <summary>
    /// Checks one figure.
    /// </summary>
    /// <param name="figure">The figure.</param>
    /// <returns>Unit, or why the figure is not a latency.</returns>
    let private checkFigure figure =
        match figure.Amount with
        | InFrames frames when frames < 1 -> Error(FigureNotPositive figure)
        | InFrames _ -> Ok()
        | InSeconds seconds when System.Double.IsNaN seconds || System.Double.IsInfinity seconds -> Error(FigureNotFinite figure)
        | InSeconds seconds when seconds <= 0.0 -> Error(FigureNotPositive figure)
        | InSeconds _ -> Ok()

    /// <summary>
    /// Makes a latency from the figures a system reports.
    /// </summary>
    /// <param name="figures">The figures.</param>
    /// <returns>The latency, or the first figure that is not positive and finite, or that there is none.</returns>
    let create figures =
        match figures with
        | [] -> Error NoFigure
        | _ ->
            figures
            |> List.map checkFigure
            |> List.tryPick (function
                | Error refusal -> Some refusal
                | Ok() -> None)
            |> function
                | Some refusal -> Error refusal
                | None -> Ok { Parts = figures }

    /// <summary>
    /// The figures of a latency, in the order they were given.
    /// </summary>
    /// <param name="latency">The latency.</param>
    /// <returns>The figures.</returns>
    let figures latency = latency.Parts

    /// <summary>
    /// The whole latency in frames at a rate: the figures added, a figure in seconds rounded up after the sum.
    /// </summary>
    /// <param name="rate">The granted rate in hertz.</param>
    /// <param name="latency">The latency.</param>
    /// <returns>The frames, at least one for a positive rate.</returns>
    /// <remarks>A report of the latency, nothing more: the ring's length is ADR-0004's open point and a matter for measurement. A tolerance of a millionth of a frame keeps the sum of seconds from gaining a frame by rounding error.</remarks>
    let frames rate latency =
        let framePart, secondPart =
            latency.Parts
            |> List.fold
                (fun (inFrames, inSeconds) figure ->
                    match figure.Amount with
                    | InFrames frames -> inFrames + frames, inSeconds
                    | InSeconds seconds -> inFrames, inSeconds + seconds)
                (0, 0.0)

        framePart + int (ceil (secondPart * float rate - 1e-6))

/// <summary>
/// What a device says of its latency now.
/// </summary>
type LatencyAnswer =
    | LatencyReported of Latency
    | LatencyNotReported
    | LatencyNotYetKnown
