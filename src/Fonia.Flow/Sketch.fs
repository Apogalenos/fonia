namespace Fonia.Flow

open System
open System.Globalization

module internal Sketch =

    let private bars = "▁▂▃▄▅▆▇█"

    let private pointsPerColumn = 16

    /// <summary>
    /// A number written in at most six significant digits, the same on every machine.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The text.</returns>
    let inline private shown value = (float value).ToString("G6", CultureInfo.InvariantCulture)

    /// <summary>
    /// The bar of a value among the sampled least and greatest.
    /// </summary>
    /// <param name="least">The least finite sample.</param>
    /// <param name="greatest">The greatest finite sample.</param>
    /// <param name="value">The sample.</param>
    /// <returns>A question mark for a value that is not finite, a middle bar when all samples are equal, else one of eight.</returns>
    let private barOf least greatest value =
        match Single.IsFinite value, least = greatest with
        | false, _ -> '?'
        | true, true -> bars[3]
        | true, false -> bars[min 7 (int (8.0 * (float value - float least) / (float greatest - float least)))]

    /// <summary>
    /// The text under the bars: where the least and the greatest fall, and what was proven against what was sampled.
    /// </summary>
    /// <param name="seconds">The seconds of each sampled point.</param>
    /// <param name="values">The sampled values.</param>
    /// <param name="bounds">What the form proves.</param>
    /// <returns>The last two lines.</returns>
    let private findings seconds values bounds =
        let points = Array.length values
        let finite = values |> Array.indexed |> Array.filter (fun (_, value) -> Single.IsFinite value)

        let where =
            match Array.isEmpty finite with
            | true -> None
            | false -> Some(Array.minBy snd finite, Array.maxBy snd finite)

        let located =
            match where with
            | None -> "least and greatest: none, no sample is finite"
            | Some((lowAt, low), (highAt, high)) ->
                $"least {shown low} at {shown (Array.item lowAt seconds)} s, greatest {shown high} at {shown (Array.item highAt seconds)} s"

        let sampledSubject =
            match where with
            | None -> ""
            | Some _ -> "least and greatest "

        let proof =
            match bounds with
            | Some(low, high) when low = high -> $"proven constant {shown low}; {points} points sampled"
            | Some(low, high) -> $"proven within {shown low} to {shown high}; least and greatest sampled over {points} points"
            | None -> $"nothing proven; {sampledSubject}sampled over {points} points"

        located, proof

    /// <summary>
    /// The text of a sketch of an expression.
    /// </summary>
    /// <param name="label">The name of the unit.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="window">The seconds looked at.</param>
    /// <param name="columns">The count of columns.</param>
    /// <param name="expression">The expression.</param>
    /// <returns>The text, or why there is none.</returns>
    let draw label rate window columns expression =
        let (Fonia.Primitives.SampleRate.Hertz hertz) = rate
        let width = max 1 columns
        let points = width * pointsPerColumn

        Fonia.Primitives.Duration.samples rate window
        |> Result.mapError DurationRefused
        |> Result.bind (fun total ->
            Plan.compile rate expression
            |> Result.map (fun plan ->
                let scratch = Evaluation.scratch plan 1
                let place index = int64 total * int64 index / int64 points
                let values = Array.init points (fun index -> Evaluation.valueAt plan scratch 0L (place index))

                let seconds = Array.init points (fun index -> float (place index) / float hertz)
                let finite = values |> Array.filter Single.IsFinite
                let least = if Array.isEmpty finite then 0.0f else Array.min finite
                let greatest = if Array.isEmpty finite then 0.0f else Array.max finite
                let row = String(Array.init width (fun column -> barOf least greatest (Array.item (column * pointsPerColumn) values)))
                let located, proof = findings seconds values (Expressions.proven expression)
                String.concat "\n" [ $"{label} over {shown window} s, columns {width}"; row; located; proof ]))
