namespace Fonia.Music

open System.Numerics
open Fonia

/// <summary>
/// What a quantity of time is, so that a refusal says which one it concerned.
/// </summary>
type Quantity =
    | Position
    | Length
    | BeatsPerMinute
    | BarLength
    | BarCount

/// <summary>
/// Why a quantity of musical time is refused.
/// </summary>
type TimeFault =
    | NotANumber of quantity: Quantity
    | Infinite of quantity: Quantity
    | Negative of quantity: Quantity
    | NotPositive of quantity: Quantity
    | ChangeNotAfterPrevious of beat: float<beat>
    | RateNotPositive of rate: int
    | BeyondRange

module internal Quantities =

    /// <summary>
    /// The exact value of a finite float64, or the refusal that says why it has none.
    /// </summary>
    /// <param name="quantity">What the number measures.</param>
    /// <param name="value">The float64.</param>
    /// <returns>The exact fraction, or not a number, or infinite.</returns>
    let exactly quantity value =
        match Rational.ofFloat value with
        | Some exact -> Ok exact
        | None when System.Double.IsNaN value -> Error(NotANumber quantity)
        | None -> Error(Infinite quantity)

    /// <summary>
    /// The exact value of a float64 that is not below zero (minus zero is zero).
    /// </summary>
    /// <param name="quantity">What the number measures.</param>
    /// <param name="value">The float64.</param>
    /// <returns>The exact fraction, or the refusal.</returns>
    let notBelowZero quantity value =
        match exactly quantity value with
        | Ok exact when Rational.compare exact Rational.zero < 0 -> Error(Negative quantity)
        | other -> other

    /// <summary>
    /// The exact value of a float64 that is above zero.
    /// </summary>
    /// <param name="quantity">What the number measures.</param>
    /// <param name="value">The float64.</param>
    /// <returns>The exact fraction, or the refusal.</returns>
    let aboveZero quantity value =
        match exactly quantity value with
        | Ok exact when Rational.compare exact Rational.zero <= 0 -> Error(NotPositive quantity)
        | other -> other

    /// <summary>
    /// The faults of a result, as a list.
    /// </summary>
    /// <param name="result">The result.</param>
    /// <returns>The fault, or none.</returns>
    let faultsOf result =
        match result with
        | Error fault -> [ fault ]
        | Ok _ -> []

/// <summary>
/// A position or a length in beats: an exact fraction, not below zero.
/// </summary>
/// <remarks>
/// A float64 number of beats is taken as the exact value it is, so <c>0.1&lt;beat&gt;</c> is not a tenth of a beat but the
/// nearest binary fraction to it; a third of a beat is exact only as a fraction (<c>Beats.ofRational</c>).
/// </remarks>
[<NoComparison>]
type Beats = private Beats of Rational

module Beats =

    let zero = Beats Rational.zero

    /// <summary>
    /// A position in beats, taken exactly.
    /// </summary>
    /// <param name="beats">The beats from the start, finite and not below zero.</param>
    /// <returns>The position, or the refusal.</returns>
    /// <example><code>Beats.position 8.0&lt;beat&gt;</code></example>
    let position beats =
        Quantities.notBelowZero Position (beats / 1.0<beat>) |> Result.map Beats

    /// <summary>
    /// A length in beats, taken exactly.
    /// </summary>
    /// <param name="beats">The beats, finite and not below zero.</param>
    /// <returns>The length, or the refusal.</returns>
    /// <example><code>Beats.length 0.5&lt;beat&gt;</code></example>
    let length beats =
        Quantities.notBelowZero Length (beats / 1.0<beat>) |> Result.map Beats

    /// <summary>
    /// A number of beats given as an exact fraction, for the divisions a float64 cannot hold, such as a third.
    /// </summary>
    /// <param name="exact">The fraction, not below zero.</param>
    /// <returns>The beats, or the refusal.</returns>
    /// <example><code>Rational.make 1I 3I |> Option.map Beats.ofRational</code></example>
    let ofRational exact =
        match Rational.compare exact Rational.zero < 0 with
        | true -> Error(Negative Position)
        | false -> Ok(Beats exact)

    /// <summary>
    /// The exact sum of two numbers of beats.
    /// </summary>
    /// <param name="first">The first.</param>
    /// <param name="second">The second.</param>
    /// <returns>The sum, exact whatever the grouping.</returns>
    /// <example><code>Beats.add Beats.zero Beats.zero</code></example>
    let add (Beats first) (Beats second) = Beats(Rational.add first second)

    /// <summary>
    /// The exact fraction of a number of beats, to match on.
    /// </summary>
    /// <param name="exact">The beats.</param>
    /// <returns>The fraction.</returns>
    let (|Exact|) (Beats exact) = exact

    /// <summary>
    /// The order of two numbers of beats.
    /// </summary>
    /// <param name="first">The first.</param>
    /// <param name="second">The second.</param>
    /// <returns>Below zero, zero or above zero as the first is before, with or after the second.</returns>
    /// <example><code>Beats.compare Beats.zero Beats.zero = 0</code></example>
    let compare (Beats first) (Beats second) = Rational.compare first second

/// <summary>
/// A tempo: the exact seconds one beat lasts, 60 over the beats per minute.
/// </summary>
[<NoComparison>]
type Tempo = private Tempo of secondsPerBeat: Rational

module Tempo =

    /// <summary>
    /// A tempo from beats per minute, taken exactly: 124 is 60 over 124 seconds a beat, a rational.
    /// </summary>
    /// <param name="bpm">The beats per minute, finite and above zero.</param>
    /// <returns>The tempo, or the refusal (zero, negative, not a number or infinite).</returns>
    /// <example><code>Tempo.ofBpm 124.0&lt;bpm&gt;</code></example>
    let ofBpm bpm =
        match Quantities.aboveZero BeatsPerMinute (bpm / 1.0<bpm>) with
        | Error fault -> Error fault
        | Ok exact ->
            match Rational.divide (Rational.ofInteger 60I) exact with
            | Some perBeat -> Ok(Tempo perBeat)
            | None -> Error(NotPositive BeatsPerMinute)

/// <summary>
/// A tempo map: a first tempo and the tempos that take over at stated beats, each constant until the next. A gradual change
/// is not in this map.
/// </summary>
[<NoComparison>]
type TempoMap = private TempoMap of first: Tempo * changes: (Beats * Tempo) list

module TempoMap =

    /// <summary>
    /// The map of one tempo for ever.
    /// </summary>
    /// <param name="tempo">The tempo.</param>
    /// <returns>The map.</returns>
    /// <example><code>Tempo.ofBpm 124.0&lt;bpm&gt; |> Result.map TempoMap.constant</code></example>
    let constant tempo = TempoMap(tempo, [])

    /// <summary>
    /// A change as stated, checked: the beat of a position and the tempo.
    /// </summary>
    /// <param name="beat">The beat at which the tempo takes over.</param>
    /// <param name="bpm">The tempo in beats per minute.</param>
    /// <returns>The change, or every fault of the two.</returns>
    let private stated (beat, bpm) =
        match Beats.position beat, Tempo.ofBpm bpm with
        | Ok at, Ok tempo -> Ok(beat, at, tempo)
        | position, tempo -> Error(Quantities.faultsOf position @ Quantities.faultsOf tempo)

    /// <summary>
    /// A tempo map from the first tempo and the changes at stated beats.
    /// </summary>
    /// <param name="first">The beats per minute from the start.</param>
    /// <param name="changes">Each beat at which a tempo takes over, and the beats per minute, the beats strictly increasing and above zero.</param>
    /// <returns>The map, or every fault found together, in the order of the arguments.</returns>
    /// <example><code>TempoMap.make 124.0&lt;bpm&gt; [ 16.0&lt;beat&gt;, 140.0&lt;bpm&gt; ]</code></example>
    let make first changes =
        let tempo = Tempo.ofBpm first
        let results = changes |> List.map stated
        let faults = Quantities.faultsOf tempo @ (results |> List.collect (function Error faults -> faults | Ok _ -> []))
        let kept = results |> List.choose Result.toOption
        let ats = kept |> List.map (fun (_, at, _) -> at)

        let outOfOrder =
            List.zip (List.truncate (List.length kept) (Beats.zero :: ats)) kept
            |> List.choose (fun (before, (beat, at, _)) ->
                match Beats.compare at before <= 0 with
                | true -> Some(ChangeNotAfterPrevious beat)
                | false -> None)

        match tempo, faults @ outOfOrder with
        | Ok initial, [] -> Ok(TempoMap(initial, kept |> List.map (fun (_, at, change) -> at, change)))
        | _, found -> Error found

    /// <summary>
    /// The exact seconds at which a position in beats falls: each stretch of constant tempo adds its beats before the position times its seconds a beat.
    /// </summary>
    /// <param name="first">The first tempo of the map.</param>
    /// <param name="changes">The tempos that take over, each at its beat.</param>
    /// <param name="position">The position in beats, taken apart.</param>
    /// <returns>The seconds as an exact fraction.</returns>
    /// <example><code>TempoMap.seconds map position</code></example>
    let seconds (TempoMap(first, changes)) (Beats position) =
        let stretches = (Beats.zero, first) :: changes
        let finishes = (changes |> List.map (fst >> Some)) @ [ None ]

        List.zip stretches finishes
        |> List.fold
            (fun total ((Beats start, Tempo perBeat), finish) ->
                let stop =
                    match finish with
                    | Some(Beats next) when Rational.compare next position < 0 -> next
                    | _ -> position

                match Rational.compare stop start > 0 with
                | true -> Rational.add total (Rational.multiply (Rational.subtract stop start) perBeat)
                | false -> total)
            Rational.zero

    /// <summary>
    /// The sample at which a position in beats falls: the exact seconds times the rate, rounded once to the nearest whole number, halves to even (R5 on exact sums).
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="rate">The sample rate, above zero.</param>
    /// <param name="beats">The position.</param>
    /// <returns>The sample number, or the refusal of a rate not above zero or of a sample beyond 2^62.</returns>
    /// <remarks>
    /// Each boundary is rounded from its own exact value, so a length is the difference of two boundaries and nothing drifts:
    /// the sum of the lengths of consecutive stretches is the whole.
    /// </remarks>
    /// <example><code>position |> TempoMap.samples map 44100&lt;Hz&gt;</code></example>
    let samples map rate beats =
        match rate / 1<Hz> with
        | count when count <= 0 -> Error(RateNotPositive count)
        | count ->
            let nearest = Rational.nearestEven (Rational.multiply (seconds map beats) (Rational.ofInteger (BigInteger count)))

            match nearest >= BigInteger.Pow(2I, 62) with
            | true -> Error BeyondRange
            | false -> Ok(int64 nearest)

/// <summary>
/// A metre: the beats in a bar, above zero, four by default.
/// </summary>
[<NoComparison>]
type Metre = private Metre of beatsPerBar: Rational

module Metre =

    /// <summary>
    /// A metre of a stated number of beats to the bar.
    /// </summary>
    /// <param name="beats">The beats to the bar, finite and above zero.</param>
    /// <returns>The metre, or the refusal.</returns>
    /// <example><code>Metre.make 3.0&lt;beat&gt;</code></example>
    let make beats =
        Quantities.aboveZero BarLength (beats / 1.0<beat>) |> Result.map Metre

    let fourFour = Metre(Rational.ofInteger 4I)

    /// <summary>
    /// A position given as whole or partial bars from the start and beats into the bar: bar 5, beat 2 is four bars and one beat.
    /// </summary>
    /// <param name="perBar">The beats to the bar, taken apart.</param>
    /// <param name="bars">The bars passed since the start, not below zero.</param>
    /// <param name="beat">The beats into the bar, not below zero.</param>
    /// <returns>The position, exactly, or every fault of the two.</returns>
    /// <example><code>Metre.at Metre.fourFour 4.0&lt;bar&gt; 1.0&lt;beat&gt;</code></example>
    let at (Metre perBar) bars beat =
        match Quantities.notBelowZero BarCount (bars / 1.0<bar>), Quantities.notBelowZero Position (beat / 1.0<beat>) with
        | Ok passed, Ok into -> Ok(Beats(Rational.add (Rational.multiply passed perBar) into))
        | passed, into -> Error(Quantities.faultsOf passed @ Quantities.faultsOf into)
