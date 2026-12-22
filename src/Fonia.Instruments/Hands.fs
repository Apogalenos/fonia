module internal Fonia.Instruments.Hands

open System
open System.Numerics
open Fonia.Instruments.Signal
open Fonia.Instruments.Guitar

/// <summary>What two hands play: the notes, and the strings they keep quiet.</summary>
type Score =
    {
        /// The notes.
        Notes: Plucked list
        /// The strings a hand lies on: the string, the first second and the last.
        Quiet: struct (int * float * float) list
    }

let tunedBox =
    let moved =
        Map.ofList
            [ 101.0, struct (100.9, 0.66, 0.70)
              193.0, struct (190.4, 0.75, 0.78)
              229.0, struct (226.6, 0.80, 0.85)
              281.0, struct (285.3, 1.0, 1.0)
              367.0, struct (359.5, 1.0, 1.0) ]
    boxOf 1.6
    |> List.map (fun mode ->
        match Map.tryFind mode.Hertz moved with
        | Some(struct (hertz, held, share)) ->
            { mode with
                Hertz = hertz
                Upward = mode.Upward * held
                Rocking = mode.Rocking * held
                Radiates = mode.Radiates * share / held }
        | None -> mode)

let playedInStrings =
    steelSet |> List.map (fun made -> { made with LowDecay = made.LowDecay * 0.50; HighDecay = made.HighDecay * (0.36 + 0.12 * made.Place) })

let tunedGuitar = { guitarOf 1.6 with Box = tunedBox; Strings = playedInStrings; Knocking = 1.0 }

/// <summary>How much longer a string's path must be so that its first partial is the note over the bridge that moves.</summary>
/// <param name="box">The box.</param>
/// <param name="resistance">The string's resistance to a wave.</param>
/// <param name="follows">How it follows the rise and the rocking of the bridge.</param>
/// <param name="hertz">The note.</param>
/// <returns>The samples, negative for shorter.</returns>
/// <remarks>The bridge sends a wave back as (1 - R Y) / (1 + R Y) of itself, Y being its admittance as this string sees it. The angle of that number is the time the bridge takes or gives, and the path makes up for it, as a saddle set back for each string does on a real guitar.</remarks>
let compensation box resistance follows hertz =
    let struct (rise, rock) = follows
    let admittance =
        box
        |> List.map (fun mode ->
            let share = rise * mode.Upward + rock * mode.Rocking
            Complex(0.0, share * share * tau * hertz) / Complex((tau * mode.Hertz) ** 2.0 - (tau * hertz) ** 2.0, tau * hertz * tau * mode.Hertz / mode.Quality))
        |> List.fold (+) Complex.Zero
    let pulled = Complex(resistance, 0.0) * admittance
    ((Complex.One - pulled) / (Complex.One + pulled)).Phase * sampleRate / (tau * hertz)

let fading = 0.008

/// <summary>The lengths of one string over time.</summary>
/// <param name="made">The string.</param>
/// <param name="loopAt">The loop of a fret.</param>
/// <param name="notes">The notes of this string.</param>
/// <param name="quiet">When a hand lies on it.</param>
/// <returns>The holds in the order of time.</returns>
/// <remarks>Before a new note the string is stilled within fading; only when nothing is left on it does its length change, so the change is not heard.</remarks>
let holdsOf made loopAt notes quiet =
    let still = 1.0 / hertzOf made.Open + 0.003
    let open' = loopAt 0
    let events =
        (notes |> List.map (fun plucked -> plucked.Onset, Choice1Of2 plucked)) @ (quiet |> List.map (fun (from, until) -> from, Choice2Of2 until))
        |> List.sortBy fst
    let first = { From = Double.NegativeInfinity; Loop = open'; Passing = fun _ -> 1.0 }
    events
    |> List.mapFold
        (fun loop (from, event) ->
            match event with
            | Choice1Of2 plucked ->
                let next = loopAt plucked.Fret
                let resting = from - still - fading - 0.001
                [ { From = resting; Loop = loop; Passing = fun t -> 1.0 - smooth ((t - resting) / fading) }
                  { From = from - still; Loop = next; Passing = fun _ -> 0.0 }
                  { From = from; Loop = next; Passing = stoppedAfter next 0.11 (from + plucked.Lasts) } ],
                next
            | Choice2Of2 until ->
                [ { From = from; Loop = loop; Passing = stoppedAfter loop 0.09 from }
                  { From = until; Loop = open'; Passing = fun _ -> 1.0 } ],
                open')
        open'
    |> fun (holds, _) -> first :: List.concat holds |> List.sortBy _.From

/// <summary>What two careful hands do to a guitar.</summary>
/// <param name="guitar">The guitar.</param>
/// <param name="squeaks">The seconds at which a finger slides on a wound string, with the string.</param>
/// <param name="score">The notes and the quiet strings.</param>
/// <returns>The strings, each in two directions, with what the pick sends along them, and the knocks on the bridge.</returns>
let handledWithCare guitar squeaks score =
    let ofString index made =
        let notes = score.Notes |> List.filter (fun plucked -> plucked.On = index) |> List.sortBy _.Onset
        let quiet = score.Quiet |> List.choose (fun struct (on, from, until) -> match on = index with | true -> Some(from, until) | false -> None)
        let resistance = made.Tension / (2.0 * scaleLength * hertzOf made.Open)
        let plucks share =
            notes
            |> List.mapi (fun turn plucked ->
                let period = sampleRate / hertzOf (made.Open + float plucked.Fret)
                let strength = share * 6.0 * gainOf ((plucked.Force - 1.0) * 20.0 + 5.0 * min 0.0 made.Place + 2.0 * max 0.0 made.Place)
                let place = (0.110 - 0.024 * made.Place + 0.005 * drawn 1721 (index * 100 + turn)) / (scaleLength / 2.0 ** (float plucked.Fret / 12.0))
                let release = sampleRate * (0.00168 - 0.00163 * Math.Sqrt(held plucked.Force))
                let scrape =
                    bandNoise (1800 + index * 100 + turn) (1800.0, 8500.0) 288
                    |> Array.mapi (fun at x -> x * smooth (float at / 240.0) * smooth (float (288 - at) / 48.0) * strength / (2.0 * resistance) * 0.024)
                [ { First = samplesIn plucked.Onset; Course = releaseWave strength resistance period place release }
                  { First = samplesIn plucked.Onset - 260; Course = scrape } ])
            |> List.concat
        let slides =
            squeaks
            |> List.filter (fun struct (_, on) -> on = index)
            |> List.map (fun struct (second, _) ->
                let count = samplesIn 0.09
                { First = samplesIn second
                  Course = bandNoise (1900 + index) (1500.0, 3800.0) count |> Array.mapi (fun at x -> 0.013 * x * Math.Sin(Math.PI * float at / float count) ** 2.0) })
        let swing follows share =
            let loopAt fret = compensatedLoop (compensation guitar.Box resistance follows (hertzOf (made.Open + float fret))) guitar.Lossy made fret
            { Resistance = resistance; Follows = follows; Holds = holdsOf made loopAt notes quiet; Pushes = plucks share @ slides }
        [ swing (struct (1.0, 0.7 * made.Place)) 0.62; swing (struct (0.10, 0.42)) 0.78 ]
    let pulse seconds newtons = Array.init (samplesIn seconds) (fun index -> newtons * Math.Sin(Math.PI * float index / (seconds * sampleRate)) ** 2.0)
    let knocks =
        score.Notes
        |> List.sortBy _.Onset
        |> List.fold
            (fun (before, made) plucked ->
                let brushed = match plucked.Onset - before < 0.06 with | true -> 0.35 | false -> 1.0
                let force = guitar.Knocking * brushed * gainOf ((plucked.Force - 1.0) * 16.0)
                plucked.Onset,
                { First = samplesIn (plucked.Onset + 0.001); Course = pulse 0.006 (2.2 * force * (1.0 + 0.2 * drawn 1731 (List.length made))) } :: made)
            (Double.NegativeInfinity, [])
        |> snd
    guitar.Strings |> List.mapi ofString |> List.concat, knocks

/// <summary>How a player's hands and strings behave.</summary>
type Touch =
    {
        /// The strings.
        Set: GuitarString list
        /// The samples the string takes to slip from the pick, from the strength.
        Slip: float -> float
        /// The metres by which the place of the pick strays.
        Strays: float
        /// How far the direction of the pick turns, as a share.
        Turns: float
        /// The cents by which the hardest pluck starts sharp.
        Sharp: float
    }

/// <summary>The strings of the corrected guitar with other losses.</summary>
/// <param name="low">The seconds of the low partials, against the strings as they are made.</param>
/// <param name="high">The same at 4 kHz.</param>
/// <returns>The strings.</returns>
let stringsLasting low high = steelSet |> List.map (fun made -> { made with LowDecay = made.LowDecay * low; HighDecay = made.HighDecay * high })

let openBox =
    tunedBox
    |> List.map (fun mode ->
        let octave = Math.Log2(mode.Hertz / 2300.0)
        { mode with Radiates = mode.Radiates * gainOf (-3.6 * Math.Exp(-(octave * octave) / 0.8) + 4.5 * smooth (octave - 0.7)) })

let alive =
    { Set = stringsLasting 0.70 0.50
      Slip = fun force -> sampleRate * (0.00002 + 0.00066 * (1.0 - held force) ** 1.8)
      Strays = 0.016
      Turns = 0.15
      Sharp = 14.0 }

/// <summary>A loop that is shorter by a little.</summary>
/// <param name="samples">By how many samples.</param>
/// <param name="loop">The loop, whose last section holds the part of a sample.</param>
/// <returns>The shorter loop.</returns>
/// <remarks>The whole samples stay as they are, so nothing jumps. The last section gives up to nine tenths of what it can spare, the stiffness sections the rest, each a small equal part.</remarks>
let shortened samples loop =
    let turn = tau / loop.Period
    let delays = loop.Sections |> List.map (fun coefficient -> sectionDelay coefficient turn)
    let last = List.last delays
    let fromLast = min samples (0.9 * max 0.0 (last - 0.35))
    let fromEach = (samples - fromLast) / float stiffSections
    let coefficientOf delay = Math.Sin((1.0 - delay) * turn / 2.0) / Math.Sin((1.0 + delay) * turn / 2.0)
    let given = List.replicate stiffSections fromEach @ [ fromLast ]
    { loop with Sections = List.map2 (fun delay less -> coefficientOf (delay - less)) delays given }

/// <summary>A note that starts sharp and settles, as a string pulled tight by its own swing does.</summary>
/// <param name="cents">How sharp it starts.</param>
/// <param name="hold">The note as it would be without that.</param>
/// <returns>The holds, each a little lower than the one before.</returns>
let settling cents hold =
    let every = 0.004
    match cents < 0.05 with
    | true -> [ hold ]
    | false ->
        [ 0 .. 200 ]
        |> List.map (fun step ->
            let t = every * float step
            let left = cents * (Math.Exp(-t / 0.16) - Math.Exp(-0.8 / 0.16))
            { hold with From = hold.From + t; Loop = shortened (hold.Loop.Period * (1.0 - 2.0 ** (-left / 1200.0))) hold.Loop })

/// <summary>What two living hands do to a guitar.</summary>
/// <param name="touch">The hands and the strings.</param>
/// <param name="squeaks">The seconds at which a finger slides on a wound string, with the string.</param>
/// <param name="score">The notes and the quiet strings.</param>
/// <returns>The guitar, its strings, each in two directions, with what the pick sends along them, and the knocks on the bridge.</returns>
/// <remarks>The scrape, the slides and the knocks are those of the corrected guitar.</remarks>
let handledAlive touch squeaks score =
    let guitar = { tunedGuitar with Strings = touch.Set; Box = openBox }
    let (corrected, knocks) = handledWithCare guitar squeaks score
    let swingOf index swing =
        let on = index / 2
        let made = List.item on guitar.Strings
        let notes = score.Notes |> List.filter (fun plucked -> plucked.On = on) |> List.sortBy _.Onset
        let sharpAt onset =
            notes
            |> List.tryFind (fun plucked -> plucked.Onset = onset)
            |> Option.map (fun plucked -> touch.Sharp * gainOf ((plucked.Force - 1.0) * 24.0))
            |> Option.defaultValue 0.0
        let ends = (swing.Holds |> List.tail |> List.map _.From) @ [ Double.PositiveInfinity ]
        let holds =
            List.zip swing.Holds ends
            |> List.collect (fun (hold, next) -> settling (sharpAt hold.From) hold |> List.filter (fun part -> part.From < next))
        let plucks =
            notes
            |> List.mapi (fun turn plucked ->
                let seed = on * 100 + turn
                let angle = touch.Turns * drawn 1761 seed
                let share = match index % 2 with | 0 -> 0.62 * (1.0 + angle) | _ -> 0.78 * (1.0 - 0.63 * angle)
                let period = sampleRate / hertzOf (made.Open + float plucked.Fret)
                let strength = share * 6.0 * gainOf ((plucked.Force - 1.0) * 20.0 + 5.0 * min 0.0 made.Place + 2.0 * max 0.0 made.Place)
                let place = (0.110 - 0.024 * made.Place + touch.Strays * drawn 1721 seed) / (scaleLength / 2.0 ** (float plucked.Fret / 12.0))
                { First = samplesIn plucked.Onset; Course = releaseWave strength swing.Resistance period place (max 2.0 (touch.Slip plucked.Force)) })
        let noises = swing.Pushes |> List.filter (fun push -> notes |> List.forall (fun plucked -> samplesIn plucked.Onset <> push.First))
        { swing with Holds = holds; Pushes = plucks @ noises }
    guitar, List.mapi swingOf corrected, knocks

/// <summary>Plays a score as one source, without a room.</summary>
/// <param name="touch">The hands and the strings.</param>
/// <param name="squeaks">The slides of a finger on a wound string.</param>
/// <param name="ending">The seconds after the last note is let go.</param>
/// <param name="score">The score.</param>
/// <returns>The plain sum of the zones of the box.</returns>
let playedAlive touch squeaks ending score =
    let (guitar, swings, knocks) = handledAlive touch squeaks score
    let seconds = ending + (score.Notes |> List.map (fun plucked -> plucked.Onset + plucked.Lasts) |> List.max)
    ran guitar swings knocks (samplesIn seconds / blockLength)
    |> Seq.map (fun struct (_, sent) -> sent)
    |> Array.concat
    |> Array.map Array.sum
    |> highPass 30.0
