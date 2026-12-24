module internal Fonia.Instruments.Fingerstyle

open System
open Fonia.Instruments.Voice
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers

/// <summary>One of the four strings as it is made.</summary>
type BassString =
    {
        /// The note of the open string.
        Open: float
        /// The pull in newtons.
        Tension: float
        /// The metres across the flats of the six-sided core.
        Core: float
        /// The seconds in which its lowest partials fall by 60 dB on the instrument.
        LowDecay: float
        /// The seconds in which it falls by 60 dB at 4 kHz.
        HighDecay: float
        /// How much louder than the others it is, by the height of its pole under it.
        Near: float
    }

/// <summary>The magnetic pick-up and what the string looks like to it.</summary>
type PickUp =
    {
        /// The metres from the bridge to its middle.
        At: float
        /// The metres of string it senses.
        Wide: float
        /// The metres over which its field falls to a third.
        Field: float
        /// The resonance of coil and cable in hertz.
        Resonance: float
        /// The quality of that resonance.
        Quality: float
    }

/// <summary>The amplifier and its loudspeaker box.</summary>
type Amplifier =
    {
        /// The gain before the soft bend of the amplifier.
        Drive: float
        /// The bells of the tone controls: hertz, quality and decibels.
        Tone: struct (float * float * float) list
        /// The lowest frequency of the box and its quality.
        Low: struct (float * float)
        /// The frequency at which the cones give up.
        High: float
        /// The gain after everything.
        Level: float
    }

/// <summary>A fingered electric bass.</summary>
type Bass =
    {
        /// The strings from low to high.
        Strings: BassString array
        /// The metres from nut to bridge.
        Scale: float
        /// The pick-up.
        PickUp: PickUp
        /// The amplifier.
        Amplifier: Amplifier
        /// The two planes in which a string swings: the share of the pluck, how much the pick-up hears, the cents beside the note, and the length of the ring.
        Planes: struct (float * float * float * float) array
    }

/// <summary>The path of a wave from the bridge to the fret and back.</summary>
type Loop =
    {
        /// The coefficient of each stiffness section.
        Stiff: float
        /// The pole of the low-pass that dulls the wave.
        Dull: float
        /// What is left of a low wave after one path.
        Kept: float
        /// The samples of plain delay.
        Path: float
        /// The samples of one period.
        Period: float
    }

/// <summary>One thing a hand does to one string.</summary>
type Deed =
    | Pluck of fret: int * newtons: float * place: float * slip: float * sharp: float
    | Still of seconds: float
    | Damp of seconds: float

/// <summary>A deed at its time.</summary>
type Deeded =
    {
        /// The sample at which it happens, counted from the beginning.
        At: int
        /// The string, zero for the lowest.
        On: int
        /// What is done.
        Does: Deed
    }

/// <summary>The push of the finger that lets the string go.</summary>
[<Struct>]
type Release =
    {
        /// The height of the wave in metres a second.
        Height: float
        /// The sample at which the wave reaches the bridge.
        Rises: float
        /// The sample at which its reflection from the fret does.
        Falls: float
        /// The samples the string takes to slip off the finger.
        Slip: float
    }

/// <summary>What one plane of a string remembers.</summary>
type Swing =
    {
        /// The latest waves at the bridge, the newest last.
        Waves: float array
        /// The memory of the low-pass and of each stiffness section.
        Inside: float list
    }

/// <summary>What one string remembers.</summary>
type StringState =
    {
        /// The path of its waves.
        Loop: Loop
        /// The cents by which the hard pluck starts sharp.
        Sharp: float
        /// The sample of the last pluck.
        Begun: int
        /// The pushes of the finger, none for a string that was never plucked.
        Pushed: Release voption
        /// The sample from which a hand damps it and the seconds it then takes.
        Damped: struct (int * float) voption
        /// The sample from which a finger stills it and the samples it then takes.
        Stilled: struct (int * float) voption
        /// The sample from which it is silent.
        Asleep: int
        /// Its two planes.
        Swings: Swing array
        /// The place of the string over the pick-up.
        Moved: float
        /// The last flux.
        Flux: float
    }

let private stiffSections = 10

let private remembered = 1600

let private longestStep = 64

/// <summary>The delay of a stiffness section.</summary>
/// <param name="coefficient">Its coefficient.</param>
/// <param name="turn">The angle of a sample at the frequency.</param>
/// <returns>The phase delay in samples.</returns>
let sectionDelay coefficient turn = 1.0 - 2.0 / turn * Math.Atan2(coefficient * sin turn, 1.0 + coefficient * cos turn)

/// <summary>The delay of the low-pass.</summary>
/// <param name="pole">Its pole.</param>
/// <param name="turn">The angle of a sample at the frequency.</param>
/// <returns>The phase delay in samples.</returns>
let dullingDelay pole turn = Math.Atan2(pole * sin turn, 1.0 - pole * cos turn) / turn

/// <summary>The stretching of the partials of an open string.</summary>
/// <param name="scale">The metres of the string.</param>
/// <param name="made">The string.</param>
/// <returns>The coefficient B of n f sqrt(1 + B n n).</returns>
/// <remarks>Fletcher's formula for a six-sided steel core with a stiffness 1.45 times that of the core alone, the middle of what Kemp (SN Applied Sciences 2, 2020) found for wound bass strings.</remarks>
let bendingOf scale made =
    let points = made.Core * 2.0 / sqrt 3.0
    let across = 1.5 * sqrt 3.0 * (points / 2.0) ** 2.0
    let gyration = 5.0 / 6.0 * (points / 4.0) ** 2.0
    Math.PI * Math.PI * 1.45 * 207.0e9 * across * gyration / (made.Tension * scale * scale)

/// <summary>The plain delay that is left when the filters of a loop have taken their part.</summary>
/// <param name="stiff">The coefficient of the stiffness sections.</param>
/// <param name="dull">The pole of the low-pass.</param>
/// <param name="hertz">The note.</param>
/// <returns>The samples.</returns>
let pathOf stiff dull hertz =
    let turn = tau * hertz / sampleRate
    sampleRate / hertz - float stiffSections * sectionDelay stiff turn - dullingDelay dull turn

/// <summary>The loop of a string stopped at a fret.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="on">The string.</param>
/// <param name="fret">The fret.</param>
/// <returns>The loop, whose first partial is the note.</returns>
/// <remarks>The loss follows 1/T = a + b f f, the form of internal friction that Pate, Le Carrou and Fabre (JASA 135, 2014) report as the main loss of bass strings; a pole p gives it when p / (1 - p)(1 - p) is 13.8 b fs fs / (4 pi pi f).</remarks>
let loopOf bass on fret =
    let made = bass.Strings[on]
    let hertz = hertzOf (made.Open + float fret)
    let bending = bendingOf bass.Scale made * 2.0 ** (float fret / 6.0)
    let stopped = match fret with | 0 -> 1.0 | _ -> 0.82 * (1.0 + 0.12 * drawn 3401 (on * 32 + fret))
    let low = made.LowDecay * stopped
    let slope = (1.0 / made.HighDecay - 1.0 / low) / (4000.0 * 4000.0)
    let share = 13.8155 * slope * sampleRate * sampleRate / (tau * tau * hertz)
    let dull = (2.0 * share + 1.0 - sqrt (4.0 * share + 1.0)) / (2.0 * share)
    let partials =
        [ 1.0 .. max 3.0 (min 14.0 (Math.Floor(2600.0 / hertz))) ]
        |> List.map (fun n ->
            let stretched = hertz * n * sqrt ((1.0 + bending * n * n) / (1.0 + bending))
            struct (tau * stretched / sampleRate, n * sampleRate / stretched))
    let left coefficient = partials |> List.map (fun struct (turn, wanted) -> wanted - float stiffSections * sectionDelay coefficient turn - dullingDelay dull turn)
    let spread coefficient =
        let rests = left coefficient
        let first = List.head rests
        List.map2 (fun rest struct (_, wanted) -> abs (rest - first) / wanted) rests partials |> List.max
    let stiff = [ 0.0 .. 0.01 .. 0.94 ] |> List.map (fun size -> -size) |> List.filter (fun size -> pathOf size dull hertz > 40.0) |> List.minBy spread
    { Stiff = stiff
      Dull = dull
      Kept = 10.0 ** (-3.0 / (hertz * low))
      Path = pathOf stiff dull hertz
      Period = sampleRate / hertz }

/// <summary>The resistance of a string to a wave.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="made">The string.</param>
/// <returns>The kilograms a second.</returns>
let resistanceOf bass made = made.Tension / (2.0 * bass.Scale * hertzOf made.Open)

/// <summary>A string after a hand has done something to it.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="loops">The loops of every string and fret.</param>
/// <param name="before">The string.</param>
/// <param name="deed">What is done, with its time.</param>
/// <returns>The string from that sample on.</returns>
/// <remarks>Letting go is a step of force that runs both ways; the half that goes to the fret comes back turned over, so the bridge meets a box as long as the rest of the period.</remarks>
let acted bass loops before deed =
    match deed.Does with
    | Pluck(fret, newtons, place, slip, sharp) ->
        let loop = Map.find (deed.On, fret) loops
        let share = min 0.5 (place / (bass.Scale / 2.0 ** (float fret / 12.0)))
        { before with
            Loop = loop
            Sharp = sharp
            Begun = deed.At
            Pushed =
                ValueSome
                    { Height = newtons / (2.0 * resistanceOf bass bass.Strings[deed.On])
                      Rises = float deed.At + share * loop.Period / 2.0
                      Falls = float deed.At + (1.0 - share / 2.0) * loop.Period
                      Slip = slip * sampleRate }
            Damped = ValueNone
            Stilled = ValueNone
            Asleep = Int32.MaxValue
            Swings = before.Swings |> Array.map (fun swing -> { swing with Inside = List.replicate (stiffSections + 1) 0.0 }) }
    | Still seconds -> { before with Stilled = ValueSome(struct (deed.At, seconds * sampleRate)) }
    | Damp seconds -> { before with Damped = ValueSome(struct (deed.At, seconds)); Asleep = deed.At + samplesIn (0.4 + 2.5 * seconds) }

/// <summary>What the finger that lets go adds to the wave at the bridge.</summary>
/// <param name="n">The sample.</param>
/// <param name="release">The push.</param>
/// <returns>The metres a second.</returns>
let pushedAt n release =
    release.Height
    * (smooth ((float n - release.Rises) / release.Slip) - smooth ((float n - release.Falls) / release.Slip))

/// <summary>A value some samples back, by a cubic through the four round it.</summary>
/// <param name="samples">The samples.</param>
/// <param name="here">The place counted from.</param>
/// <param name="delay">The samples back, whole or not.</param>
/// <returns>The value.</returns>
/// <remarks>The part of a sample comes from the delay alone, so it is the same bits wherever a block begins.</remarks>
let readBack samples here delay =
    let steps = Math.Ceiling(delay + 0.0)
    let whole = here - int steps
    let part = steps - delay
    let before = part + 1.0
    let after = part - 1.0
    let far = part - 2.0
    Array.get samples (whole - 1) * (-part * after * far / 6.0)
    + Array.get samples whole * (before * after * far / 2.0)
    + Array.get samples (whole + 1) * (-before * part * far / 2.0)
    + Array.get samples (whole + 2) * (before * part * after / 6.0)

/// <summary>The waves of one plane of a string after one path.</summary>
/// <param name="loop">The loop.</param>
/// <param name="inside">The memory of its filters.</param>
/// <param name="waves">The waves as the delay gives them.</param>
/// <returns>The waves, and the new memory.</returns>
let travelled loop inside waves =
    let dulled, last =
        waves
        |> Array.mapFold
            (fun before x ->
                let y = (1.0 - loop.Dull) * x + loop.Dull * before
                loop.Kept * y, y)
            (List.head inside)
    let sections, sent =
        List.tail inside
        |> List.mapFold
            (fun incoming memory ->
                let outgoing, kept =
                    incoming
                    |> Array.mapFold
                        (fun before x ->
                            let now = x - loop.Stiff * before
                            loop.Stiff * now + before, now)
                        memory
                kept, outgoing)
            dulled
    sent, last :: sections

/// <summary>The points at which the pick-up reads the waves of a string.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="on">The string.</param>
/// <returns>For each point, the samples back to the wave that arrives, the samples back to the wave that leaves, and the weight.</returns>
/// <remarks>The string's speed over a point is the arriving wave less the same wave turned over at the bridge, later by twice the way (Tillman's two combs, for the place and for the width).</remarks>
let tapsOf bass on =
    let speed = 2.0 * bass.Scale * hertzOf bass.Strings[on].Open
    let inSamples metres = metres / speed * sampleRate
    [| -0.5; -0.3; -0.1; 0.1; 0.3; 0.5 |]
    |> Array.map (fun side ->
        let place = bass.PickUp.At + side * bass.PickUp.Wide
        let furthest = bass.PickUp.At + 0.5 * bass.PickUp.Wide
        struct (int (Math.Round(inSamples (furthest - place))), int (Math.Round(inSamples (furthest + place))), 1.0 / 6.0))

let leak = exp (-tau * 6.0 / sampleRate)

/// <summary>A string for a few samples in which no hand touches it anew.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="on">The string.</param>
/// <param name="taps">The points of the pick-up.</param>
/// <param name="first">The first sample.</param>
/// <param name="size">How many, fewer than its delay.</param>
/// <param name="state">The string.</param>
/// <returns>What the pick-up gives, and the string after it.</returns>
/// <remarks>The flux falls exponentially with the distance of the string, over about four millimetres (derived from the fit of Gabrielli, Välimäki, Penttinen, Squartini and Bilbao, 2013); its change is the voltage.</remarks>
let sounded bass on taps first size state =
    let passing n =
        let damped =
            match state.Damped with
            | ValueSome(struct (since, seconds)) -> 10.0 ** (-3.0 * state.Loop.Period / (sampleRate * seconds) * smooth (float (n - since) / 480.0))
            | ValueNone -> 1.0
        let stilled =
            match state.Stilled with
            | ValueSome(struct (since, takes)) -> 1.0 - smooth (float (n - since) / takes)
            | ValueNone -> 1.0
        damped * stilled
    let cents = Array.init size (fun index -> state.Sharp * exp (-float (first + index - state.Begun) / (0.13 * sampleRate)))
    let swung =
        Array.map2
            (fun swing struct (share, _, beside, ring) ->
                let delayed =
                    Array.init size (fun index ->
                        let n = first + index
                        let delay = state.Loop.Path + state.Loop.Period * (2.0 ** (-(cents[index] + beside) / 1200.0) - 1.0)
                        match float n - delay < float state.Begun with
                        | true -> 0.0
                        | false -> readBack swing.Waves (remembered + index) delay)
                let back, inside = travelled { state.Loop with Kept = state.Loop.Kept ** ring } swing.Inside delayed
                let fresh =
                    Array.init size (fun index ->
                        let n = first + index
                        back[index] * passing n + (match state.Pushed with | ValueSome release -> share * pushedAt n release | ValueNone -> 0.0))
                let waves = Array.append swing.Waves fresh
                struct (waves, { Waves = Array.sub waves size remembered; Inside = inside }))
            state.Swings
            bass.Planes
    let field = bass.PickUp.Field
    let near = bass.Strings[on].Near
    let given, struct (moved, flux) =
        Array.init size id
        |> Array.mapFold
            (fun (struct (moved, flux)) index ->
                let speed =
                    Array.fold2
                        (fun sum struct (waves, _) struct (_, hears, _, _) ->
                            sum
                            + hears
                              * Array.sumBy (fun struct (near, late, weight) -> weight * (Array.get waves (remembered + index - near) - Array.get waves (remembered + index - late))) taps)
                        0.0
                        swung
                        bass.Planes
                let moved = leak * moved + speed / sampleRate
                let flux' = field * (1.0 - exp (-moved / field))
                near * (flux' - flux) * sampleRate, struct (moved, flux'))
            (struct (state.Moved, state.Flux))
    given, { state with Swings = swung |> Array.map (fun struct (_, swing) -> swing); Moved = moved; Flux = flux }

let private silentString =
    { Loop = { Stiff = 0.0; Dull = 0.0; Kept = 0.0; Path = float remembered; Period = float remembered }
      Sharp = 0.0
      Begun = 0
      Pushed = ValueNone
      Damped = ValueNone
      Stilled = ValueNone
      Asleep = 0
      Swings = Array.replicate 2 { Waves = Array.zeroCreate remembered; Inside = List.replicate (stiffSections + 1) 0.0 }
      Moved = 0.0
      Flux = 0.0 }

/// <summary>One string through a whole line.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="loops">The loops of the frets that are played, by string and fret.</param>
/// <param name="on">The string.</param>
/// <param name="deeds">What the hands do to it, in the order of time.</param>
/// <param name="count">The samples of the line.</param>
/// <returns>What the pick-up gives.</returns>
/// <remarks>The line is cut where a hand touches the string and where the wave would need itself; every filter goes on from sample to sample, so the cuts leave no trace.</remarks>
let private strung bass loops on deeds count =
    let taps = tapsOf bass on

    let shortest state =
        int (state.Loop.Path + state.Loop.Period * (2.0 ** (-(state.Sharp + 10.0) / 1200.0) - 1.0)) - 4

    let rec over n waiting state made =
        match waiting with
        | deed :: rest when deed.At <= n -> over n rest (acted bass loops state deed) made
        | _ when n >= count -> made |> List.rev |> Array.concat
        | _ ->
            let until = match waiting with | deed :: _ -> min count deed.At | [] -> count

            match state.Asleep <= n with
            | true -> over until waiting silentString (Array.zeroCreate (until - n) :: made)
            | false ->
                let size = min (min (until - n) (state.Asleep - n)) (max 1 (min longestStep (shortest state)))
                let given, next = sounded bass on taps n size state
                over (n + size) waiting next (given :: made)

    over 0 deeds silentString []

/// <summary>A low-pass of the second order with a resonance.</summary>
/// <param name="hertz">Its corner.</param>
/// <param name="quality">Its quality.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
/// <remarks>The bilinear transform of the resonant low-pass, its corner kept in place.</remarks>
let private resonantLowPass hertz quality samples =
    let k = tan (Math.PI * hertz / sampleRate)
    let norm = 1.0 / (1.0 + k / quality + k * k)

    section
        (struct (k * k * norm, 2.0 * k * k * norm, k * k * norm))
        (struct (2.0 * (k * k - 1.0) * norm, (1.0 - k / quality + k * k) * norm))
        samples

/// <summary>A high-pass of the second order with a resonance.</summary>
/// <param name="hertz">Its corner.</param>
/// <param name="quality">Its quality.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
let private resonantHighPass hertz quality samples =
    let k = tan (Math.PI * hertz / sampleRate)
    let norm = 1.0 / (1.0 + k / quality + k * k)

    section
        (struct (norm, -2.0 * norm, norm))
        (struct (2.0 * (k * k - 1.0) * norm, (1.0 - k / quality + k * k) * norm))
        samples

/// <summary>A tone control that lifts a band.</summary>
/// <param name="hertz">Its middle.</param>
/// <param name="quality">Its quality.</param>
/// <param name="decibels">Its height, not below nought.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples with it.</returns>
let private toned hertz quality decibels samples =
    let k = tan (Math.PI * hertz / sampleRate)
    let lift = gainOf decibels
    let norm = 1.0 / (1.0 + k / quality + k * k)

    section
        (struct ((1.0 + lift * k / quality + k * k) * norm, 2.0 * (k * k - 1.0) * norm, (1.0 - lift * k / quality + k * k) * norm))
        (struct (2.0 * (k * k - 1.0) * norm, (1.0 - k / quality + k * k) * norm))
        samples

/// <summary>What an amplifier and its box make of the sum of the strings.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="samples">What the pick-up gives.</param>
/// <returns>The samples in front of the box.</returns>
let private amplified bass samples =
    let struct (low, quality) = bass.Amplifier.Low
    let picked = resonantLowPass bass.PickUp.Resonance bass.PickUp.Quality samples

    bass.Amplifier.Tone
    |> List.fold (fun given struct (hertz, wide, decibels) -> toned hertz wide decibels given) picked
    |> Array.map (fun x -> tanh (bass.Amplifier.Drive * x))
    |> resonantHighPass low quality
    |> resonantLowPass bass.Amplifier.High 0.54
    |> resonantLowPass bass.Amplifier.High 1.31
    |> Array.map ((*) bass.Amplifier.Level)

let frets = 20

/// <summary>A note with its place under the hands.</summary>
type Fingered =
    {
        /// The note.
        Note: Stroke
        /// The string.
        String: int
        /// The fret.
        Fret: int
        /// Whether the middle finger plucks it; the forefinger does otherwise.
        Middle: bool
    }

/// <summary>The strings, frets and fingers of a line of notes.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="strokes">The notes in the order of time.</param>
/// <returns>The notes with their places.</returns>
/// <remarks>The left hand stays where it is when it can: each note goes to the string that moves it least, never to a string whose note is still held while another is free. Fore and middle finger take turns, but one finger rakes across when the line goes to a lower string.</remarks>
let fingered bass strokes =
    let place (latest, hand) stroke =
        let still on = latest |> List.exists (fun before -> before.String = on && before.Note.Onset + before.Note.Held > stroke.Onset + 0.02)
        let moved fret = match fret with | 0 -> 1.5 | _ -> max 0.0 (abs (float fret - hand) - 2.0) + 0.05 * float fret

        let on, fret =
            bass.Strings
            |> Array.mapi (fun on made -> on, int (stroke.Midi - made.Open))
            |> Array.filter (fun (_, fret) -> fret >= 0 && fret <= frets)
            |> Array.minBy (fun (on, fret) -> moved fret + (match still on with | true -> 100.0 | false -> 0.0))

        let middle =
            match latest with
            | before :: _ when on < before.String -> before.Middle
            | before :: _ -> not before.Middle
            | [] -> false

        let made = { Note = stroke; String = on; Fret = fret; Middle = middle }
        made, (made :: List.truncate 3 latest, (match fret with | 0 -> hand | _ -> float fret))

    strokes |> List.mapFold place ([], 3.0) |> fst

/// <summary>What two hands do for a line of notes.</summary>
/// <param name="placed">The notes with their places, in the order of time.</param>
/// <returns>The deeds in the order of time.</returns>
/// <remarks>The plucking finger lands on a sounding string a few milliseconds before it plucks it. Nothing is left to chance: the small differences between notes are drawn from their places in the line.</remarks>
let private handled placed =
    let nextOn index on = placed |> List.skip (index + 1) |> List.tryFind (fun later -> later.String = on)

    placed
    |> List.mapi (fun index { Note = stroke; String = on; Fret = fret; Middle = middle } ->
        let onset = max 0.0 (stroke.Onset + 0.0012 * drawn 3411 index)
        let at seconds does = { At = samplesIn seconds; On = on; Does = does }
        let force = held (stroke.Strength + 0.035 * drawn 3413 index - (match middle with | true -> 0.03 | false -> 0.0))
        let ending = stroke.Onset + stroke.Held
        let newtons = 5.2 * gainOf (19.0 * (force - 1.0))
        let place = 0.168 + 0.006 * drawn 3417 index + (match middle with | true -> -0.008 | false -> 0.0)
        let slip = (0.00030 + 0.00150 * (1.0 - force) ** 1.5) * (match middle with | true -> 1.12 | false -> 1.0)

        let ended =
            match nextOn index on with
            | Some later when later.Note.Onset < ending + 0.012 -> []
            | _ -> [ at ending (Damp 0.11) ]

        [ at (max 0.0 (onset - 0.007)) (Still 0.007); at onset (Pluck(fret, newtons, place, slip, 7.0 * force * force)) ] @ ended)
    |> List.concat
    |> List.sortBy _.At

let fingeredBass =
    { Strings =
        [| { Open = 28.0; Tension = 162.4; Core = 0.024 * 0.0254; LowDecay = 11.0; HighDecay = 0.48; Near = gainOf 3.0 }
           { Open = 33.0; Tension = 146.3; Core = 0.020 * 0.0254; LowDecay = 10.0; HighDecay = 0.50; Near = 1.0 }
           { Open = 38.0; Tension = 228.2; Core = 0.018 * 0.0254; LowDecay = 9.0; HighDecay = 0.52; Near = gainOf 1.0 }
           { Open = 43.0; Tension = 190.4; Core = 0.016 * 0.0254; LowDecay = 8.0; HighDecay = 0.54; Near = gainOf -2.5 } |]
      Scale = 0.8636
      PickUp = { At = 0.137; Wide = 0.022; Field = 0.0042; Resonance = 2300.0; Quality = 0.8 }
      Amplifier =
        { Drive = 0.35
          Tone = [ struct (58.0, 0.6, 4.0); struct (800.0, 0.6, 3.0) ]
          Low = struct (36.0, 0.75)
          High = 3600.0
          Level = 0.8 }
      Planes = [| struct (0.62, 0.92, 0.0, 1.0); struct (0.78, 0.30, 0.5, 0.6) |] }

let private dampedAway = 0.7

/// <summary>A line of notes on a fingered bass.</summary>
/// <param name="bass">The instrument.</param>
/// <param name="strokes">The notes, each on one of its frets.</param>
/// <returns>The samples, until the last note is damped away.</returns>
let fingerLine bass strokes =
    let placed = strokes |> List.sortBy _.Onset |> fingered bass
    let deeds = handled placed
    let count = strokes |> List.map (fun stroke -> stroke.Onset + stroke.Held) |> List.fold max 0.0 |> (+) dampedAway |> samplesIn

    let loops =
        placed
        |> List.map (fun note -> note.String, note.Fret)
        |> List.distinct
        |> Array.ofList
        |> Array.Parallel.map (fun (on, fret) -> (on, fret), loopOf bass on fret)
        |> Map.ofArray

    bass.Strings
    |> Array.indexed
    |> Array.Parallel.map (fun (on, _) -> strung bass loops on (deeds |> List.filter (fun deed -> deed.On = on)) count)
    |> sumOf count
    |> amplified bass
