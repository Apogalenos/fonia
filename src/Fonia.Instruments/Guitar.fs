module internal Fonia.Instruments.Guitar

open System
open Fonia.Instruments.Signal

/// <summary>A part of the box from which sound leaves, placed in the instrument's own metres.</summary>
/// <remarks>The origin is the middle of the bridge; the first axis runs towards the treble side, the second towards the neck, the third out of the top.</remarks>
type Zone =
    {
        /// What it is, in plain words.
        Named: string
        /// Its place.
        At: struct (float * float * float)
    }

/// <summary>One way in which the wood and the air of the box move, as the bridge feels it.</summary>
type WoodMode =
    {
        /// Its frequency.
        Hertz: float
        /// How many times it swings before it is spent, as a quality factor; infinity for a box without loss.
        Quality: float
        /// How much of the bridge's movement up and down it carries, one over the square root of a mass.
        Upward: float
        /// How much of the bridge's rocking and sliding it carries, in the same unit.
        Rocking: float
        /// How strongly the air hears it.
        Radiates: float
        /// The zone it is heard from, as its place in the list of zones.
        Zone: int
    }

/// <summary>One of the six strings as it is made and mounted.</summary>
type GuitarString =
    {
        /// The note of the open string.
        Open: float
        /// The pull in newtons.
        Tension: float
        /// The stretching of the partials of the open string.
        Bending: float
        /// The seconds a low partial takes to fall by 60 dB in the string alone.
        LowDecay: float
        /// The same at 4 kHz.
        HighDecay: float
        /// Its place on the bridge, from minus one half to one half.
        Place: float
    }

/// <summary>Whether the wood pushes back on the strings.</summary>
type Link =
    | BothWays
    | OneWay

/// <summary>A guitar: its strings, its box, and how they are joined.</summary>
type Guitar =
    {
        /// The strings, from low to high.
        Strings: GuitarString list
        /// The movements of the box.
        Box: WoodMode list
        /// Whether the wood pushes back.
        Link: Link
        /// Whether the strings lose anything by themselves.
        Lossy: bool
        /// How hard the hand and the pick knock on the box: one for the usual hand.
        Knocking: float
    }

/// <summary>One plucked note, as the two hands make it.</summary>
type Plucked =
    {
        /// The string, zero for the lowest.
        On: int
        /// The fret, zero for the open string.
        Fret: int
        /// The second at which the pick lets go.
        Onset: float
        /// The seconds until the finger lifts.
        Lasts: float
        /// The strength, from nought to one.
        Force: float
    }

/// <summary>The path of a wave from the bridge to the fret and back.</summary>
type Loop =
    {
        /// The whole samples of the path.
        Whole: int
        /// The coefficients of the all-pass sections, first those of the stiffness and last the one that tunes.
        Sections: float list
        /// What is left of a low wave after one path.
        Kept: float
        /// How much of a high wave is lost, as the pole of a low-pass.
        Dulling: float
        /// The samples of one period.
        Period: float
    }

/// <summary>What a string does over time: its length and where it is touched.</summary>
type Hold =
    {
        /// The first second in which the string has this length.
        From: float
        /// The loop that carries the string's waves.
        Loop: Loop
        /// The share of a wave that the fingers let through on one path, at a second.
        Passing: float -> float
    }

/// <summary>A push that begins at a sample.</summary>
type Push =
    {
        /// Its first sample.
        First: int
        /// Its course.
        Course: float array
    }

/// <summary>One direction in which one string swings.</summary>
type Swing =
    {
        /// The string's resistance to a wave, in kilograms a second.
        Resistance: float
        /// How much of the bridge's rise and of its rocking it follows.
        Follows: struct (float * float)
        /// Its lengths over time.
        Holds: Hold list
        /// What the pick and the fingers send along it.
        Pushes: Push list
    }

/// <summary>What a swinging string remembers.</summary>
type Memory =
    {
        /// The waves that left the bridge, the latest block first.
        Left: float array list
        /// The memory of the low-pass and of each all-pass section.
        Inside: float list
    }

/// <summary>The whole state between two blocks.</summary>
type GuitarState =
    {
        /// The strings.
        Swinging: Memory list
        /// The two halves of the energy of each movement of the box, as square roots.
        Wood: struct (float * float) array
    }

let blockLength = 32

let stiffSections = 16

/// <summary>The delay of an all-pass section.</summary>
/// <param name="coefficient">Its coefficient.</param>
/// <param name="turn">The angle of a sample at the frequency.</param>
/// <returns>The phase delay in samples.</returns>
let sectionDelay coefficient turn = 1.0 - 2.0 / turn * Math.Atan2(coefficient * Math.Sin turn, 1.0 + coefficient * Math.Cos turn)

/// <summary>The delay of the low-pass.</summary>
/// <param name="pole">Its pole.</param>
/// <param name="turn">The angle of a sample at the frequency.</param>
/// <returns>The phase delay in samples.</returns>
let dullingDelay pole turn = Math.Atan2(pole * Math.Sin turn, 1.0 - pole * Math.Cos turn) / turn

/// <summary>The loop of a string stopped at a fret, made longer or shorter for a bridge that moves.</summary>
/// <param name="longer">The samples to add to the path.</param>
/// <param name="lossy">Whether the string loses anything by itself.</param>
/// <param name="made">The string.</param>
/// <param name="fret">The fret.</param>
/// <returns>The loop; with nothing added, its first partial is the note over a bridge that does not move.</returns>
/// <remarks>Stiffness is a row of equal all-pass sections (Van Duyne and Smith); their coefficient is found by trying a grid of them against the stretched partials n f sqrt(1 + B n n).</remarks>
let compensatedLoop longer lossy made fret =
    let hertz = hertzOf (made.Open + float fret)
    let period = sampleRate / hertz
    let bending = made.Bending * 2.0 ** (float fret / 6.0)
    let stopped = match fret with | 0 -> 1.0 | _ -> 0.85
    let keptOver seconds = 10.0 ** (-3.0 / (hertz * seconds * stopped))
    let kept = match lossy with | true -> keptOver made.LowDecay | false -> 1.0
    let dulling =
        match lossy with
        | false -> 0.0
        | true ->
            let ratio = (keptOver made.HighDecay / kept) ** 2.0
            let slope = 1.0 - ratio * Math.Cos(tau * 4000.0 / sampleRate)
            (slope - Math.Sqrt(slope * slope - (1.0 - ratio) * (1.0 - ratio))) / (1.0 - ratio)
    let partials =
        [ 1.0 .. max 2.0 (min 45.0 (Math.Floor(6000.0 / hertz))) ]
        |> List.map (fun n ->
            let stretched = hertz * n * Math.Sqrt((1.0 + bending * n * n) / (1.0 + bending))
            struct (tau * stretched / sampleRate, n * sampleRate / stretched))
    let missing coefficient =
        partials |> List.map (fun struct (turn, wanted) -> struct (wanted - float stiffSections * sectionDelay coefficient turn - dullingDelay dulling turn, wanted))
    let spreadOf coefficient =
        let struct (first, _) = List.head (missing coefficient)
        missing coefficient |> List.map (fun struct (rest, wanted) -> abs (rest - first) / wanted) |> List.max
    let stiff = [ 0.0 .. 0.005 .. 0.95 ] |> List.map (fun size -> -size) |> List.minBy spreadOf
    let struct (rest, _) = List.head (missing stiff)
    let path = rest + longer
    let whole = Math.Floor(path - 0.4)
    let part = path - whole
    let turn = tau / period
    { Whole = int whole
      Sections = List.replicate stiffSections stiff @ [ Math.Sin((1.0 - part) * turn / 2.0) / Math.Sin((1.0 + part) * turn / 2.0) ]
      Kept = kept
      Dulling = dulling
      Period = period }

/// <summary>The loop of a string stopped at a fret.</summary>
/// <param name="lossy">Whether the string loses anything by itself.</param>
/// <param name="made">The string.</param>
/// <param name="fret">The fret.</param>
/// <returns>The loop, tuned so that its first partial is the note over a bridge that does not move.</returns>
let loopOf lossy made fret = compensatedLoop 0.0 lossy made fret

/// <summary>A wave after one path along the string.</summary>
/// <param name="loop">The loop.</param>
/// <param name="inside">The memory of its sections.</param>
/// <param name="wave">The wave as it left the bridge, turned over by the fret.</param>
/// <returns>The wave as it comes back, and the new memory.</returns>
let travelled loop inside wave =
    let soft = 1.0 - loop.Dulling
    let dull before x =
        let y = soft * x + loop.Dulling * before
        loop.Kept * y, y
    let (dulled, last) = Array.mapFold dull (List.head inside) wave
    let pass coefficient before x =
        let now = x - coefficient * before
        coefficient * now + before, now
    let (sections, result) =
        List.zip loop.Sections (List.tail inside)
        |> List.mapFold
            (fun incoming (coefficient, memory) ->
                let (outgoing, kept) = Array.mapFold (pass coefficient) memory incoming
                kept, outgoing)
            dulled
    result, last :: sections

/// <summary>What of a wave the fingers let through on one path.</summary>
/// <param name="holds">The lengths of the string over time.</param>
/// <param name="t">The second.</param>
/// <returns>The share.</returns>
let letThrough holds t = (List.findBack (fun hold -> hold.From <= t) holds).Passing t

/// <summary>What the fingers let through when a note is stopped after it has sounded.</summary>
/// <param name="loop">The loop.</param>
/// <param name="seconds">The seconds in which the string then falls by 60 dB.</param>
/// <param name="lifted">The second at which it is stopped.</param>
/// <param name="t">The second.</param>
/// <returns>The share for one path.</returns>
let stoppedAfter loop seconds lifted t = 10.0 ** (-3.0 * loop.Period / (sampleRate * seconds) * smooth ((t - lifted) / 0.012))

/// <summary>What a list of pushes adds to one block.</summary>
/// <param name="first">The first sample of the block.</param>
/// <param name="pushes">The pushes.</param>
/// <returns>The sum.</returns>
let pushedIn first pushes =
    match pushes |> List.filter (fun push -> push.First < first + blockLength && push.First + Array.length push.Course > first) with
    | [] -> Array.zeroCreate blockLength
    | present ->
        Array.init blockLength (fun index ->
            present
            |> List.sumBy (fun push ->
                match first + index - push.First with
                | place when place >= 0 && place < Array.length push.Course -> push.Course[place]
                | _ -> 0.0))

/// <summary>The waves that arrive at the bridge in one block.</summary>
/// <param name="first">The first sample of the block.</param>
/// <param name="swing">The string.</param>
/// <param name="memory">What it remembers.</param>
/// <returns>The waves, and the new memory of the sections.</returns>
let arriving first swing memory =
    let t = float first / sampleRate
    let hold = List.findBack (fun hold -> hold.From <= t) swing.Holds
    let blocks = memory.Left |> Array.ofList
    let turned =
        Array.init blockLength (fun index ->
            let age = hold.Loop.Whole - 1 - index
            -(blocks[age / blockLength][blockLength - 1 - age % blockLength]))
    let (wave, inside) = travelled hold.Loop memory.Inside turned
    let through = letThrough swing.Holds t
    let after = letThrough swing.Holds (t + float blockLength / sampleRate)
    let pushed = pushedIn first swing.Pushes
    Array.init blockLength (fun index -> wave[index] * (through + (after - through) * float index / float blockLength) + pushed[index]), inside

/// <summary>A movement of the box, made ready for steps of one sample.</summary>
[<Struct>]
type Ready =
    {
        /// Half the turn of a sample, as a tangent.
        Half: float
        /// The answer to a push.
        Answer: float
        /// The share of the rise of the bridge.
        Rise: float
        /// The share of its rocking.
        Rock: float
    }

/// <summary>Makes a movement of the box ready.</summary>
/// <param name="mode">The movement.</param>
/// <returns>Its numbers for one sample.</returns>
/// <remarks>The trapezoidal rule: what the bridge gives to the mode in a sample is exactly what the mode gains and loses.</remarks>
let readied mode =
    let half = Math.Tan(Math.PI * mode.Hertz / sampleRate)
    { Half = half
      Answer = 1.0 / (1.0 + half / mode.Quality + half * half)
      Rise = mode.Upward
      Rock = mode.Rocking }

let zones =
    [ { Named = "the sound hole"; At = struct (0.0, 0.15, 0.0) }
      { Named = "the top round the bridge"; At = struct (0.0, -0.02, 0.0) }
      { Named = "the top, bass side"; At = struct (-0.12, -0.04, 0.0) }
      { Named = "the top, treble side"; At = struct (0.12, -0.04, 0.0) }
      { Named = "the top near the neck"; At = struct (0.0, 0.26, 0.0) }
      { Named = "the back"; At = struct (0.0, 0.0, -0.10) } ]

/// <summary>Runs the guitar for a number of blocks.</summary>
/// <param name="guitar">The guitar.</param>
/// <param name="swings">Its strings, each in two directions.</param>
/// <param name="knocks">The pushes on the bridge itself, up and down.</param>
/// <param name="blocks">How many blocks.</param>
/// <returns>For each block, the state after it and, for each sample, what each zone of the box sends out.</returns>
/// <remarks>Strings meet at the bridge as in J. O. Smith's coupled strings (Physical Audio Signal Processing, Two Ideal Strings Coupled at an Impedance): one velocity of the bridge for all, the forces 2 R v of the arriving waves added on it, and each string sends back that velocity less its own arriving wave. The box is a sum of modes seen at the bridge, as in the admittance of Woodhouse's guitar papers (recalled). A bridge that rises and rocks has two velocities, so the joint is a system of two equations.</remarks>
let ran guitar swings knocks blocks =
    let box = guitar.Box |> List.map readied |> Array.ofList
    let outlets =
        zones
        |> List.mapi (fun zone _ ->
            guitar.Box |> List.indexed |> List.filter (fun (_, mode) -> mode.Zone = zone) |> List.map (fun (index, mode) -> struct (index, mode.Radiates)) |> Array.ofList)
        |> Array.ofList
    let step = 0.5 / sampleRate
    let answerOf left right = step * Array.sumBy (fun mode -> left mode * right mode * mode.Answer) box
    let rising = answerOf _.Rise _.Rise
    let mixed = answerOf _.Rise _.Rock
    let rocking = answerOf _.Rock _.Rock
    let resisting share =
        swings
        |> List.sumBy (fun swing ->
            let struct (rise, rock) = swing.Follows
            swing.Resistance * share rise rock)
    let upUp = resisting (fun rise _ -> rise * rise)
    let upRock = resisting (fun rise rock -> rise * rock)
    let rockRock = resisting (fun _ rock -> rock * rock)
    let back = match guitar.Link with | BothWays -> 1.0 | OneWay -> 0.0
    let a = 1.0 + back * (rising * upUp + mixed * upRock)
    let b = back * (rising * upRock + mixed * rockRock)
    let c = back * (mixed * upUp + rocking * upRock)
    let d = 1.0 + back * (mixed * upRock + rocking * rockRock)
    let whole = a * d - b * c
    let strings = Array.ofList swings
    let follows = strings |> Array.map _.Follows
    let pulls = strings |> Array.map (fun swing -> 2.0 * swing.Resistance)
    let oneSample wood struct (up, side) =
        let free = Array.map2 (fun mode struct (p, q) -> mode.Answer * (p - mode.Half * q)) box wood
        let rec freely index riseSum rockSum =
            match index = Array.length box with
            | true -> struct (riseSum, rockSum)
            | false -> freely (index + 1) (riseSum + box[index].Rise * free[index]) (rockSum + box[index].Rock * free[index])
        let struct (freeRise, freeRock) = freely 0 0.0 0.0
        let rightRise = freeRise + rising * up + mixed * side
        let rightRock = freeRock + mixed * up + rocking * side
        let rise = (d * rightRise - b * rightRock) / whole
        let rock = (a * rightRock - c * rightRise) / whole
        let forceUp = up - back * (upUp * rise + upRock * rock)
        let forceSide = side - back * (upRock * rise + rockRock * rock)
        let moved = Array.map2 (fun mode x -> x + step * mode.Answer * (mode.Rise * forceUp + mode.Rock * forceSide)) box free
        let next =
            Array.init (Array.length box) (fun index ->
                let struct (p, q) = wood[index]
                struct (2.0 * moved[index] - p, q + 2.0 * box[index].Half * moved[index]))
        let sent = outlets |> Array.map (Array.sumBy (fun struct (index, radiates) -> radiates * moved[index]))
        struct (rise, rock, sent), next
    let oneBlock state block =
        let first = block * blockLength
        let came = List.map2 (arriving first) swings state.Swinging
        let waves = came |> List.map fst |> Array.ofList
        let knocked = pushedIn first knocks
        let forces =
            Array.init blockLength (fun index ->
                let rec total place up side =
                    match place = Array.length waves with
                    | true -> struct (up, side)
                    | false ->
                        let struct (rise, rock) = follows[place]
                        let force = pulls[place] * waves[place][index]
                        total (place + 1) (up + force * rise) (side + force * rock)
                total 0 knocked[index] 0.0)
        let (bridge, wood) = Array.mapFold oneSample state.Wood forces
        let swinging =
            List.zip3 swings state.Swinging came
            |> List.map (fun (swing, memory, (wave, inside)) ->
                let struct (followsRise, followsRock) = swing.Follows
                let leaving = Array.map2 (fun struct (rise, rock, _) arrived -> back * (followsRise * rise + followsRock * rock) - arrived) bridge wave
                { Left = leaving :: List.truncate 23 memory.Left; Inside = inside })
        struct ({ Swinging = swinging; Wood = wood }, bridge |> Array.map (fun struct (_, _, sent) -> sent))
    let still =
        { Swinging = swings |> List.map (fun _ -> { Left = List.replicate 24 (Array.zeroCreate blockLength); Inside = List.replicate (stiffSections + 2) 0.0 })
          Wood = Array.create (Array.length box) (struct (0.0, 0.0)) }
    seq { 0 .. blocks - 1 } |> Seq.scan (fun struct (state, _) block -> oneBlock state block) (struct (still, [||])) |> Seq.tail

/// <summary>The wave a pick sends to the bridge when it lets the string go.</summary>
/// <param name="force">The force in newtons.</param>
/// <param name="resistance">The string's resistance.</param>
/// <param name="period">The samples of a period.</param>
/// <param name="place">Where the pick stands, as a share of the length from the bridge.</param>
/// <param name="release">The samples the string takes to slip from the pick.</param>
/// <returns>The wave.</returns>
/// <remarks>Letting go is a step of force. It sends a step both ways; the one that goes to the fret comes back turned over, so the bridge feels a box as long as the rest of the period.</remarks>
let releaseWave force resistance period place release =
    let height = force / (2.0 * resistance)
    let start = place * period / 2.0
    let finish = (1.0 - place / 2.0) * period
    Array.init (int (finish + release) + 2) (fun index -> height * (smooth ((float index - start) / release) - smooth ((float index - finish) / release)))

let steelSet =
    [ { Open = 40.0; Tension = 116.0; Bending = 6.0e-5; LowDecay = 15.0; HighDecay = 1.5; Place = -0.5 }
      { Open = 45.0; Tension = 133.0; Bending = 5.0e-5; LowDecay = 15.0; HighDecay = 1.8; Place = -0.3 }
      { Open = 50.0; Tension = 136.0; Bending = 4.0e-5; LowDecay = 14.0; HighDecay = 2.1; Place = -0.1 }
      { Open = 55.0; Tension = 134.0; Bending = 3.0e-5; LowDecay = 13.0; HighDecay = 2.4; Place = 0.1 }
      { Open = 59.0; Tension = 104.0; Bending = 6.1e-5; LowDecay = 12.0; HighDecay = 3.4; Place = 0.3 }
      { Open = 64.0; Tension = 104.0; Bending = 1.9e-5; LowDecay = 11.0; HighDecay = 3.6; Place = 0.5 } ]

let scaleLength = 0.648

/// <summary>A mode given by what is measured at a bridge.</summary>
/// <param name="hertz">Its frequency.</param>
/// <param name="quality">Its quality factor.</param>
/// <param name="peak">The height of its peak in the up and down admittance, in seconds a kilogram.</param>
/// <param name="rocking">Its share of rocking against its share of rising.</param>
/// <param name="radiates">How strongly the air hears it, with its sign.</param>
/// <param name="zone">The zone it is heard from.</param>
/// <returns>The mode.</returns>
let woodMode hertz quality peak rocking radiates zone =
    let upward = Math.Sqrt(peak * tau * hertz / quality)
    { Hertz = hertz; Quality = quality; Upward = upward; Rocking = upward * rocking; Radiates = radiates; Zone = zone }

/// <summary>The box of a guitar with a spruce top.</summary>
/// <param name="wood">How much the box speaks for itself: one for the usual box.</param>
/// <returns>Its movements: the air and the lowest modes one by one, then a field of them that grows denser than their widths.</returns>
/// <remarks>The frequencies, heights and losses are recalled orders of size for a steel-strung guitar, not a measured instrument; the field, and the zone each of its modes is heard from, are drawn by a rule from a mean admittance.</remarks>
let boxOf wood =
    let low =
        [ woodMode 101.0 (18.0 * wood) 0.016 0.05 1.3 0
          woodMode 193.0 (24.0 * wood) 0.024 0.05 1.3 1
          woodMode 229.0 (26.0 * wood) 0.010 0.10 0.75 5
          woodMode 281.0 (30.0 * wood) 0.004 0.90 0.40 3
          woodMode 367.0 (34.0 * wood) 0.008 0.30 -0.80 1
          woodMode 428.0 (34.0 * wood) 0.007 0.50 0.85 2 ]
    let bell seed index = (0.6 + 0.75 * abs (drawn seed index)) * float (sign (drawn (seed + 1) index))
    let field =
        List.unfold
            (fun struct (index, hertz) ->
                let gap = 34.0 + hertz / 200.0
                let mean = 0.0036 / (1.0 + (hertz / 3500.0) ** 2.0)
                let share = Math.Sqrt(mean * gap * 4.0)
                let heard = 1.0 * (1.0 + (hertz / 1000.0) ** 2.0) ** 0.80 / (1.0 + (hertz / 9500.0) ** 4.0)
                match hertz < 13000.0 with
                | false -> None
                | true ->
                    Some(
                        { Hertz = hertz + gap * 0.35 * drawn 1701 index
                          Quality = wood * (46.0 / (1.0 + hertz / 9000.0)) * (1.0 + 0.25 * drawn 1703 index)
                          Upward = share * bell 1705 index
                          Rocking = 0.45 * share * bell 1709 index
                          Radiates = heard * bell 1713 index
                          Zone = 1 + index % 5 },
                        struct (index + 1, hertz + gap)
                    ))
            (struct (0, 485.0))
    let louder mode = { mode with Radiates = mode.Radiates * wood ** (1.0 / (1.0 + (mode.Hertz / 700.0) ** 2.0)) }
    List.map louder (low @ field)

/// <summary>A steel-strung guitar.</summary>
/// <param name="wood">How much the box speaks for itself.</param>
/// <returns>The guitar.</returns>
let guitarOf wood = { Strings = steelSet; Box = boxOf wood; Link = BothWays; Lossy = true; Knocking = wood ** 1.5 }
