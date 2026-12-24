module internal Fonia.Instruments.Cymbals

open System
open System.Runtime.Intrinsics
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers
open Fonia.Instruments.Membrane
open Fonia.Instruments.StruckDrum

/// <summary>A round plate with a free edge, curved like a shallow bowl.</summary>
type Plate =
    {
        /// The radius in metres.
        Rim: float
        /// The thickness in metres.
        Thickness: float
        /// The mass of a cubic metre in kilograms.
        Heaviness: float
        /// The stiffness of the metal in pascals.
        Young: float
        /// How much the metal narrows when it is pulled.
        Poisson: float
        /// The radius of the sphere it is cut from, in metres.
        Bowl: float
    }

/// <summary>A mode of a plate.</summary>
type PlateMode =
    {
        /// The number of nodal diameters.
        Lines: int
        /// The place of the mode among those with as many diameters, from nought.
        Rank: int
        /// The wave number times the radius.
        Root: float
        /// How much of the part that clings to the edge there is.
        Cling: float
    }

/// <summary>Two plates pressed together on a stand, and what plays them.</summary>
type HatPlan =
    {
        /// The upper plate.
        Upper: Plate
        /// The lower plate.
        Lower: Plate
        /// The highest frequency kept, in hertz.
        Highest: float
        /// The loss of the metal and the stand in nepers a second.
        Losing: float
        /// Further loss at ten kilohertz in nepers a second, growing with the frequency.
        Airing: float
        /// The number of places around the rim where the plates can touch.
        Around: int
        /// The stiffness of each touch in newtons a metre.
        Touch: float
        /// The loss of each touch in newton seconds a metre.
        Rubbing: float
        /// The unevenness of the rims in metres.
        Uneven: float
        /// The distance in metres by which the plates are pressed into each other.
        Pressed: float
        /// The loss the pressed plates take from each other where they rub, in nepers a second.
        Clasp: float
        /// The stick.
        Stick: Beater
        /// The parts of the radius at which it strikes, with the angle.
        Spots: struct (float * float) list
        /// The angle from the axis under which it is heard.
        Aside: float
        /// How much is heard of the lower plate.
        Below: float
        /// The seconds after which a stroke is no longer heard.
        Lasting: float
    }

/// <summary>What the free edge leaves over for a wave number, nought at a mode, and how much of the part that clings to the edge there is.</summary>
/// <param name="poisson">How much the metal narrows.</param>
/// <param name="lines">The number of nodal diameters.</param>
/// <param name="root">The wave number times the radius.</param>
/// <returns>The two numbers.</returns>
/// <remarks>Neither a bending moment nor a shearing force at the edge of a thin plate, after Kirchhoff.</remarks>
let edge poisson lines root =
    let square = float (lines * lines)
    let narrow = 1.0 - poisson
    let struct (value, after) = besselPair lines root
    let struct (clings, clingsAfter) = clingingPair lines root
    let slope = float lines * value - root * after
    let steep = float lines + root * clingsAfter / clings
    let moment = root * root * value + narrow * (slope - square * value)
    let answer = root * root - narrow * (steep - square)
    let shear = root * root * slope + narrow * square * (slope - value)
    let reply = root * root * steep - narrow * square * (steep - 1.0)
    struct ((moment * reply - shear * answer) / root ** 5.0, moment / answer)

/// <summary>The modes of a free round plate under a wave number.</summary>
/// <param name="poisson">How much the metal narrows.</param>
/// <param name="most">The greatest wave number times the radius.</param>
/// <returns>The modes, by diameters and then by rank, without the motions of the plate as a whole.</returns>
let plateModes poisson most =
    let left lines root =
        let struct (over, _) = edge poisson lines root
        over

    Array.Parallel.init (int most + 1) (fun lines ->
        [| max 0.8 (0.7 * float lines) .. 0.1 .. most + 0.1 |]
        |> Array.map (fun root -> struct (root, left lines root))
        |> Array.pairwise
        |> Array.filter (fun (struct (_, before), struct (_, after)) -> sign before <> sign after)
        |> Array.mapi (fun rank (struct (low, _), struct (high, _)) ->
            let root = crossing (left lines) low high 42
            let struct (_, cling) = edge poisson lines root

            { Lines = lines
              Rank = rank
              Root = root
              Cling = cling }))
    |> Array.concat
    |> Array.filter (fun mode -> mode.Root < most)

/// <summary>The height of a mode along the radius.</summary>
/// <param name="mode">The mode.</param>
/// <returns>The height for a part of the radius, counted from the centre.</returns>
let along mode =
    let struct (atEdge, _) = clingingPair mode.Lines mode.Root

    fun part ->
        let struct (clings, _) = clingingPair mode.Lines (mode.Root * part)
        bessel mode.Lines (mode.Root * part) + mode.Cling * clings / atEdge * exp (mode.Root * (part - 1.0))

/// <summary>The root of the stiffness of a plate against bending over its mass.</summary>
/// <param name="plate">The plate.</param>
/// <returns>The number, in square metres a second.</returns>
let stiffnessOf plate =
    let bending = plate.Young * plate.Thickness ** 3.0 / (12.0 * (1.0 - plate.Poisson * plate.Poisson))
    sqrt (bending / (plate.Heaviness * plate.Thickness))

/// <summary>The frequency of a mode of a curved plate.</summary>
/// <param name="plate">The plate.</param>
/// <param name="mode">The mode.</param>
/// <returns>The frequency in hertz.</returns>
/// <remarks>Shallow shells: a mode that stretches the metal is stiffened by the curvature alike at every wave number; those with diameters only bend without stretching.</remarks>
let bowlHertz plate mode =
    let flat = (mode.Root / plate.Rim) ** 2.0 * stiffnessOf plate / tau
    let curved = sqrt (plate.Young / plate.Heaviness) / plate.Bowl / tau

    match mode.Rank, mode.Lines with
    | 0, lines when lines >= 2 -> flat
    | _ -> sqrt (flat * flat + curved * curved)

let private steps = 160

let private simpson =
    Array.init (steps + 1) (fun index ->
        match index, index % 2 with
        | 0, _ -> 1.0
        | last, _ when last = steps -> 1.0
        | _, 1 -> 4.0
        | _ -> 2.0)

/// <summary>An integral along the radius, by Simpson's rule.</summary>
/// <param name="read">What is added up, from the place of a step and the part of the radius it lies at.</param>
/// <returns>The integral over the radius from nought to one.</returns>
let private overRadius read =
    simpson |> Array.mapi (fun index weight -> weight * read index (float index / float steps)) |> Array.sum |> (fun total -> total / (3.0 * float steps))

/// <summary>What a mode sends far away.</summary>
/// <param name="plate">The plate.</param>
/// <param name="aside">The angle from the axis.</param>
/// <param name="hertz">The frequency.</param>
/// <param name="shape">The heights along the radius at even steps.</param>
/// <param name="lines">The nodal diameters.</param>
/// <returns>The volume it seems to push from there, in square metres for a metre of motion.</returns>
/// <remarks>The Rayleigh integral around the circle in closed form and along the radius by Simpson's rule, less what goes round the rim of a plate that has no wall about it.</remarks>
let private sent plate aside hertz shape lines =
    let across = tau * hertz / airSpeed * plate.Rim
    let free = across / sqrt (1.0 + across * across)
    let total = overRadius (fun index part -> Array.get shape index * part * bessel lines (across * sin aside * part))
    let side = match lines / 2 % 2 with | 0 -> 1.0 | _ -> -1.0
    side * free * total * tau * plate.Rim * plate.Rim

/// <summary>What is known of a mode before it is stepped.</summary>
type private Known =
    {
        /// The mode.
        Mode: PlateMode
        /// Its mass in kilograms.
        Weight: float
        /// Its frequency in hertz.
        Hertz: float
        /// Its height at the rim.
        AtRim: float
        /// What it sends far away.
        Far: float
    }

/// <summary>Modes with as many diameters on one side: a gathering, which the rim meets as one.</summary>
type private Gathering =
    {
        /// The number of nodal diameters.
        Spokes: int
        /// Which of the two that stand across each other it is.
        Side: int
        /// The modes.
        Members: Known array
    }

/// <summary>A plate as numbers for each step. Four gatherings lie side by side in a band of vectors, one mode of each in every vector.</summary>
type private Sheet =
    {
        /// Twice the cosine of the angle each mode turns in a step, after the loss.
        Turn: Vector256<float> array
        /// What the loss leaves of the older sample.
        Leave: Vector256<float> array
        /// How far a newton moves each mode in a step.
        Shove: Vector256<float> array
        /// The height of each mode at the rim.
        Border: Vector256<float> array
        /// What is heard of the acceleration of each mode.
        Heard: Vector256<float> array
        /// The heights of the modes at each place that can be struck.
        Struck: Vector256<float> array array
        /// The first vector of each band, and the end of the last.
        Starts: int array
        /// The heights of the gatherings around the rim, for each touch.
        Round: Vector256<float> array array
        /// How far each touch moves for a newton at each touch, once everything is still.
        Yields: float array array
    }

/// <summary>A closed hi-hat ready to be played.</summary>
type Hat =
    private
        {
            /// The plan.
            Made: HatPlan
            /// The upper plate.
            Over: Sheet
            /// The lower plate.
            Under: Sheet
            /// The unevenness at each touch.
            Bumps: float array
            /// The force of each touch while nothing moves.
            Resting: float array
        }

/// <summary>The height of a gathering around the plate.</summary>
/// <param name="gathering">The gathering.</param>
/// <param name="angle">The angle.</param>
/// <returns>The height.</returns>
let private aroundAt gathering angle =
    match gathering.Side with
    | 0 -> cos (float gathering.Spokes * angle)
    | _ -> sin (float gathering.Spokes * angle)

/// <summary>A plate as numbers for each step.</summary>
/// <param name="plan">The hi-hat.</param>
/// <param name="angles">The angles of the touches.</param>
/// <param name="salt">A number that sets one plate's chance apart from the other's.</param>
/// <param name="plate">The plate.</param>
/// <returns>The numbers.</returns>
/// <remarks>Modes with diameters come in two that stand across each other; hammering sets their frequencies a little apart, here by chance within half a hundredth.</remarks>
let private sheetOf plan angles salt plate =
    let known =
        plateModes plate.Poisson (plate.Rim * sqrt (tau * plan.Highest / stiffnessOf plate))
        |> Array.Parallel.map (fun mode ->
            let height = along mode
            let shape = Array.init (steps + 1) (fun index -> height (float index / float steps))
            let turns = match mode.Lines with | 0 -> tau | _ -> Math.PI
            let hertz = bowlHertz plate mode

            { Mode = mode
              Weight =
                plate.Heaviness * plate.Thickness * plate.Rim * plate.Rim * turns
                * overRadius (fun index part -> shape[index] * shape[index] * part)
              Hertz = hertz
              AtRim = shape[steps]
              Far = sent plate plan.Aside hertz shape mode.Lines })

    let gathered =
        known
        |> Array.groupBy _.Mode.Lines
        |> Array.collect (fun (lines, members) ->
            match lines with
            | 0 -> [| { Spokes = 0; Side = 0; Members = members } |]
            | _ -> [| { Spokes = lines; Side = 0; Members = members }; { Spokes = lines; Side = 1; Members = members } |])

    let bands = Array.chunkBySize lanes gathered
    let deepest band = band |> Array.map (fun gathering -> Array.length gathering.Members) |> Array.max

    let read take =
        bands
        |> Array.collect (fun band ->
            Array.init (deepest band) (fun rank ->
                band
                |> Array.map (fun gathering ->
                    match rank < Array.length gathering.Members with
                    | true -> take gathering gathering.Members[rank]
                    | false -> 0.0)))
        |> Array.collect inFours

    let hertzOf gathering one =
        one.Hertz * (1.0 + 0.005 * (chance (salt + 200 * gathering.Spokes + 2 * one.Mode.Rank + gathering.Side) - 0.5))

    let lossOf gathering one = innerStep * (plan.Losing + plan.Airing * hertzOf gathering one / 10000.0)
    let turnOf gathering one = 2.0 * cos (tau * hertzOf gathering one * innerStep) / (1.0 + lossOf gathering one)
    let leaveOf gathering one = (1.0 - lossOf gathering one) / (1.0 + lossOf gathering one)
    let shoveOf gathering one = innerStep * innerStep / one.Weight / (1.0 + lossOf gathering one)

    let yielding =
        gathered
        |> Array.map (fun gathering ->
            gathering.Members
            |> Array.sumBy (fun one -> one.AtRim * one.AtRim * shoveOf gathering one / (1.0 - turnOf gathering one + leaveOf gathering one)))

    { Turn = read turnOf
      Leave = read leaveOf
      Shove = read shoveOf
      Border = read (fun _ one -> one.AtRim)
      Heard = read (fun gathering one -> airDensity * one.Far * aroundAt gathering 0.4 / tau / (innerStep * innerStep))
      Struck =
        plan.Spots
        |> List.map (fun struct (part, angle) -> read (fun gathering one -> along one.Mode part * aroundAt gathering angle))
        |> Array.ofList
      Starts = bands |> Array.map deepest |> Array.scan (+) 0
      Round = angles |> Array.map (fun angle -> gathered |> Array.map (fun gathering -> aroundAt gathering angle) |> inFours)
      Yields =
        angles
        |> Array.map (fun here ->
            angles
            |> Array.map (fun there ->
                Array.fold2 (fun total gathering soft -> total + soft * aroundAt gathering here * aroundAt gathering there) 0.0 gathered yielding)) }

/// <summary>The forces between two pressed plates that lie still.</summary>
/// <param name="stiff">The stiffness of a touch.</param>
/// <param name="yields">How far the touches move apart for a newton at each of them.</param>
/// <param name="pressed">How deep each touch would be if nothing gave way.</param>
/// <param name="turns">The turns left.</param>
/// <param name="forces">The forces so far.</param>
/// <returns>The forces in newtons, none of them a pull.</returns>
/// <remarks>Gauss and Seidel's iteration, held at nought: it converges for touches that give way to forces as springs do.</remarks>
let rec settled stiff yields pressed turns forces =
    match turns with
    | 0 -> forces
    | _ ->
        [ 0 .. Array.length forces - 1 ]
        |> List.fold
            (fun reached place ->
                let row = Array.get yields place
                let others = Array.fold2 (fun total soft force -> total + soft * force) 0.0 row reached - row[place] * Array.get reached place
                Array.updateAt place (max 0.0 (stiff * (Array.get pressed place - others) / (1.0 + stiff * row[place]))) reached)
            forces
        |> settled stiff yields pressed (turns - 1)

/// <summary>A hi-hat made ready from its plan.</summary>
/// <param name="plan">The plan.</param>
/// <returns>The hi-hat, its plates at rest.</returns>
let hatOf plan =
    let angles = Array.init plan.Around (fun index -> tau * (float index + 0.7 * chance (index + 31)) / float plan.Around)
    let bumps = Array.init plan.Around (fun index -> plan.Uneven * chance (index + 77))
    let over = sheetOf plan angles 10000 plan.Upper
    let under = sheetOf plan angles 50000 plan.Lower

    { Made = plan
      Over = over
      Under = under
      Bumps = bumps
      Resting =
        settled
            plan.Touch
            (Array.map2 (Array.map2 (+)) over.Yields under.Yields)
            (bumps |> Array.map (fun bump -> plan.Pressed - bump))
            2000
            (Array.zeroCreate plan.Around) }

/// <summary>The modes of a plate that lies still under the forces at its rim.</summary>
/// <param name="sheet">The plate.</param>
/// <param name="rims">The force of the rim on each gathering.</param>
/// <returns>The modes.</returns>
let private bentBy sheet rims =
    sheet.Starts
    |> Array.pairwise
    |> Array.mapi (fun band (first, last) ->
        Array.init (last - first) (fun index ->
            let at = first + index

            Array.get rims band * Array.get sheet.Border at * Array.get sheet.Shove at
            / (alike 1.0 - Array.get sheet.Turn at + Array.get sheet.Leave at)))
    |> Array.concat

/// <summary>What a pass over the modes of a plate adds up to.</summary>
[<Struct>]
type private Sweep =
    {
        /// The height at the rim.
        AtEdge: Vector256<float>
        /// What is heard.
        Sound: Vector256<float>
        /// The height where the stick strikes.
        Meeting: Vector256<float>
    }

/// <summary>What acts on the modes of a band in a step.</summary>
[<Struct>]
type private Push =
    {
        /// The force of the stick, along the motion.
        Stick: Vector256<float>
        /// The force of the rim.
        Edge: Vector256<float>
        /// The part of its speed a mode loses in a step to the other plate.
        Held: Vector256<float>
    }

/// <summary>One step of the modes of a band: the modes before become the modes after, in the place of the older ones.</summary>
/// <param name="sheet">The plate.</param>
/// <param name="now">The modes now.</param>
/// <param name="before">The modes one step ago, written over with those one step on.</param>
/// <param name="struck">The heights of the modes under the stick.</param>
/// <param name="push">What acts on them.</param>
/// <param name="last">The end of the band.</param>
/// <param name="index">The next vector of modes.</param>
/// <param name="border">The height at the rim so far.</param>
/// <param name="sound">What is heard so far.</param>
/// <param name="meeting">The height under the stick so far.</param>
/// <returns>What they add up to.</returns>
let rec private sweep sheet now before struck push last index border sound meeting =
    match index < last with
    | false -> { AtEdge = border; Sound = sound; Meeting = meeting }
    | true ->
        let q = Array.get now index
        let old = Array.get before index
        let edge = Array.get sheet.Border index
        let shape = Array.get struck index

        let next =
            Array.get sheet.Turn index * q - Array.get sheet.Leave index * old
            + Array.get sheet.Shove index * (push.Stick * shape + push.Edge * edge)
            - push.Held * (q - old)

        Array.set before index next

        sweep
            sheet
            now
            before
            struck
            push
            last
            (index + 1)
            (border + edge * next)
            (sound + Array.get sheet.Heard index * (next - q - q + old))
            (meeting + shape * next)

/// <summary>One step of a plate, from one band on.</summary>
/// <param name="sheet">The plate.</param>
/// <param name="now">The modes now.</param>
/// <param name="before">The modes one step ago, written over with those one step on.</param>
/// <param name="struck">The heights of the modes under the stick.</param>
/// <param name="push">What acts on every band.</param>
/// <param name="rims">The force of the rim on each gathering.</param>
/// <param name="reached">Where the height of each gathering at the rim is left.</param>
/// <param name="sound">What is heard so far.</param>
/// <param name="meeting">The height under the stick so far.</param>
/// <param name="band">The next band.</param>
/// <returns>What is heard, and the height under the stick.</returns>
let rec private swing sheet now before struck push rims reached sound meeting band =
    match band < Array.length sheet.Starts - 1 with
    | false -> struct (Vector256.Sum<float> sound, Vector256.Sum<float> meeting)
    | true ->
        let first, last = sheet.Starts[band], sheet.Starts[band + 1]
        let made = sweep sheet now before struck { push with Edge = Array.get rims band } last first Vector256.Zero sound meeting
        Array.set reached band made.AtEdge
        swing sheet now before struck push rims reached made.Sound made.Meeting (band + 1)

/// <summary>What the rims of both plates keep from one step to the next.</summary>
type private Rims =
    {
        /// The height of each gathering of the upper plate.
        Upwards: Vector256<float> array
        /// The height of each gathering of the lower plate.
        Downwards: Vector256<float> array
        /// The force on each gathering of the upper plate.
        OnUpper: Vector256<float> array
        /// The force on each gathering of the lower plate.
        OnLower: Vector256<float> array
        /// How deep each touch was a step ago.
        Depths: float array
    }

/// <summary>The touches of the two rims in a step, from one of them on.</summary>
/// <param name="hat">The hi-hat.</param>
/// <param name="rims">What the rims keep.</param>
/// <param name="place">The next touch.</param>
let rec private meet hat rims place =
    match place < Array.length rims.Depths with
    | false -> ()
    | true ->
        let deep =
            dotFrom hat.Under.Round[place] 0 rims.Downwards - dotFrom hat.Over.Round[place] 0 rims.Upwards
            + hat.Made.Pressed
            - Array.get hat.Bumps place

        match deep > 0.0 with
        | false -> ()
        | true ->
            let force = max 0.0 (hat.Made.Touch * deep + hat.Made.Rubbing * (deep - Array.get rims.Depths place) * innerRate)
            pour (alike force) hat.Over.Round[place] rims.OnUpper 0
            pour (alike -force) hat.Under.Round[place] rims.OnLower 0

        Array.set rims.Depths place deep
        meet hat rims (place + 1)

/// <summary>The forces on the gatherings of a plate that is pressed against the other and lies still.</summary>
/// <param name="sheet">The plate.</param>
/// <param name="side">One if it is pushed upwards, less one if downwards.</param>
/// <param name="resting">The force of each touch.</param>
/// <returns>The forces.</returns>
let private leaningOn sheet side resting =
    Array.fold2
        (fun total row force -> Array.map2 (fun sum height -> sum + alike (side * force) * height) total row)
        (Array.create (Array.length sheet.Starts - 1) Vector256.Zero)
        sheet.Round
        resting

/// <summary>The heights of the gatherings of a plate at its rim.</summary>
/// <param name="sheet">The plate.</param>
/// <param name="modes">The modes.</param>
/// <returns>The heights.</returns>
let private atRim sheet modes =
    sheet.Starts
    |> Array.pairwise
    |> Array.map (fun (first, last) ->
        Array.fold2 (fun total height mode -> total + height * mode) Vector256<float>.Zero sheet.Border[first .. last - 1] (Array.sub modes first (last - first)))

/// <summary>One stroke of the stick on a closed hi-hat at rest.</summary>
/// <param name="hat">The hi-hat.</param>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples.</returns>
/// <remarks>Heights are counted upwards, the stick downwards. The cells hold the stick now and before, and the height of the plate under it now and before.</remarks>
let strikeHat hat strength place =
    let plan = hat.Made
    let count = 2 * int (plan.Lasting * innerRate / 2.0)
    let struck = hat.Over.Struck[place % Array.length hat.Over.Struck]
    let calm = Array.zeroCreate (Array.length hat.Under.Turn)
    let overOne = leaningOn hat.Over 1.0 hat.Resting |> bentBy hat.Over
    let underOne = leaningOn hat.Under -1.0 hat.Resting |> bentBy hat.Under

    let rims =
        { Upwards = atRim hat.Over overOne
          Downwards = atRim hat.Under underOne
          OnUpper = Array.zeroCreate (Array.length hat.Over.Starts - 1)
          OnLower = Array.zeroCreate (Array.length hat.Under.Starts - 1)
          Depths = hat.Resting |> Array.map (fun force -> force / plan.Touch) }

    let overTwo, underTwo = Array.copy overOne, Array.copy underOne
    let here = -(dotFrom struck 0 overOne)
    let cells = [| here; here - speedOf plan.Stick strength * innerStep; here; here |]
    let heard = Array.zeroCreate (halvingTaps + count)
    let held = alike (2.0 * innerStep * plan.Clasp)

    let tick at overNow overBefore underNow underBefore =
        let stick = Array.get cells 0
        let deep = stick - cells[2]
        let force = forceOf plan.Stick deep (deep - (cells[1] - cells[3]))
        Array.fill rims.OnUpper 0 (Array.length rims.OnUpper) Vector256.Zero
        Array.fill rims.OnLower 0 (Array.length rims.OnLower) Vector256.Zero
        meet hat rims 0
        let none = { Stick = Vector256.Zero; Edge = Vector256.Zero; Held = held }

        let struct (above, meeting) =
            swing hat.Over overNow overBefore struck { none with Stick = alike -force } rims.OnUpper rims.Upwards Vector256.Zero Vector256.Zero 0

        let struct (below, _) = swing hat.Under underNow underBefore calm none rims.OnLower rims.Downwards Vector256.Zero Vector256.Zero 0
        Array.set cells 0 (2.0 * stick - cells[1] - innerStep * innerStep * force / plan.Stick.Weight)
        Array.set cells 1 stick
        Array.set cells 3 cells[2]
        Array.set cells 2 -meeting
        Array.set heard (halvingTaps + at) (above + plan.Below * below)

    let rec run at =
        match at < count with
        | false -> ()
        | true ->
            tick at overOne overTwo underOne underTwo
            tick (at + 1) overTwo overOne underTwo underOne
            run (at + 2)

    run 0
    halved heard
