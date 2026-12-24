module internal Fonia.Instruments.StruckDrum

open System
open System.Runtime.Intrinsics
open Fonia.Instruments.Numbers
open Fonia.Instruments.Membrane

/// <summary>Which modes of a head can move.</summary>
type HeadModes =
    | Every
    | EvenDiameters
    | NoDiameters

/// <summary>One head of a drum.</summary>
type HeadPlan =
    {
        /// The skin.
        Skin: Skin
        /// The highest frequency kept, in hertz.
        Highest: float
        /// The modes that can move.
        Modes: HeadModes
        /// Further loss of the modes that push the whole air, in nepers a second: what they radiate and what the shell takes.
        Radiating: float
        /// The places it can be struck at: the distance from the centre and the angle, in metres and radians.
        Places: struct (float * float) list
        /// The radius of the contact in metres.
        Contact: float
        /// The angle from the axis under which it is heard far away.
        Tilt: float
        /// The distance of the microphone near the skin and its distance from the centre, in metres, and its level against the far one.
        Near: struct (float * float * float)
    }

/// <summary>What strikes: a stick or a beater.</summary>
type Beater =
    {
        /// The mass that takes part in kilograms.
        Weight: float
        /// The stiffness of the contact, in newtons a metre to the power of the exponent.
        Stiffness: float
        /// The exponent of the contact.
        Exponent: float
        /// The part of the force that depends on the speed of the contact, in seconds a metre: the loss in felt or wood.
        Yielding: float
        /// The speed of the softest stroke in metres a second.
        Slowest: float
        /// The speed of the hardest stroke in metres a second.
        Fastest: float
    }

/// <summary>The snare wires under the lower head.</summary>
type Wires =
    {
        /// The number of wires on one side of the middle line; as many mirror them on the other.
        Strands: int
        /// The distance between two wires in metres.
        Apart: float
        /// The length of a wire in metres.
        Length: float
        /// The mass of a metre in kilograms.
        Linear: float
        /// The lowest frequency of a wire in hertz.
        Lowest: float
        /// How much the wires differ from each other, as a part of that frequency.
        Unlike: float
        /// The number of odd modes kept of each wire, a whole number of vectors.
        Overtones: int
        /// The number of places on half a wire where it can touch the head.
        Touches: int
        /// The stiffness of the contact in newtons a metre, when wire and head meet by a tenth of a millimetre.
        Hardness: float
        /// The greatest stiffness the contact grows to as they meet harder, in newtons a metre.
        Hardest: float
        /// The loss of the contact in newton seconds a metre.
        Rubbing: float
        /// The loss of a wire in nepers a second.
        WireLoss: float
    }

/// <summary>How much a microphone hears of the struck head, of the other head and of the hole; a negative number turns the polarity over.</summary>
type Microphone =
    {
        /// The struck head.
        Struck: float
        /// The other head.
        Other: float
        /// The hole.
        Hollow: float
    }

/// <summary>A drum, in metres, kilograms and newtons.</summary>
type DrumPlan =
    {
        /// The head that is struck.
        Batter: HeadPlan
        /// The other head.
        Carry: HeadPlan
        /// The depth of the shell in metres.
        Depth: float
        /// The radius of the hole in the other head, in metres, or nought for none.
        Hole: float
        /// The part of the air's motion lost in the hole, in nepers a second.
        HoleLoss: float
        /// The seconds by which the pressure inside runs ahead of the squeeze: the loss in the air and in what lies in the drum.
        Stuffing: float
        /// What strikes it.
        Beater: Beater
        /// The wires, if it has any.
        Wires: Wires voption
        /// The microphone over the drum.
        Over: Microphone
        /// The microphone under it.
        Under: Microphone
        /// The seconds after which a stroke is no longer heard.
        Ringing: float
    }

/// <summary>Four modes of a head turned into numbers for each step.</summary>
[<Struct>]
type private FourModes =
    {
        /// Twice what the loss does to the older sample.
        Swing: Vector256<float>
        /// What the spring takes off that at the tension at rest: twice one less the cosine of the angle each mode turns in a step, after the loss.
        Stiff: Vector256<float>
        /// What the loss leaves of the older sample.
        Keep: Vector256<float>
        /// How far a newton moves each mode in a step.
        Push: Vector256<float>
        /// The volume each mode pushes aside for a metre of motion.
        Volume: Vector256<float>
        /// What each mode adds to the tension when squared.
        Stretch: Vector256<float>
        /// What is heard of the acceleration of each mode.
        Ear: Vector256<float>
    }

/// <summary>A head turned into numbers for each step.</summary>
type private Head =
    {
        /// The modes.
        Fours: FourModes array
        /// The heights of the modes at each place that can be struck.
        Strikes: Vector256<float> array array
        /// For each vector of modes, the steps after which neither it nor any after it is heard.
        Lasts: int array
    }

/// <summary>The wires turned into numbers for each step.</summary>
type private Strands =
    {
        /// Twice the cosine of the angle each mode of each wire turns in a step, after the loss.
        Turn: Vector256<float> array
        /// What the loss leaves of the older sample.
        Leave: float
        /// How far a newton moves a mode in a step.
        Shove: float
        /// The heights of the modes of a wire at each touch.
        Shapes: Vector256<float> array array
        /// The heights of the modes of the head under each touch of each wire.
        Below: Vector256<float32> array array
        /// The number of vectors that hold the modes of a wire.
        Overtone: int
        /// The number of touches on half a wire.
        Spots: int
        /// The stiffness of the contact at a tenth of a millimetre.
        Grip: float
        /// The greatest stiffness of the contact.
        Most: float
        /// The loss of the contact for each step.
        Rub: float
    }

/// <summary>A drum ready to be played.</summary>
type Drum =
    private
        {
            /// The plan.
            Plan: DrumPlan
            /// The struck head.
            Upper: Head
            /// The other head.
            Lower: Head
            /// The wires, if any.
            Netting: Strands voption
            /// The pressure for each cubic metre the air is squeezed by.
            Spring: float
            /// The steps by which the pressure runs ahead of the squeeze.
            Lag: float
            /// The area of the hole.
            HoleArea: float
            /// How far a newton moves the air in the hole in a step.
            HolePush: float
            /// What the loss in the hole leaves of the older sample.
            HoleKeep: float
            /// What the loss in the hole leaves of the newer one.
            HoleLead: float
        }

/// <summary>What the two microphones of a drum take of a stroke.</summary>
type Take =
    {
        /// The microphone over the drum.
        Above: float array
        /// The microphone under it.
        Beneath: float array
    }

/// <summary>The modes of a head that are kept.</summary>
/// <param name="plan">The head.</param>
/// <returns>The modes, lowest first.</returns>
let private modesOf plan =
    let skin = plan.Skin

    modesUnder (plan.Highest * 2.0 * Math.PI * skin.Radius / speed skin)
    |> Array.filter (fun mode ->
        match plan.Modes with
        | Every -> true
        | EvenDiameters -> mode.Diameters % 2 = 0
        | NoDiameters -> mode.Diameters = 0)

let private unheardNepers = 16.0

/// <summary>For each vector of modes, the steps after which neither it nor any after it is heard.</summary>
/// <param name="losses">The nepers each mode loses in a step.</param>
/// <returns>The steps, never growing.</returns>
/// <remarks>Sixteen nepers are 139 decibels.</remarks>
let private lastsOf losses =
    let steps =
        losses
        |> Array.chunkBySize (2 * lanes)
        |> Array.collect (fun group -> Array.create 2 (int (unheardNepers / Array.min group) + 1))

    Array.scanBack max steps 0 |> Array.truncate (Array.length steps)

/// <summary>A head as numbers for each step.</summary>
/// <param name="plan">The head.</param>
/// <returns>The modes, and the numbers.</returns>
/// <remarks>Each mode is stepped by the central difference with its frequency corrected, so that a free mode has exactly the frequency asked for. The air outside loads every mode; the air inside loads the modes that do not squeeze it.</remarks>
let private headOf plan =
    let skin = plan.Skin
    let modes = modesOf plan

    let laden mode =
        let sides = match mode.Diameters with | 0 -> 1.0 | _ -> 2.0
        1.0 + sides * airLoad skin mode / skin.Density

    let weights = modes |> Array.map (fun mode -> skinMass skin mode * laden mode)
    let turns = modes |> Array.map (fun mode -> 2.0 * Math.PI * skinHertz skin mode / sqrt (laden mode))

    let losses =
        modes
        |> Array.map (fun mode ->
            let wave = mode.Zero / skin.Radius

            let radiated =
                match mode.Diameters with
                | 0 -> plan.Radiating / float (mode.Circles * mode.Circles)
                | _ -> 0.0

            innerStep * (skin.Loss + skin.LossByWave * wave * wave + radiated))

    let struct (distance, aside, share) = plan.Near

    let ear =
        Array.map2
            (fun mode turn ->
                let wave = mode.Zero / skin.Radius
                let slow = sqrt (max 1.0 (wave * wave - (turn / airSpeed) ** 2.0))
                let far = farVolume skin plan.Tilt mode (turn / (2.0 * Math.PI)) / (2.0 * Math.PI)
                let near = share * skinHeight skin 0.0 aside 0.6 mode * exp (-slow * distance) / slow
                airDensity * (far + near) / (innerStep * innerStep))
            modes
            turns

    let leads = losses |> Array.map (fun loss -> 1.0 / (1.0 + loss))
    let swing = leads |> Array.map (fun lead -> 2.0 * lead) |> inPairedFours
    let stiff = Array.map2 (fun turn lead -> (2.0 - 2.0 * cos (turn * innerStep)) * lead) turns leads |> inPairedFours
    let keep = Array.map2 (fun loss lead -> (1.0 - loss) * lead) losses leads |> inPairedFours
    let push = Array.map2 (fun weight lead -> innerStep * innerStep / weight * lead) weights leads |> inPairedFours
    let volume = modes |> Array.map (skinVolume skin) |> inPairedFours
    let heard = inPairedFours ear

    let stretch =
        modes
        |> Array.map (fun mode ->
            let wave = mode.Zero / skin.Radius
            skin.Stretching * wave * wave * skinMass skin mode / skin.Density / (2.0 * Math.PI * skin.Radius * skin.Radius * skin.Tension))
        |> inPairedFours

    modes,
    { Fours =
        swing
        |> Array.mapi (fun index twice ->
            { Swing = twice
              Stiff = stiff[index]
              Keep = keep[index]
              Push = push[index]
              Volume = volume[index]
              Stretch = stretch[index]
              Ear = heard[index] })
      Strikes =
        plan.Places
        |> List.map (fun struct (radius, angle) -> modes |> Array.map (skinHeight skin plan.Contact radius angle) |> inPairedFours)
        |> Array.ofList
      Lasts = lastsOf losses }

/// <summary>The wires as numbers for each step.</summary>
/// <param name="skin">The skin they lie under.</param>
/// <param name="modes">The modes of that skin.</param>
/// <param name="wires">The wires.</param>
/// <returns>The numbers.</returns>
/// <remarks>The head and the wires are mirrored in both middle lines, so only a quarter of the touches is worked out and each counts four times on the head.</remarks>
let private strandsOf skin modes wires =
    let orders = Array.init wires.Overtones (fun index -> float (2 * index + 1))
    let places = Array.init wires.Touches (fun index -> (float index + 0.5) / float wires.Touches * 0.5 * wires.Length)
    let loss = innerStep * wires.WireLoss
    let weight = wires.Linear * wires.Length / 2.0

    { Turn =
        Array.init wires.Strands (fun strand ->
            let lowest = wires.Lowest * (1.0 + wires.Unlike * (2.0 * chance (strand + 1) - 1.0))
            orders |> Array.map (fun order -> 2.0 * cos (2.0 * Math.PI * lowest * order * innerStep) / (1.0 + loss)) |> inFours)
        |> Array.concat
      Leave = (1.0 - loss) / (1.0 + loss)
      Shove = innerStep * innerStep / weight / (1.0 + loss)
      Shapes = places |> Array.map (fun place -> orders |> Array.map (fun order -> cos (Math.PI * order * place / wires.Length)) |> inFours)
      Below =
        Array.Parallel.init wires.Strands (fun strand ->
            places
            |> Array.map (fun place ->
                let aside = (float strand + 0.5) * wires.Apart
                let radius = sqrt (place * place + aside * aside)
                modes |> Array.map (skinHeight skin 0.0015 radius (atan2 aside place)) |> inEights))
        |> Array.concat
      Overtone = (wires.Overtones + lanes - 1) / lanes
      Spots = wires.Touches
      Grip = wires.Hardness
      Most = wires.Hardest
      Rub = wires.Rubbing / innerStep }

/// <summary>A drum made ready from its plan.</summary>
/// <param name="plan">The plan.</param>
/// <returns>The drum.</returns>
let make plan =
    let area = Math.PI * plan.Batter.Skin.Radius * plan.Batter.Skin.Radius
    let holeArea = Math.PI * plan.Hole * plan.Hole
    let holeLoss = innerStep * plan.HoleLoss
    let _, upper = headOf plan.Batter
    let modes, lower = headOf plan.Carry

    { Plan = plan
      Upper = upper
      Lower = lower
      Netting = plan.Wires |> ValueOption.map (strandsOf plan.Carry.Skin modes)
      Spring = airDensity * airSpeed * airSpeed / (area * plan.Depth)
      Lag = plan.Stuffing * innerRate
      HoleArea = holeArea
      HolePush =
        (match plan.Hole > 0.0 with
         | true -> innerStep * innerStep / (airDensity * holeArea * 1.7 * plan.Hole) / (1.0 + holeLoss)
         | false -> 0.0)
      HoleKeep = (1.0 - holeLoss) / (1.0 + holeLoss)
      HoleLead = 1.0 / (1.0 + holeLoss) }

/// <summary>What acts on a head in a step.</summary>
[<Struct>]
type private Load =
    {
        /// The part by which the tension has grown, and one.
        Tension: Vector256<float>
        /// The force of the beater.
        Hit: Vector256<float>
        /// The pressure on the head, along its motion.
        Pressed: Vector256<float>
    }

/// <summary>What a pass over the modes of a head adds up to.</summary>
[<Struct>]
type private Pass =
    {
        /// What is heard.
        Sounds: float
        /// The volume pushed aside.
        Pushes: float
        /// The growth of the tension.
        Stretches: float
        /// The height where it is struck.
        Meets: float
    }

/// <summary>One step of a head: the modes before become the modes after, in the place of the older ones.</summary>
/// <param name="head">The head.</param>
/// <param name="now">The modes now.</param>
/// <param name="before">The modes one step ago, written over with those one step on.</param>
/// <param name="strike">The heights of the modes where it is struck.</param>
/// <param name="others">The further force on each mode.</param>
/// <param name="load">What acts on it.</param>
/// <param name="active">The number of vectors of modes that still move.</param>
/// <param name="index">The next mode.</param>
/// <param name="sounds">What is heard so far.</param>
/// <param name="pushes">The volume so far.</param>
/// <param name="stretches">The growth of the tension so far.</param>
/// <param name="meets">The height so far.</param>
/// <returns>What is heard, the volume pushed aside, the growth of the tension and the height where it is struck.</returns>
let rec private advance head now before strike others load active index sounds pushes stretches meets =
    match index < active with
    | false ->
        { Sounds = Vector256.Sum sounds
          Pushes = Vector256.Sum pushes
          Stretches = Vector256.Sum stretches
          Meets = Vector256.Sum meets }
    | true ->
        let four = &head.Fours[index]
        let q = Array.get now index
        let old = Array.get before index
        let shape = Array.get strike index
        let driven = load.Hit * shape + load.Pressed * four.Volume + Array.get others index
        let next = (four.Swing - four.Stiff * load.Tension) * q - four.Keep * old + four.Push * driven

        Array.set before index next

        advance
            head
            now
            before
            strike
            others
            load
            active
            (index + 1)
            (sounds + four.Ear * (next - q - q + old))
            (pushes + four.Volume * next)
            (stretches + four.Stretch * next * next)
            (meets + shape * next)

/// <summary>One step of a head.</summary>
/// <param name="head">The head.</param>
/// <param name="now">The modes now.</param>
/// <param name="before">The modes one step ago, written over with those one step on.</param>
/// <param name="strike">The heights of the modes where it is struck.</param>
/// <param name="others">The further force on each mode.</param>
/// <param name="active">The number of vectors of modes that still move.</param>
/// <param name="stretched">The part by which the tension has grown.</param>
/// <param name="force">The force of the beater.</param>
/// <param name="pressure">The pressure on the head, along its motion.</param>
/// <returns>What the modes add up to.</returns>
let private stepped head now before strike others active stretched force pressure =
    let none = Vector256<float>.Zero

    let load =
        { Tension = alike (1.0 + stretched)
          Hit = alike force
          Pressed = alike pressure }

    advance head now before strike others load active 0 none none none none

/// <summary>Everything the wires of one stroke keep from one step to the next.</summary>
type private Rattling =
    {
        /// How deep each touch was when it was last looked at; below nought is a gap.
        Depths: float array
        /// The step at which each touch was last looked at.
        Seen: int array
        /// The step at which each touch is to be looked at again.
        Next: int array
        /// The fastest each gap has closed of late, in metres a step.
        Fastest: float array
        /// Room for the forces on one wire.
        OnWire: Vector256<float> array
    }

let private easing = 0.0005

let private longestWait = 64.0

/// <summary>The touches of one wire on the head in a step.</summary>
/// <param name="margin">How many times faster than of late a gap may close before it is overlooked.</param>
/// <param name="strands">The wires.</param>
/// <param name="kept">What the wires keep.</param>
/// <param name="now">The modes of the wires now.</param>
/// <param name="headNow">The modes of the head now.</param>
/// <param name="onHead">The forces on the modes of the head, added to.</param>
/// <param name="at">The step.</param>
/// <param name="wire">The wire.</param>
/// <param name="spot">The next touch.</param>
/// <remarks>A gap that cannot close before a later step is not looked at until then. As long as no gap closes faster than the margin allows, the forces are the very ones that looking at every step gives.</remarks>
let rec private touch margin strands kept now headNow onHead at wire spot =
    let place = wire * strands.Spots + spot

    match spot < strands.Spots, spot < strands.Spots && at < Array.get kept.Next place with
    | false, _ -> ()
    | true, true -> touch margin strands kept now headNow onHead at wire (spot + 1)
    | true, false ->
        let below = Array.get strands.Below place
        let shape = Array.get strands.Shapes spot
        let deep = float (dotFrom below 0 headNow) - dotFrom now (wire * strands.Overtone) shape
        let deeper = deep - Array.get kept.Depths place
        let closing = deeper / float (max 1 (at - Array.get kept.Seen place))
        let waited = at - Array.get kept.Seen place
        let fastest = max closing (Array.get kept.Fastest place * (1.0 - easing * float waited))
        Array.set kept.Fastest place fastest
        Array.set kept.Depths place deep
        Array.set kept.Seen place at

        match deep > 0.0 with
        | false -> Array.set kept.Next place (at + max 1 (int (min longestWait (-deep / (margin * fastest)))))
        | true ->
            let force = max 0.0 (min strands.Most (strands.Grip * sqrt (deep * 1.0e4)) * deep + strands.Rub * deeper)
            pour (Vector256.Create(float32 (-4.0 * force))) below onHead 0
            pour (alike (2.0 * force)) shape kept.OnWire 0

        touch margin strands kept now headNow onHead at wire (spot + 1)

/// <summary>One mode after another of a wire, a step on.</summary>
/// <param name="strands">The wires.</param>
/// <param name="onWire">The forces on the modes of the wire.</param>
/// <param name="now">The modes of the wires now.</param>
/// <param name="before">Those one step ago, written over with those one step on.</param>
/// <param name="start">The place of the first mode of the wire.</param>
/// <param name="index">The next mode of the wire.</param>
let rec private drive strands onWire now before start index =
    match index < strands.Overtone with
    | false -> ()
    | true ->
        let place = start + index

        Array.set
            before
            place
            (Array.get strands.Turn place * Array.get now place
             - alike strands.Leave * Array.get before place
             + alike strands.Shove * Array.get onWire index)

        drive strands onWire now before start (index + 1)

/// <summary>One step of the wires: they are stepped, and what they do to the head is left in a run of forces.</summary>
/// <param name="margin">How many times faster than of late a gap may close before it is overlooked.</param>
/// <param name="strands">The wires.</param>
/// <param name="kept">What the wires keep.</param>
/// <param name="now">The modes of the wires now.</param>
/// <param name="before">Those one step ago, written over with those one step on.</param>
/// <param name="headNow">The modes of the head now.</param>
/// <param name="onHead">The forces on the modes of the head, noughts when it begins.</param>
/// <param name="at">The step.</param>
/// <param name="wire">The next wire.</param>
let rec private rattle margin strands kept now before headNow onHead at wire =
    match wire * strands.Overtone < Array.length now with
    | false -> ()
    | true ->
        Array.fill kept.OnWire 0 strands.Overtone Vector256<float>.Zero
        touch margin strands kept now headNow onHead at wire 0
        drive strands kept.OnWire now before (wire * strands.Overtone) 0
        rattle margin strands kept now before headNow onHead at (wire + 1)

/// <summary>The speed of a stroke.</summary>
/// <param name="beater">The beater.</param>
/// <param name="strength">The strength from nought to one.</param>
/// <returns>The speed in metres a second, even in ratio between the softest and the hardest.</returns>
let speedOf beater strength =
    beater.Slowest * (beater.Fastest / beater.Slowest) ** max 0.0 (min 1.0 strength)

/// <summary>The force of a beater on what it touches.</summary>
/// <param name="beater">The beater.</param>
/// <param name="deep">How deep it is pressed in, in metres.</param>
/// <param name="deeper">By how much more than a step ago.</param>
/// <returns>The force in newtons, never a pull.</returns>
let forceOf beater deep deeper =
    match deep > 0.0 with
    | false -> 0.0
    | true -> beater.Stiffness * deep ** beater.Exponent * max 0.0 (1.0 + beater.Yielding * deeper * innerRate)

/// <summary>The number of vectors of modes that still move some steps after the last touch.</summary>
/// <param name="lasts">For each vector of modes, the steps after which neither it nor any after it is heard.</param>
/// <param name="since">The steps since the last touch.</param>
/// <param name="active">The number that moved a step ago.</param>
/// <returns>The number.</returns>
let rec private stillMoving lasts since active =
    match active > 1 && since > Array.get lasts (active - 1) with
    | true -> stillMoving lasts since (active - 1)
    | false -> active

/// <summary>What the microphones take of one stroke on a drum at rest, the gaps under its wires watched as closely as asked.</summary>
/// <param name="margin">How many times faster than of late a gap may close before it is overlooked; without bound every gap is looked at in every step.</param>
/// <param name="drum">The drum.</param>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples of both microphones.</returns>
/// <remarks>Everything that moves is kept in arrays made for this one stroke. The cells hold the beater now and before, the place struck now and before, the air in the hole now and before, the volumes both heads push aside, the growth of both tensions and the volume squeezed out before.</remarks>
let watched margin drum strength place =
    let plan = drum.Plan
    let beater = plan.Beater
    let steps = 2 * int (plan.Ringing * innerRate / 2.0)
    let shape = drum.Upper.Strikes[place % Array.length drum.Upper.Strikes]
    let upperOne, upperTwo = Array.zeroCreate (Array.length shape), Array.zeroCreate (Array.length shape)
    let calm = Array.zeroCreate (Array.length shape)
    let wide = Array.length drum.Lower.Fours
    let lowerOne, lowerTwo = Array.zeroCreate wide, Array.zeroCreate wide
    let onLower, level = Array.zeroCreate wide, Array.zeroCreate wide
    let lowerSeen, lowerFelt = Array.zeroCreate (wide / 2), Array.zeroCreate (wide / 2)
    let wires = match drum.Netting with | ValueSome strands -> Array.length strands.Turn | ValueNone -> 0
    let wiresOne, wiresTwo = Array.zeroCreate wires, Array.zeroCreate wires
    let touches = match drum.Netting with | ValueSome strands -> Array.length strands.Below | ValueNone -> 0

    let kept =
        { Depths = Array.zeroCreate touches
          Seen = Array.zeroCreate touches
          Next = Array.zeroCreate touches
          Fastest = Array.create touches (beater.Fastest * innerStep)
          OnWire = Array.zeroCreate (match drum.Netting with | ValueSome strands -> strands.Overtone | ValueNone -> 0) }

    let cells = Array.zeroCreate 11
    let above, beneath = Array.zeroCreate (halvingTaps + steps), Array.zeroCreate (halvingTaps + steps)
    Array.set cells 1 (-(speedOf beater strength) * innerStep)

    let tick at upperNow upperBefore lowerNow lowerBefore wiresNow wiresBefore active =
        let stick = Array.get cells 0
        let deep = stick - cells[2]
        let force = forceOf beater deep (deep - (cells[1] - cells[3]))
        let plug = cells[4]
        let squeezed = cells[6] - cells[7] - drum.HoleArea * plug
        let pressure = drum.Spring * (squeezed + drum.Lag * (squeezed - cells[10]))

        match drum.Netting with
        | ValueSome strands ->
            narrow lowerNow lowerSeen 0
            Array.fill lowerFelt 0 (wide / 2) Vector256<float32>.Zero
            rattle margin strands kept wiresNow wiresBefore lowerSeen lowerFelt at 0
            widen lowerFelt onLower 0
        | ValueNone -> ()

        let upper = stepped drum.Upper upperNow upperBefore shape calm active cells[8] force -pressure
        let lower = stepped drum.Lower lowerNow lowerBefore level onLower wide cells[9] 0.0 pressure
        let plugNext = 2.0 * plug * drum.HoleLead - drum.HoleKeep * cells[5] + drum.HolePush * drum.HoleArea * pressure
        let hole = airDensity * drum.HoleArea * (plugNext - 2.0 * plug + cells[5]) * innerRate * innerRate / (2.0 * Math.PI)
        Array.set cells 0 (2.0 * stick - cells[1] - innerStep * innerStep * force / beater.Weight)
        Array.set cells 1 stick
        Array.set cells 3 cells[2]
        Array.set cells 2 upper.Meets
        Array.set cells 5 plug
        Array.set cells 4 plugNext
        Array.set cells 6 upper.Pushes
        Array.set cells 7 lower.Pushes
        Array.set cells 8 upper.Stretches
        Array.set cells 9 lower.Stretches
        Array.set cells 10 squeezed

        let heard microphone =
            -microphone.Struck * upper.Sounds + microphone.Other * lower.Sounds + microphone.Hollow * hole

        Array.set above (halvingTaps + at) (heard plan.Over)
        Array.set beneath (halvingTaps + at) (heard plan.Under)
        force > 0.0

    let rec run at touched active =
        match at < steps with
        | false -> ()
        | true ->
            let first = tick at upperOne upperTwo lowerOne lowerTwo wiresOne wiresTwo active
            let second = tick (at + 1) upperTwo upperOne lowerTwo lowerOne wiresTwo wiresOne active

            match first || second with
            | true -> run (at + 2) at (Array.length shape)
            | false -> run (at + 2) touched (stillMoving drum.Upper.Lasts (at - touched) active)

    run 0 0 (Array.length shape)
    { Above = halved above; Beneath = halved beneath }

/// <summary>What the microphones take of one stroke on a drum at rest.</summary>
/// <param name="drum">The drum.</param>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples of both microphones.</returns>
let strike drum strength place = watched 3.0 drum strength place
