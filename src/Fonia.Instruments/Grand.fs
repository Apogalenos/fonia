module internal Fonia.Instruments.Grand

open System
open Fonia.Instruments.Signal
open Fonia.Instruments.Voice
open Fonia.Instruments.Performing

/// <summary>The brightness of the first instants, carried by the strings' own partials.</summary>
/// <param name="struck">The note.</param>
/// <param name="hertz">The frequency of the partial.</param>
/// <returns>The decibels above the partial's own level.</returns>
/// <remarks>The wave the hammer sends to the bridge is brighter on its first journeys than it ever is again. A softer blow has a longer contact and hardly any of it.</remarks>
let crestOf struck hertz =
    let k = hertz / 1000.0
    let most = between 7.0 4.0 ((struck.Midi - 36.0) / 48.0)
    match k < 1.0 with
    | true -> -60.0
    | false -> min most (-12.0 + 3.6 * k) - 22.0 * (0.95 - struck.Strength)

/// <summary>What the felt, the wood round the strings and the key bed give under one blow.</summary>
/// <param name="struck">The note.</param>
/// <returns>The rings, all short and none a multiple of another.</returns>
let thudOf struck =
    let upper = 0.05 * (struck.Midi - 60.0) + 6.0 * (struck.Strength - 0.95)
    [ 83.0, 0.075, -32.0
      127.0, 0.070, -29.0
      181.0, 0.062, -28.5
      239.0, 0.055, -30.0
      317.0, 0.047, -31.5
      421.0, 0.040, -33.0
      563.0, 0.032, -34.0
      739.0, 0.026, -35.5
      983.0, 0.020, -37.0
      1310.0, 0.016, -39.0
      1770.0, 0.012, -41.0 ]
    |> List.map (fun (hertz, decay, decibels) -> { Hertz = hertz; Decay = decay; Level = gainOf (decibels + upper) })

let pianoWires =
    { Wire = fun midi -> 2.3e-4 * 2.0 ** ((midi - 60.0) / 7.5) + 7.0e-5 * 2.0 ** ((28.0 - midi) / 9.0)
      Tuning =
        fun midi ->
            let near scale = 1.0 + 0.4 * drawn 31 (int midi * 3 + scale)
            match midi with
            | low when low < 32.0 -> [ 0.0 ]
            | low when low < 44.0 -> [ -0.6 * near 0; 0.65 * near 1 ]
            | _ -> [ -0.85 * near 0; 0.15 * near 1; 0.95 * near 2 ]
      StrikePlace = fun midi -> between 0.122 0.07 ((midi - 60.0) / 45.0)
      PartialDecibels =
        fun struck n hertz ->
            let low = held ((60.0 - struck.Midi) / 24.0)
            let high = max 0.0 (struck.Midi - 68.0)
            let k = hertz / 1000.0
            let softness = 1.0 + 1.0 * (0.95 - struck.Strength)
            let shelf = between 4.8 8.6 low * (1.0 - 0.45 * held (high / 16.0)) * k ** between 1.0 0.72 low
            let first = match n with | 1.0 -> 0.0 | 2.0 -> 1.0 + 0.9 * high | _ -> between 5.0 6.0 low + 0.75 * high
            let deep = 10.0 * Math.Log10(1.0 + (40.0 / hertz) ** 4.0) * 2.0
            -(first + softness * shelf + deep)
      Unevenness = 5.0
      Straying = Unbound
      Spread = fun _ -> 1.0
      Fall =
        fun midi hertz ->
            let first = 2.0 * 2.0 ** ((midi - 36.0) / 10.8)
            min 44.0 first + 6.5 * (hertz / 1000.0) ** 0.7
      Arrival = fun midi -> between 0.007 0.0015 ((midi - 36.0) / 36.0)
      SlowLevel = 0.24
      SlowRatio = 3.8
      Stretching = fun midi -> between -8.0 -45.0 ((midi - 36.0) / 24.0)
      Crest = crestOf
      CrestFall = fun hertz -> 0.09 / Math.Sqrt(hertz / 2000.0)
      Thud = thudOf
      Felt = fun struck -> between 0.0045 0.0022 ((struck.Strength - 0.3) / 0.65) * between 1.0 0.6 ((struck.Midi - 48.0) / 40.0) }

let pianoVoice =
    { Vibrator = Hammered pianoWires
      Contact = fun _ -> 0.0
      Strike = 0.003
      Coupled = fun _ -> []
      Knocks =
        [ { Moment = AtRelease
            Delay = 0.004
            Band = fun _ -> 90.0, 600.0
            Rise = 0.006
            Fall = 0.12
            Decibels = fun _ -> -38.0
            Path = ThroughBody } ]
      Damping =
        fun midi ->
            match midi >= 89.0 with
            | true -> 12.0
            | false -> between 0.45 0.16 ((midi - 30.0) / 50.0)
      StruckRange = 24.0
      Longest = 11.0 }

/// <summary>A time during which the pedal is down.</summary>
type Pedal =
    {
        /// The second at which it goes down.
        Down: float
        /// The second at which it comes up.
        Up: float
    }

/// <summary>A sound thrown back by the lid, the floor or a wall.</summary>
type Reflection =
    {
        /// The seconds it comes later.
        Later: float
        /// Its level, negative when turned over.
        Returned: float
        /// The hertz above which it is dulled.
        Dulled: float
    }

/// <summary>What stands round the strings of a grand piano.</summary>
type Surroundings =
    {
        /// The resonances of the wooden body.
        Body: BodyMode list
        /// The level of the wooden body against the strings.
        Wood: float
        /// The level of the strings' own sound.
        Wire: float
        /// The reflections of the lid, the floor and the stage.
        Reflections: Reflection list
        /// The seconds before the hall answers.
        HallLater: float
        /// The level of the hall.
        HallLevel: float
        /// The resonances of the hall.
        Hall: BodyMode list
    }

/// <summary>Resonances so many and so broad that none is heard by itself.</summary>
/// <param name="seed">The seed.</param>
/// <param name="count">How many.</param>
/// <param name="low">The lowest in hertz.</param>
/// <param name="high">The highest in hertz.</param>
/// <param name="lasting">The seconds a resonance takes to fall sixty decibels, from its frequency.</param>
/// <param name="colour">The gain of them all together, from the frequency.</param>
/// <returns>The modes.</returns>
/// <remarks>Broad resonances that overlap add in power: their mean gain is that of one, by its width, by how many lie in a hertz. The peak of each is what makes that mean the gain asked for; 0.49 is the mean square of the sizes drawn in spread.</remarks>
let diffuse seed count low high lasting colour =
    spread seed count low high
        (fun hertz -> hertz * lasting hertz / 2.2)
        (fun hertz -> colour hertz * Math.Sqrt(hertz * Math.Log(high / low) * lasting hertz / (float count * 0.49 * Math.PI / 2.0 * 2.2)))

let woodenBody =
    diffuse 611 420 42.0 6500.0
        (fun hertz -> 0.85 / (1.0 + (hertz / 380.0) ** 1.05))
        (fun hertz -> (1.0 + 0.35 / (1.0 + (hertz / 170.0) ** 3.0)) / Math.Sqrt(1.0 + (hertz / 1200.0) ** 1.6))

/// <summary>Samples that come later.</summary>
/// <param name="seconds">The seconds.</param>
/// <param name="samples">The samples.</param>
/// <returns>The delayed samples, of the same length.</returns>
let later seconds samples =
    let delay = samplesIn seconds
    Array.init (Array.length samples) (fun index -> match index < delay with | true -> 0.0 | false -> Array.get samples (index - delay))

/// <summary>How far the pedal is down.</summary>
/// <param name="pedal">The time it is down.</param>
/// <param name="t">The seconds.</param>
/// <returns>From nothing to one.</returns>
let lifted pedal t = smooth ((t - pedal.Down) / 0.06) * smooth ((pedal.Up - t) / 0.04 + 1.0)

/// <summary>A note as it lasts under the pedal.</summary>
/// <param name="pedals">The times the pedal is down.</param>
/// <param name="struck">The note.</param>
/// <returns>The note, held until the pedal comes up when its key is let go under it.</returns>
let pedalled pedals struck =
    let ending = struck.Onset + struck.Held
    match pedals |> List.tryFind (fun pedal -> ending >= pedal.Down && ending < pedal.Up) with
    | Some pedal -> { struck with Held = pedal.Up - struck.Onset }
    | None -> struck

let freeStrings =
    [ 21.0 .. 100.0 ]
    |> List.collect (fun midi ->
        [ 1.0 .. 6.0 ]
        |> List.map (fun n -> struct (midi, n, n * hertzOf midi * Math.Sqrt(1.0 + pianoWires.Wire midi * n * n)))
        |> List.filter (fun struct (_, _, hertz) -> hertz < 3200.0)
        |> List.map (fun struct (midi, n, hertz) ->
            let lasting = 60.0 / (pianoWires.Fall midi hertz * 0.55)
            mode (hertz * 2.0 ** (1.5 * drawn 83 (int midi * 10 + int n) / 1200.0)) (hertz * min 14.0 lasting / 2.2) (0.085 / n ** 0.6)))

/// <summary>What the free strings add while the pedal is down.</summary>
/// <param name="pedals">The times it is down.</param>
/// <param name="strings">The sound of the notes played.</param>
/// <returns>The added sound.</returns>
/// <remarks>Each time the pedal goes down the strings start from silence, and when it comes up the dampers stop them.</remarks>
let sympathy pedals strings =
    pedals
    |> List.map (fun pedal ->
        strings
        |> Array.mapi (fun index x -> x * lifted pedal (float index / sampleRate))
        |> ring (List.map ringOf freeStrings)
        |> Array.mapi (fun index x -> x * 10.0 ** (-3.0 * max 0.0 (float index / sampleRate - pedal.Up) / 0.35)))
    |> Array.ofList
    |> sumOf (Array.length strings)

/// <summary>A grand piano in its surroundings.</summary>
/// <param name="voice">The strings and the hammers.</param>
/// <param name="surroundings">The surroundings.</param>
/// <param name="pedals">The times the pedal is down.</param>
/// <param name="notes">The notes.</param>
/// <returns>The sound, one channel.</returns>
let grandPiano voice surroundings pedals notes =
    let sounds = notes |> List.map (pedalled pedals) |> Array.ofList |> Array.indexed |> Array.Parallel.map (fun (index, struck) -> struckNote voice index struck)
    let count = samplesIn 3.0 + (sounds |> Array.map (fun sound -> samplesIn sound.At + Array.length sound.Inner) |> Array.max)
    let played = lay count _.Inner sounds
    let top = ring ([ 89.0 .. 108.0 ] |> List.collect (freeString 1 1.0 0.012) |> List.map ringOf) played
    let strings = Array.map3 (fun x y z -> x + y + z) played top (sympathy pedals played)
    let wood = ring (List.map ringOf surroundings.Body) strings
    let instrument = Array.map2 (fun x y -> surroundings.Wire * x + surroundings.Wood * y) strings wood
    let near =
        surroundings.Reflections
        |> List.map (fun reflection -> instrument |> later reflection.Later |> lowPass reflection.Dulled |> Array.map (fun x -> x * reflection.Returned))
        |> Array.ofList
        |> sumOf count
    let hall = instrument |> later surroundings.HallLater |> ring (List.map ringOf surroundings.Hall) |> Array.map (fun x -> x * surroundings.HallLevel)
    Array.map3 (fun x y z -> x + y + z) instrument near hall |> highPass 24.0

/// <summary>A reflection.</summary>
/// <param name="milliseconds">How much later it comes.</param>
/// <param name="returned">Its level.</param>
/// <param name="dulled">The hertz above which it is dulled.</param>
/// <returns>The reflection.</returns>
let thrown milliseconds returned dulled = { Later = milliseconds / 1000.0; Returned = returned; Dulled = dulled }

let intimate =
    { Body = woodenBody
      Wood = 1.0
      Wire = 0.80
      Reflections = [ thrown 3.1 0.16 3800.0; thrown 5.3 -0.13 2900.0; thrown 8.7 0.13 2400.0; thrown 13.9 0.09 1900.0 ]
      HallLater = 0.017
      HallLevel = 0.22
      Hall = diffuse 911 4200 55.0 5000.0 (fun hertz -> 0.9 / (1.0 + (hertz / 2600.0) ** 1.2)) (fun hertz -> 1.0 / Math.Sqrt(1.0 + (hertz / 1500.0) ** 2.0)) }

/// <summary>The resonances near the top fundamentals made fainter.</summary>
/// <param name="modes">The resonances of a body or a room.</param>
/// <returns>The same resonances, those from 980 to 1,200 hertz at six tenths of their gain.</returns>
let fainterTop modes =
    modes
    |> List.map (fun resonance ->
        match resonance.Centre > 980.0 && resonance.Centre < 1200.0 with
        | true -> { resonance with Peak = 0.6 * resonance.Peak }
        | false -> resonance)

let withoutExtraTones = { pianoWires with Stretching = fun _ -> -99.0 }

let calmerAround = { intimate with Body = fainterTop intimate.Body; Hall = fainterTop intimate.Hall }

let reinedWires =
    { withoutExtraTones with
        Straying = Reined(1000.0, 6.0)
        Spread = fun hertz -> 1.0 - 0.18 * held ((hertz - 1000.0) / 4000.0) }

let heavierWires =
    { reinedWires with
        PartialDecibels =
            fun struck n hertz ->
                let strong = held ((struck.Strength - 0.3) / 0.3)
                let weight = match n with | 1.0 -> 1.5 | 2.0 -> 1.0 | _ -> -3.0 * strong * held (Math.Log2(hertz / 400.0) / 2.5)
                reinedWires.PartialDecibels struck n hertz + weight
        Crest = fun struck hertz -> reinedWires.Crest struck hertz - 3.0
        Felt = fun struck -> 1.35 * reinedWires.Felt struck
        Arrival = fun midi -> 1.8 * reinedWires.Arrival midi }

/// <summary>Puts a sound in a place: a few reflections, then a small warm hall.</summary>
/// <param name="depth">The level of the hall against the sound.</param>
/// <param name="samples">The dry sound.</param>
/// <returns>The sound in its place, eight tenths of a second longer.</returns>
let placedIn depth samples =
    let dry = Array.append samples (Array.zeroCreate (samplesIn 0.8))
    let near =
        [ thrown 4.3 0.13 4200.0; thrown 9.1 -0.12 3300.0; thrown 15.7 0.11 2700.0; thrown 23.9 0.08 2200.0 ]
        |> List.map (fun reflection -> dry |> later reflection.Later |> lowPass reflection.Dulled |> Array.map (fun x -> x * reflection.Returned))
        |> Array.ofList
        |> sumOf (Array.length dry)
    let hall = dry |> later 0.021 |> ring (List.map ringOf intimate.Hall)
    Array.map3 (fun x y z -> x + y + depth * z) dry near hall

let private keptRings = intimate.Body |> List.map ringOf

let private halfOctaves = [ 0.0 .. 13.0 ] |> List.map (fun step -> 60.0 * 2.0 ** (step / 2.0))

/// <summary>Resonances made stronger or weaker along a smooth curve.</summary>
/// <param name="decibels">The curve, one value for each half octave from 60 Hz.</param>
/// <param name="rings">The resonances.</param>
/// <returns>The resonances, none moved or sharpened.</returns>
let bentBy decibels rings =
    let bendAt hertz =
        let place = 2.0 * Math.Log2(hertz / 60.0) |> max 0.0 |> min 12.999
        let step = int place
        between (List.item step decibels) (List.item (step + 1) decibels) (place - float step)
    rings |> List.map (fun ring -> { ring with Ring.Level = ring.Level * gainOf (bendAt ring.Hertz) })

/// <summary>The wood under the strings of a note: the kept body, shaded as the calculated soundboard shades that note.</summary>
/// <param name="midi">The note number.</param>
/// <returns>The resonances.</returns>
let woodUnder midi =
    let curve = Shading.curveFor midi
    bentBy (curve @ List.replicate (List.length halfOctaves - List.length curve) 0.0) keptRings

let answeringStrings =
    let belongs resonance =
        [ 21.0 .. 100.0 ]
        |> List.minBy (fun midi -> [ 1.0 .. 6.0 ] |> List.map (fun n -> abs (Math.Log2(resonance.Centre / (n * hertzOf midi * Math.Sqrt(1.0 + pianoWires.Wire midi * n * n))))) |> List.min)
    (freeStrings |> List.map (fun resonance -> belongs resonance, true, resonance))
    @ ([ 89.0 .. 108.0 ] |> List.collect (fun midi -> freeString 1 1.0 0.012 midi |> List.map (fun resonance -> midi, false, resonance)))

/// <summary>A grand piano whose wood is heard note by note, in its close surroundings.</summary>
/// <param name="pedals">The times the pedal is down.</param>
/// <param name="notes">The notes.</param>
/// <returns>The sound, one channel.</returns>
/// <remarks>The strings and hammers of the grand piano. The strings of each note meet their own shading of the body, the knock of the hammer meets the body as it is, and the strings that answer are heard in groups of nine semitones.</remarks>
let shadedGrandPiano pedals notes =
    let silent = { pianoVoice with Vibrator = Hammered { pianoWires with Thud = fun _ -> [] }; Knocks = [] }
    let sounds =
        notes
        |> List.map (pedalled pedals)
        |> Array.ofList
        |> Array.indexed
        |> Array.Parallel.map (fun (index, struck) ->
            let whole = struckNote pianoVoice index struck
            let tone = (struckNote silent index struck).Inner
            {| Midi = struck.Midi; Tone = { whole with Inner = tone }; Knock = { whole with Inner = Array.map2 (-) whole.Inner tone } |})
    let count = samplesIn 3.0 + (sounds |> Array.map (fun sound -> samplesIn sound.Tone.At + Array.length sound.Tone.Inner) |> Array.max)
    let struck =
        sounds
        |> Array.groupBy _.Midi
        |> Array.map (fun (midi, same) ->
            let tone = lay count _.Inner (same |> Array.map _.Tone)
            let knock = lay count _.Inner (same |> Array.map _.Knock)
            let wood = Array.map2 (+) (ring (woodUnder midi) tone) (ring keptRings knock)
            {| Strings = Array.map2 (+) tone knock; Wood = wood |})
    let played = struck |> Array.map _.Strings |> sumOf count
    let answering =
        answeringStrings
        |> List.groupBy (fun (midi, needs, _) -> Math.Floor(midi / 9.0) * 9.0 + 4.0, needs)
        |> Array.ofList
        |> Array.map (fun ((middle, needs), strings) ->
            let rings = strings |> List.map (fun (_, _, resonance) -> ringOf resonance)
            let sound =
                match needs with
                | false -> ring rings played
                | true ->
                    pedals
                    |> List.map (fun pedal ->
                        played
                        |> Array.mapi (fun index x -> x * lifted pedal (float index / sampleRate))
                        |> ring rings
                        |> Array.mapi (fun index x -> x * 10.0 ** (-3.0 * max 0.0 (float index / sampleRate - pedal.Up) / 0.35)))
                    |> Array.ofList
                    |> sumOf count
            {| Strings = sound; Wood = ring (woodUnder (max 21.0 middle)) sound |})
    let every = Array.append struck answering
    let strings = every |> Array.map _.Strings |> sumOf count
    let wood = every |> Array.map _.Wood |> sumOf count
    let instrument = Array.map2 (fun x y -> intimate.Wire * x + intimate.Wood * y) strings wood
    let near =
        intimate.Reflections
        |> List.map (fun reflection -> instrument |> later reflection.Later |> lowPass reflection.Dulled |> Array.map (fun x -> x * reflection.Returned))
        |> Array.ofList
        |> sumOf count
    let hall = instrument |> later intimate.HallLater |> ring (List.map ringOf intimate.Hall) |> Array.map (fun x -> x * intimate.HallLevel)
    Array.map3 (fun x y z -> x + y + z) instrument near hall |> highPass 24.0
