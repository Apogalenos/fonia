module internal Fonia.Instruments.Performing

open System
open Fonia.Kernels
open Fonia.Instruments.Signal
open Fonia.Instruments.Voice

/// <summary>The ring of a body mode, scaled so that its gain at the centre is its peak.</summary>
/// <param name="mode">The mode.</param>
/// <returns>The ring.</returns>
let ringOf mode =
    let decay = 2.2 * mode.Quality / mode.Centre
    { Hertz = mode.Centre
      Decay = decay
      Level = mode.Peak * 13.8 / (sampleRate * decay) }

/// <summary>Resonances of a plate or a room, spread by a rule.</summary>
/// <param name="seed">The seed.</param>
/// <param name="count">How many.</param>
/// <param name="low">The lowest in hertz.</param>
/// <param name="high">The highest in hertz.</param>
/// <param name="quality">The quality of a mode from its frequency.</param>
/// <param name="peak">The gain of a mode from its frequency.</param>
/// <returns>The modes.</returns>
let spread seed count low high quality peak =
    List.init count (fun index ->
        let centre = low * (high / low) ** ((float index + 0.5 + 0.45 * drawn seed index) / float count)
        let size = 0.35 + 0.65 * abs (drawn (seed + 1) index)
        { Centre = centre
          Quality = quality centre * (1.0 + 0.3 * drawn (seed + 2) index)
          Peak = peak centre * size * float (sign (drawn (seed + 3) index)) })

/// <summary>A blow: a smooth pulse of unit area, then silence.</summary>
/// <param name="start">The seconds before it.</param>
/// <param name="contact">The seconds it lasts.</param>
/// <param name="count">The samples in all.</param>
/// <returns>The pulse.</returns>
let blowOf start contact count =
    let first = samplesIn start
    let width = max 4 (samplesIn contact)
    Array.init count (fun index ->
        match index - first with
        | place when place >= 0 && place < width -> (1.0 - Math.Cos(tau * (float place + 0.5) / float width)) / float width
        | _ -> 0.0)

/// <summary>A hammer's blow that makes every partial start as a sine, from rest.</summary>
/// <param name="start">The seconds before it.</param>
/// <param name="count">The samples in all.</param>
/// <returns>The blow.</returns>
/// <remarks>The bank rings in cosines after a single pulse, all at their height at once, which is a click. Two opposite pulses two samples apart make it ring in sines: cos(w t) less cos(w (t - 2)) is minus twice sin(w) sin(w (t - 1)). The factor twice sin(w) is divided out of each partial's level in hammeredRings, and struckNote leaves out the two samples between the pulses.</remarks>
let hammerBlow start count =
    let first = samplesIn start
    Array.init count (fun index ->
        match index - first with
        | 0 -> 1.0
        | 2 -> -1.0
        | _ -> 0.0)

/// <summary>The resonances of the strings of a piano note.</summary>
/// <param name="wires">The strings.</param>
/// <param name="blow">Which blow it is, so that no two are alike.</param>
/// <param name="note">The note.</param>
/// <returns>The rings, for the blow of hammerBlow.</returns>
/// <remarks>The sign of a partial is that of the wave as it reaches the bridge, sin(n pi p) cos(n pi), so the partials meet as travelling pulses. The stretching of the string adds tones at twice the frequency of a lower partial, a little below the partial beside them (Conklin, recalled).</remarks>
let hammeredRings wires blow note =
    let fundamental = hertzOf note.Midi
    let seed = 9000 + int note.Midi * 41
    let stiffness = wires.Wire note.Midi
    let place = wires.StrikePlace note.Midi * (1.0 + 0.012 * drawn 71 blow)
    let frequencyOf n = n * fundamental * Math.Sqrt((1.0 + stiffness * n * n) / (1.0 + stiffness))
    let sine hertz level = level / (2.0 * Math.Sin(tau * hertz / sampleRate))
    let tuning = wires.Tuning note.Midi
    let combOf partial =
        match partial with
        | 1 -> 1.0
        | _ ->
            let shape = Math.Sin(Math.PI * float partial * place)
            Math.Sqrt((shape * shape + 0.08) / 0.6)
    let share = 1.0 / float (List.length tuning)
    let drawnFor partial =
        match partial with
        | 1 -> 0.0
        | 2 -> 0.4 * wires.Unevenness * drawn seed 2
        | _ -> wires.Unevenness * (drawn seed partial + drawn (seed + 1) partial)
    let rowOf partial = drawnFor partial + 20.0 * Math.Log10(combOf partial)
    let strayOf hertz partial =
        match wires.Straying with
        | Reined(above, decibels) when hertz > above ->
            let neighbours = [ partial - 2; partial - 1; partial + 1; partial + 2 ] |> List.averageBy rowOf
            drawnFor partial - max 0.0 (rowOf partial - neighbours - decibels)
        | _ -> drawnFor partial
    [ 1 .. 160 ]
    |> List.filter (fun partial -> frequencyOf (float partial) < 14000.0)
    |> List.collect (fun partial ->
        let n = float partial
        let hertz = frequencyOf n
        let shape = Math.Sin(Math.PI * n * place)
        let direction = match partial % 2 = 0, shape >= 0.0 with | true, true | false, false -> 1.0 | _ -> -1.0
        let comb = combOf partial
        let taken = match partial with | 1 -> 0.0 | _ -> 1.3 * drawn (4000 + blow) partial
        let chance = strayOf hertz partial
        let lasting = 0.8 * drawn (seed + 2) partial
        let level = direction * comb * gainOf (wires.PartialDecibels note n hertz + chance + taken)
        let decay = 60.0 / (wires.Fall note.Midi hertz * 2.0 ** (match wires.Straying with | Reined(above, _) when hertz > above -> min 0.0 lasting | _ -> lasting))
        let strings =
            tuning
            |> List.mapi (fun index cents ->
                let own = 1.0 + 0.45 * drawn (seed + 3 + index) partial
                let tuned = hertz * 2.0 ** ((cents + 0.25 * drawn (seed + 8 + index) partial) * wires.Spread hertz / 1200.0)
                { Hertz = tuned; Decay = decay * (1.0 + 0.3 * drawn (seed + 12 + index) partial); Level = sine tuned (level * share * own) })
        let slow = { Hertz = hertz; Decay = decay * wires.SlowRatio; Level = sine hertz (level * wires.SlowLevel) }
        let crest =
            match wires.Crest note hertz with
            | added when added > -30.0 -> [ { Hertz = hertz; Decay = wires.CrestFall hertz; Level = sine hertz (level * gainOf added) } ]
            | _ -> []
        let stretched =
            match partial >= 8 && partial % 2 = 0 && wires.Stretching note.Midi > -40.0 with
            | true ->
                let twice = 2.0 * frequencyOf (n / 2.0)
                [ { Hertz = twice; Decay = decay * 0.6; Level = sine twice (gainOf (wires.PartialDecibels note n hertz + wires.Stretching note.Midi)) } ]
            | false -> []
        slow :: strings @ crest @ stretched)

/// <summary>The resonances of a struck or plucked note.</summary>
/// <param name="vibrator">What rings.</param>
/// <param name="note">The note.</param>
/// <returns>The rings.</returns>
/// <remarks>Partials of a stiff string lie at n f sqrt(1 + B n^2). Each has a fast first stage and, for each string, a slow second stage a little out of tune with it, which gives the beating and the two-stage decay of coupled strings (Weinreich 1977, recalled).</remarks>
let ringsOf vibrator note =
    let fundamental = hertzOf note.Midi
    let seed = 1000 + int note.Midi * 17
    match vibrator with
    | Hammered wires -> hammeredRings wires 0 note
    | Bar bar ->
        bar.BarModes note
        |> List.map (fun (ratio, decay, level) -> { Hertz = fundamental * ratio; Decay = decay; Level = level })
    | Strings strings ->
        let stiffness = strings.Stiffness note.Midi
        List.init strings.MostPartials (fun index -> index + 1)
        |> List.collect (fun partial ->
            let n = float partial
            let hertz = n * fundamental * Math.Sqrt((1.0 + stiffness * n * n) / (1.0 + stiffness))
            match hertz < 17000.0 with
            | false -> []
            | true ->
                let level = strings.Spectrum note n hertz * gainOf (2.0 * drawn seed partial)
                let decay = strings.PromptDecay note.Midi hertz * (1.0 + 0.3 * drawn (seed + 1) partial)
                let unison = strings.Unison note.Midi
                { Hertz = hertz; Decay = decay; Level = level }
                :: (unison
                    |> List.mapi (fun place cents ->
                        { Hertz = hertz * 2.0 ** (cents / 1200.0)
                          Decay = decay * strings.AfterRatio * (1.0 + 0.25 * drawn (seed + 5 + place) partial)
                          Level = level * strings.AfterLevel / Math.Sqrt(float (List.length unison)) * (1.0 + 0.5 * drawn (seed + 20 + place) partial) })))

/// <summary>Renders a noise of the gesture.</summary>
/// <param name="note">The note.</param>
/// <param name="seed">The seed.</param>
/// <param name="count">The samples in all.</param>
/// <param name="knock">The noise.</param>
/// <returns>The samples, against a tone whose peak is one.</returns>
let knockOf note seed count knock =
    let moment = match knock.Moment with | AtOnset -> 0.0 | AtRelease -> note.Held
    let first = samplesIn (moment + knock.Delay)
    let length = samplesIn (knock.Rise + knock.Fall)
    let level = gainOf (knock.Decibels note)
    let grain = bandNoise seed (knock.Band note) length
    Array.init count (fun index ->
        match index - first with
        | place when place >= 0 && place < length ->
            let t = float place / sampleRate
            grain[place] * level * smooth (t / knock.Rise) * 10.0 ** (-3.0 * t / knock.Fall) * smooth (float (length - place) / 48.0)
        | _ -> 0.0)

/// <summary>Renders a struck or plucked note.</summary>
/// <param name="voice">The voice.</param>
/// <param name="index">The place of the note in what is played, which seeds its noises.</param>
/// <param name="note">The note.</param>
/// <returns>The two sounds.</returns>
let struckNote voice index note =
    let damping = voice.Damping note.Midi
    let count = samplesIn (min voice.Longest (note.Held + min 3.0 (damping * 1.2) + 0.25))
    let blow =
        match voice.Vibrator with
        | Hammered _ -> hammerBlow voice.Strike count
        | Strings _
        | Bar _ -> blowOf voice.Strike (voice.Contact note) count
    let rings =
        match voice.Vibrator with
        | Hammered wires -> hammeredRings wires index note
        | Strings _
        | Bar _ -> ringsOf voice.Vibrator note
    let opened =
        match voice.Vibrator with
        | Hammered wires ->
            let first = samplesIn voice.Strike + 2
            let arrival = sampleRate * wires.Arrival note.Midi
            fun sample -> match sample < first with | true -> 0.0 | false -> 0.15 + 0.85 * smooth (float (sample - first) / arrival)
        | Strings _
        | Bar _ -> fun _ -> 1.0
    let ringing =
        ring rings blow
        |> Array.mapi (fun sample x -> x * opened sample)
    let coupled =
        match voice.Coupled note with
        | [] -> ringing
        | modes -> Array.map2 (+) ringing (ring (List.map ringOf modes) ringing)
    let peak = max 1.0e-9 (peakOf coupled)
    let last = float count / sampleRate
    let thud =
        match voice.Vibrator with
        | Hammered wires -> ring (wires.Thud note) (blowOf voice.Strike (wires.Felt note) count)
        | Strings _
        | Bar _ -> Array.zeroCreate count
    let tone =
        coupled
        |> Array.mapi (fun sample x ->
            let t = float sample / sampleRate
            x / peak * 10.0 ** (-3.0 * max 0.0 (t - note.Held) / damping) * smooth ((last - t) / 0.05))
    let loud = gainOf ((note.Strength - 1.0) * voice.StruckRange)
    let knocks path =
        voice.Knocks
        |> List.indexed
        |> List.filter (fun (_, knock) -> knock.Path = path)
        |> List.map (fun (place, knock) -> knockOf note (7000 + index * 31 + place) count knock)
        |> Array.ofList
        |> sumOf count
    { At = note.Onset
      Inner = Array.map3 (fun x y z -> loud * (x + y + z)) tone (knocks ThroughBody) thud
      Outer = knocks Straight |> Array.map (fun x -> loud * x) }

/// <summary>A quantity of a gesture that moves from tone to tone.</summary>
/// <param name="pick">The quantity of a tone.</param>
/// <param name="span">The seconds it takes to move into a tone.</param>
/// <param name="starts">The tones, each with the second it starts at.</param>
/// <param name="t">The seconds.</param>
/// <returns>The value.</returns>
let moving pick span starts t =
    let first = starts |> List.head |> snd |> pick
    starts
    |> List.pairwise
    |> List.fold (fun value ((_, before), (start, tone)) ->
        value + (pick tone - pick before) * smooth ((t - start) / span tone + 0.5)) first

/// <summary>What the player does at one moment of a gesture.</summary>
[<Struct>]
type Moving =
    {
        /// The frequency in hertz.
        Sounding: float
        /// The loudness, from nothing to one.
        Force: float
        /// The level of the tone.
        Opening: float
        /// The level of the breath or bow.
        Blowing: float
        /// The vibrato, from minus one to one, already grown.
        Wavering: float
    }

/// <summary>The movement of a gesture.</summary>
/// <param name="voice">The voice.</param>
/// <param name="seed">The seed.</param>
/// <param name="gesture">The gesture.</param>
/// <returns>The movement at a time in seconds from the start of the gesture.</returns>
let movementOf voice seed gesture =
    let starts =
        gesture.Tones
        |> List.scan (fun start tone -> start + tone.Lasts) 0.0
        |> List.take (List.length gesture.Tones)
        |> fun seconds -> List.zip seconds gesture.Tones
    let total = gesture.Tones |> List.sumBy _.Lasts
    let speaking = voice.Speak (List.head gesture.Tones).Pitch
    fun t ->
        let played = t - voice.Lead
        let started = starts |> List.filter (fun (start, _) -> start <= max 0.0 played) |> List.last |> fst
        let grown = smooth ((played - started - voice.Vibrato.Wait) / 0.5)
        let turn = voice.Vibrato.Rate * t + 0.35 * wander (seed + 1) 1.1 t
        let wavering = grown * (1.0 + 0.3 * wander (seed + 2) 1.7 t) * Math.Sin(tau * turn)
        let cents =
            voice.Vibrato.Cents * wavering
            + voice.Drift * wander (seed + 3) 1.3 t
            + 0.35 * voice.Drift * wander (seed + 4) 9.0 t
            - voice.Scoop * Math.Exp(-(max 0.0 played) / 0.045)
        let dips =
            starts
            |> List.skip 1
            |> List.fold (fun level (start, tone) ->
                let place = (played - start) / (0.03 + 0.4 * tone.Slide)
                level * (1.0 - voice.Dip * Math.Exp(-place * place))) 1.0
        let stopped = 10.0 ** (-3.0 * max 0.0 (played - total) / voice.Stop)
        let arch = voice.Arch * Math.Sin(Math.PI * held (played / total)) + voice.Blip * Math.Exp(-(((played - 1.6 * speaking) / 0.032) ** 2.0))
        { Sounding = hertzOf (moving _.Pitch (fun tone -> max 0.012 tone.Slide) starts played + cents / 100.0)
          Force = held (moving _.Loudness (fun _ -> 0.12) starts played + arch) * (0.35 + 0.65 * smooth (played / (speaking * 1.8))) * stopped ** 0.3
          Opening = smooth (played / speaking) * dips * stopped
          Blowing = smooth (t / 0.012) * dips * 10.0 ** (-3.0 * max 0.0 (played - total) / (voice.Stop * 0.7))
          Wavering = wavering }

/// <summary>Reads a curve kept at the control rate.</summary>
/// <param name="curve">The curve.</param>
/// <param name="index">The sample.</param>
/// <returns>The value, on the straight line between two points.</returns>
let read curve index =
    let place = index / controlSpan
    let part = float (index % controlSpan) / float controlSpan
    let low = Array.get curve place
    low + (Array.get curve (place + 1) - low) * part

/// <summary>The note number of a frequency.</summary>
/// <param name="hertz">The frequency.</param>
/// <returns>The note number.</returns>
let midiOf hertz = 69.0 + 12.0 * Math.Log2(hertz / 440.0)

/// <summary>The sum of the harmonics of a blown tone.</summary>
/// <param name="voice">The voice.</param>
/// <param name="seed">The seed.</param>
/// <param name="count">How many harmonics.</param>
/// <param name="decibels">The level of a harmonic from the note number, the force, its number and its frequency.</param>
/// <param name="breathiness">The noise around a harmonic, in decibels against the whole tone.</param>
/// <param name="curve">The movement at the control rate.</param>
/// <param name="phases">The turns of the fundamental at each sample.</param>
/// <returns>The tone, its level near one before the opening.</returns>
/// <remarks>The noise round a harmonic is a random swing of its two quadratures, as wide as the resonance of the air column: the breath heard through the tube.</remarks>
let harmonicTone voice seed count decibels breathiness curve phases =
    let speaking = voice.Speak(midiOf (Array.head curve).Sounding)
    let amplitudes =
        curve
        |> Array.Parallel.mapi (fun tick moment ->
            let t = float (tick * controlSpan) / sampleRate
            let midi = midiOf moment.Sounding
            let levels =
                Array.init count (fun index ->
                    let harmonic = index + 1
                    let hertz = float harmonic * moment.Sounding
                    match hertz < 18000.0 with
                    | false -> 0.0
                    | true -> gainOf (decibels midi moment.Force harmonic hertz) * (1.0 - smooth ((hertz - 14000.0) / 4000.0)))
            let whole = levelOf levels * Math.Sqrt(float count)
            levels
            |> Array.mapi (fun index level ->
                let harmonic = index + 1
                let spoken = smooth ((t - voice.Lead) / (speaking * (1.0 + voice.Lateness * float (min 8 index))))
                let own = 1.0 + voice.Shimmer * wander (seed + 40 + harmonic) 7.0 t
                let swell = 1.0 + voice.Vibrato.Swell * moment.Wavering * (0.6 + 0.25 * float (min 6 index))
                let breath =
                    match float harmonic * moment.Sounding < 15000.0 with
                    | true -> gainOf (breathiness harmonic) * moment.Blowing
                    | false -> 0.0
                let width = 70.0 + 12.0 * float harmonic
                struct (level / whole * spoken * own * max 0.0 swell * moment.Opening + breath * wander (seed + 100 + harmonic) width t,
                        breath * wander (seed + 200 + harmonic) width t)))
    phases
    |> Array.Parallel.mapi (fun index turn ->
        let place = index / controlSpan
        let part = float (index % controlSpan) / float controlSpan
        let low = Array.get amplitudes place
        let high = Array.get amplitudes (place + 1)
        let rec total harmonic sum =
            match harmonic = count with
            | true -> sum
            | false ->
                let struct (lowSine, lowCosine) = low[harmonic]
                let struct (highSine, highCosine) = high[harmonic]
                let angle = tau * (float (harmonic + 1) * turn + 0.5 * drawn 9 harmonic)
                total (harmonic + 1) (sum + (lowSine + (highSine - lowSine) * part) * Math.Sin angle + (lowCosine + (highCosine - lowCosine) * part) * Math.Cos angle)
        total 0 0.0)

/// <summary>A bowed string: the engine's additive saw, its corner rounded by the bow.</summary>
/// <param name="rounding">The hertz above which the corner is rounded, from the note number and the force.</param>
/// <param name="frequencies">The frequency at each sample.</param>
/// <param name="curve">The movement at the control rate.</param>
/// <returns>The tone.</returns>
/// <remarks>The force of a bowed string on the bridge is close to a saw (Helmholtz motion); a harder bow makes a sharper corner (Cremer, recalled).</remarks>
let bowedTone rounding frequencies curve =
    let saw =
        Fonia.Render.AdditiveTables.renderDriven tableBank Fonia.Primitives.AdditiveShape.AdditiveSaw engineRate (Array.map float32 frequencies) (Phase.ofSteps 0u)
        |> Array.map float
    let poles = curve |> Array.map (fun moment -> 1.0 - Math.Exp(-tau * rounding (midiOf moment.Sounding) moment.Force / sampleRate))
    let opening = curve |> Array.map _.Opening
    saw
    |> Array.indexed
    |> Array.mapFold
        (fun struct (first, second) (index, x) ->
            let pole = read poles index
            let once = first + pole * (x - first)
            let twice = second + pole * (once - second)
            twice * read opening index * 1.6, struct (once, twice))
        struct (0.0, 0.0)
    |> fst

/// <summary>Renders one breath or bow stroke.</summary>
/// <param name="voice">The voice.</param>
/// <param name="index">The place of the gesture in what is played, which seeds it.</param>
/// <param name="gesture">The gesture.</param>
/// <returns>The sound, all of it for the body.</returns>
let heldGesture voice index gesture =
    let seed = 50000 + index * 977
    let count = samplesIn (voice.Lead + (gesture.Tones |> List.sumBy _.Lasts) + voice.Stop + 0.1)
    let movement = movementOf voice seed gesture
    let curve = Array.Parallel.init (count / controlSpan + 2) (fun tick -> movement (float (tick * controlSpan) / sampleRate))
    let steady = curve |> Array.map _.Sounding
    let roughness = match voice.Source with | BowedSaw(_, cents) -> cents | Harmonics _ -> 0.0
    let frequencies =
        Array.init count (fun sample -> read steady sample * 2.0 ** (roughness * wander (seed + 6) 60.0 (float sample / sampleRate) / 1200.0))
    let phases =
        frequencies
        |> Array.scan (fun turn hertz -> (turn + hertz / sampleRate) % 1.0) 0.0
        |> Array.take count
    let tone =
        match voice.Source with
        | Harmonics(harmonics, decibels, breathiness) -> harmonicTone voice seed harmonics decibels breathiness curve phases
        | BowedSaw(rounding, _) -> bowedTone rounding frequencies curve
    let forces = curve |> Array.map (fun moment -> gainOf ((moment.Force - 1.0) * voice.HeldRange))
    let blowing = curve |> Array.map _.Blowing
    let hisses =
        voice.Hisses
        |> List.mapi (fun place hiss ->
            let lasting = gainOf hiss.HissDecibels
            let burst = gainOf hiss.BurstDecibels
            bandNoise (seed + 300 + place) hiss.HissBand count
            |> Array.mapi (fun sample x ->
                let t = float sample / sampleRate
                let cycle = 0.5 + 0.5 * Math.Cos(tau * phases[sample])
                let level = lasting * (1.0 + 0.35 * wander (seed + 400 + place) 6.0 t) + burst * 10.0 ** (-3.0 * t / hiss.BurstFall)
                x * level * read blowing sample * (1.0 - hiss.Pulsed + hiss.Pulsed * 1.6 * cycle * cycle)))
        |> Array.ofList
        |> sumOf count
    let sound = tone |> Array.mapi (fun sample x -> (x + hisses[sample]) * read forces sample * smooth (float (count - sample) / 1000.0))
    { At = gesture.Begins
      Inner = sound
      Outer = Array.zeroCreate count }

/// <summary>Lays sounds on one line of time.</summary>
/// <param name="count">The samples of the line.</param>
/// <param name="pick">Which of the two sounds is taken.</param>
/// <param name="sounds">The sounds.</param>
/// <returns>The line.</returns>
let lay count pick sounds =
    let placed = sounds |> Array.map (fun sound -> struct (samplesIn sound.At, pick sound))
    Array.Parallel.init count (fun index ->
        placed
        |> Array.sumBy (fun struct (first, samples) ->
            match index - first with
            | place when place >= 0 && place < Array.length samples -> samples[place]
            | _ -> 0.0))

let roomModes =
    spread 811 2800 90.0 7500.0
        (fun hertz -> hertz * (0.85 / (1.0 + (hertz / 3500.0) ** 1.4)) / 2.2)
        (fun hertz -> 0.5 / (1.0 + (hertz / 2500.0) ** 1.2))
    |> List.map ringOf

/// <summary>A small wooden room round the instrument, at a low level.</summary>
/// <param name="amount">The level of the room against the sound.</param>
/// <param name="samples">The dry sound.</param>
/// <returns>The sound in the room.</returns>
let inRoom amount samples =
    let late = Array.init (Array.length samples) (fun index -> match index < 720 with | true -> 0.0 | false -> samples[index - 720])
    let wet = ring roomModes late
    let ratio = levelOf samples / max 1.0e-9 (levelOf wet)
    Array.map2 (fun dry room -> dry + amount * ratio * room) samples wet

/// <summary>Passes a line through the body and the strings that ring along.</summary>
/// <param name="resonator">The body and strings.</param>
/// <param name="along">The strings that ring along.</param>
/// <param name="inner">The sound for the body.</param>
/// <param name="outer">The sound that goes round it.</param>
/// <returns>The sound of the instrument.</returns>
let embodied resonator along inner outer =
    let through modes samples =
        match modes with
        | [] -> Array.zeroCreate (Array.length samples)
        | _ -> ring (List.map ringOf modes) samples
    let strings = Array.map2 (+) inner (through along inner)
    let body = through resonator.Body strings
    Array.map2 (fun x y -> resonator.Direct * x + y) strings body
    |> Array.map2 (+) outer
    |> highPass 25.0

/// <summary>A note.</summary>
/// <param name="midi">The note number.</param>
/// <param name="onset">The seconds from the start.</param>
/// <param name="lasts">The seconds it is held.</param>
/// <param name="strength">The strength, from nothing to one.</param>
/// <returns>The note.</returns>
let note midi onset lasts strength = { Midi = midi; Onset = onset; Held = lasts; Strength = strength }

/// <summary>A tone joined to the one before.</summary>
/// <param name="pitch">The note number.</param>
/// <param name="lasts">The seconds it lasts.</param>
/// <param name="slide">The seconds the pitch takes to arrive.</param>
/// <param name="loudness">The loudness, from nothing to one.</param>
/// <returns>The tone.</returns>
let tone pitch lasts slide loudness = { Pitch = pitch; Lasts = lasts; Slide = slide; Loudness = loudness }

/// <summary>A fixed resonance.</summary>
/// <param name="centre">The frequency in hertz.</param>
/// <param name="quality">The quality factor.</param>
/// <param name="peak">The gain at the centre.</param>
/// <returns>The mode.</returns>
let mode centre quality peak = { Centre = centre; Quality = quality; Peak = peak }

/// <summary>The partials of a string that is free to ring along.</summary>
/// <param name="partials">How many partials.</param>
/// <param name="decay">The seconds the first one takes to fall sixty decibels.</param>
/// <param name="peak">The gain at the first one.</param>
/// <param name="midi">The note number of the string.</param>
/// <returns>The modes.</returns>
let freeString partials decay peak midi =
    List.init partials (fun index ->
        let n = float (index + 1)
        let hertz = n * hertzOf midi
        mode hertz (hertz * decay / Math.Sqrt n / 2.2) (peak / Math.Sqrt n))

/// <summary>Lays rendered notes on one line and passes it through the body and the strings that ring along.</summary>
/// <param name="resonator">The body and strings.</param>
/// <param name="ending">The seconds kept after the last note.</param>
/// <param name="along">The strings that ring along.</param>
/// <param name="sounds">The rendered notes, at least one.</param>
/// <returns>The line.</returns>
let lineOf resonator ending along sounds =
    let count = sounds |> Array.map (fun sound -> samplesIn sound.At + Array.length sound.Inner) |> Array.max
    let length = count + samplesIn ending
    embodied resonator along (lay length _.Inner sounds) (lay length _.Outer sounds)

/// <summary>Renders notes dry, as they were heard alone, or in their room, as they were heard in a phrase.</summary>
/// <param name="resonator">The body, strings and room.</param>
/// <param name="alone">Whether the notes are a single note heard alone.</param>
/// <param name="play">The rendering of one item from its place in the list.</param>
/// <param name="items">The notes or the gestures.</param>
/// <returns>The samples, not yet brought to their level.</returns>
let performed resonator alone play items =
    match items with
    | [] -> [||]
    | _ ->
        let sounds = items |> Array.ofList |> Array.indexed |> Array.Parallel.map (fun (index, item) -> play index item)
        match alone with
        | true -> lineOf resonator 0.3 resonator.RestingStrings sounds
        | false -> inRoom resonator.Room (lineOf resonator 1.2 resonator.OpenStrings sounds)
