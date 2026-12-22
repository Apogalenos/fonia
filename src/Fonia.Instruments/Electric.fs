module internal Fonia.Instruments.Electric

open System
open Fonia.Instruments.Signal
open Fonia.Instruments.Voice
open Fonia.Instruments.Performing
open Fonia.Instruments.Grand

let foldLimit = 4

let foldFilter =
    Array.init 129 (fun index ->
        let place = float (index - 64)
        let sinc = match index with | 64 -> 1.0 | _ -> Math.Sin(Math.PI * place * 0.21) / (Math.PI * place * 0.21)
        0.21 * sinc * (0.42 + 0.5 * Math.Cos(Math.PI * place / 65.0) + 0.08 * Math.Cos(2.0 * Math.PI * place / 65.0)))

/// <summary>Samples at four times the rate.</summary>
/// <param name="samples">The samples.</param>
/// <returns>Four times as many, with nothing added above the old band.</returns>
let raised samples =
    let count = Array.length samples
    Array.Parallel.init (count * foldLimit) (fun index ->
        let first = (index - 64 + foldLimit * 64) / foldLimit + (match (index - 64 + foldLimit * 64) % foldLimit with | 0 -> 0 | _ -> 1) - 64
        let last = (index + 64) / foldLimit
        seq { first .. last }
        |> Seq.sumBy (fun place ->
            match place >= 0 && place < count with
            | true -> 4.0 * Array.get samples place * foldFilter[index - place * foldLimit + 64]
            | false -> 0.0))

/// <summary>Samples brought back from four times the rate.</summary>
/// <param name="samples">The samples.</param>
/// <returns>A quarter as many, with what lay above the band taken out first.</returns>
let lowered samples =
    let count = Array.length samples
    Array.Parallel.init (count / foldLimit) (fun index ->
        let centre = index * foldLimit
        foldFilter
        |> Array.indexed
        |> Array.sumBy (fun (tap, weight) ->
            match centre + tap - 64 with
            | place when place >= 0 && place < count -> weight * Array.get samples place
            | _ -> 0.0))

/// <summary>Raises or lowers a region of the spectrum.</summary>
/// <param name="hertz">The middle of the region.</param>
/// <param name="width">Its quality: the middle over the width.</param>
/// <param name="decibels">How much.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
/// <remarks>The peaking section of the audio equaliser cookbook (Bristow-Johnson), recalled.</remarks>
let toned hertz width decibels samples =
    let size = 10.0 ** (decibels / 40.0)
    let angle = tau * hertz / sampleRate
    let slope = Math.Sin angle / (2.0 * width)
    let norm = 1.0 / (1.0 + slope / size)
    let middle = -2.0 * Math.Cos angle * norm
    section struct ((1.0 + slope * size) * norm, middle, (1.0 - slope * size) * norm) struct (middle, (1.0 - slope / size) * norm) samples

/// <summary>Holds the loud moments down so that what follows them comes forward.</summary>
/// <param name="threshold">The level in decibels, against the loudest moment, above which it works.</param>
/// <param name="ratio">The decibels in for one decibel out.</param>
/// <param name="attack">The seconds it takes to close.</param>
/// <param name="release">The seconds it takes to open.</param>
/// <param name="samples">The samples.</param>
/// <returns>The held samples.</returns>
/// <remarks>It hears a blow a little before it comes, so that the hammer is not left standing in front of its own note.</remarks>
let heldDown threshold ratio attack release samples =
    let closing = Math.Exp(-1.0 / (attack * sampleRate))
    let opening = Math.Exp(-1.0 / (release * sampleRate))
    let power = samples |> Array.map (fun x -> x * x) |> lowPass 30.0 |> Array.map (fun x -> 10.0 * Math.Log10(max 1.0e-10 x))
    let loudest = Array.max power
    let reduction =
        power
        |> Array.scan
            (fun state level ->
                let wanted = max 0.0 (level - loudest - threshold) * (1.0 - 1.0 / ratio)
                let keeps = match wanted > state with | true -> closing | false -> opening
                keeps * state + (1.0 - keeps) * wanted)
            0.0
    let ahead = samplesIn (attack + 0.014)
    samples |> Array.mapi (fun index x -> x * gainOf -reduction[min (Array.length samples) (index + ahead)])

/// <summary>A valve that rounds the peaks.</summary>
/// <param name="drive">How far the loudest peak is pushed into the curve.</param>
/// <param name="accepted">The loudest peak that reached the valve in the accepted phrase.</param>
/// <param name="samples">The samples.</param>
/// <returns>The rounded samples, as loud against the accepted phrase as what reached the valve was.</returns>
/// <remarks>The curve takes every performance at the same depth, so the timbre does not depend on the level; the accepted phrase comes out as it was heard, and anything struck more softly comes out quieter by as much.</remarks>
let warmed drive accepted samples =
    let peak = peakOf samples
    let loudness = peak / accepted
    samples |> Array.map (fun x -> x / peak) |> raised |> Array.map (fun x -> Math.Tanh(drive * x) / drive) |> lowered |> Array.map (fun x -> x * loudness)

let brightWires =
    { withoutExtraTones with
        PartialDecibels =
            fun struck n hertz ->
                let middle = Math.Exp(-(Math.Log2(hertz / 2000.0) ** 2.0) / 1.1)
                let weight = match n with | 1.0 -> 1.5 | 2.0 -> 1.0 | _ -> 0.0
                withoutExtraTones.PartialDecibels struck n hertz + weight + middle * between -2.0 3.0 ((struck.Midi - 36.0) / 24.0)
        Straying = Reined(1000.0, 6.0)
        Felt = fun struck -> 0.75 * withoutExtraTones.Felt struck
        Arrival = fun midi -> between 0.010 0.0035 ((midi - 36.0) / 36.0) }

let brightVoice = { pianoVoice with Vibrator = Hammered brightWires; StruckRange = 18.0; Damping = fun midi -> 0.75 * pianoVoice.Damping midi }

let brightRoom = { calmerAround with Wood = 0.85; Wire = 0.80; HallLevel = 0.09 }

/// <summary>The Bright Acoustic Piano: the grand under a harder hammer, held down and warmed.</summary>
/// <param name="notes">The notes.</param>
/// <returns>The sound.</returns>
let brightAcousticPiano notes =
    grandPiano brightVoice brightRoom [] notes
    |> highPass 48.0
    |> toned 95.0 0.8 -2.5
    |> toned 330.0 0.9 -1.5
    |> toned 2300.0 0.7 2.0
    |> heldDown -18.0 2.6 0.006 0.16
    |> warmed 0.55 0.8967666889240867

let bareGrandWires =
    { withoutExtraTones with
        Straying = Reined(1000.0, 6.0)
        Arrival = fun midi -> 2.0 * withoutExtraTones.Arrival midi
        Crest = fun struck hertz -> withoutExtraTones.Crest struck hertz - 6.0 }

let noRoom = { intimate with Body = []; Wood = 0.0; Wire = 1.0; Reflections = []; Hall = []; HallLevel = 0.0 }

/// <summary>An electric grand: the strings of the grand without a body, through pickups and an amplifier.</summary>
/// <param name="notes">The notes.</param>
/// <returns>The sound.</returns>
let electricGrandPiano notes =
    grandPiano { pianoVoice with Vibrator = Hammered bareGrandWires } noRoom [] notes
    |> highPass 40.0
    |> toned 160.0 0.7 2.5
    |> toned 1100.0 0.8 -1.5
    |> toned 2600.0 0.9 2.0
    |> lowPass 6500.0
    |> heldDown -16.0 1.8 0.010 0.20
    |> warmed 0.45 1.0501878561269518

/// <summary>A struck metal rod beside a resonator, before a magnetic pickup.</summary>
type RodVoice =
    {
        /// How far a rod swings under the hardest blow, against the width of the pickup's field, by note number.
        Swing: float -> float
        /// How far the rod rests from the middle of the field, in the same measure.
        Rest: float
        /// The seconds the rod takes to fall sixty decibels, by note number.
        RodFall: float -> float
        /// The decibels between the softest and the loudest blow.
        RodRange: float
        /// The level in decibels of the rod's second way of bending, against the tone.
        Bend: Stroke -> float
        /// The seconds that second way of bending takes to fall sixty decibels.
        BendFall: float
    }

let warmRod =
    { Swing = fun midi -> between 1.15 0.40 ((midi - 36.0) / 48.0)
      Rest = 0.32
      RodFall = fun midi -> 13.0 * 2.0 ** ((36.0 - midi) / 24.0)
      RodRange = 24.0
      Bend = fun struck -> -34.0 + 8.0 * (struck.Strength - 0.95) - 0.25 * max 0.0 (struck.Midi - 60.0)
      BendFall = 0.09 }

/// <summary>What the pickup makes of a swinging rod.</summary>
/// <param name="rest">How far the rod rests from the middle of the field.</param>
/// <param name="hertz">The frequency of the rod.</param>
/// <param name="swing">The place of the rod.</param>
/// <returns>The voltage, about as large as the swing while the swing is small.</returns>
/// <remarks>The voltage is the rate at which the field through the coil changes, and the field falls with the square of the distance from its middle: a small swing gives a pure tone, a wide one runs off the slope and adds the even and odd partials of the same note, never a foreign tone. It is worked out at four times the rate, so that nothing folds back.</remarks>
let pickedUp rest hertz swing =
    let field y = 1.0 / (1.0 + (y - rest) * (y - rest))
    let slope = 2.0 * rest / ((1.0 + rest * rest) ** 2.0)
    let scale = sampleRate * float foldLimit / (tau * hertz * slope)
    swing |> raised |> Array.map field |> Array.pairwise |> Array.map (fun (before, after) -> scale * (after - before)) |> Array.append [| 0.0 |] |> lowered

/// <summary>One note of an electric piano.</summary>
/// <param name="rod">The voice.</param>
/// <param name="struck">The note.</param>
/// <returns>The sound.</returns>
let rodNote rod struck =
    let hertz = hertzOf struck.Midi
    let fall = rod.RodFall struck.Midi
    let count = samplesIn (struck.Held + 0.5)
    let first = samplesIn 0.003
    let sine tone level = level / (2.0 * Math.Sin(tau * tone / sampleRate))
    let sung tone decay level = { Hertz = tone; Decay = decay; Level = sine tone level }
    let blow = hammerBlow 0.003 count
    let opening = sampleRate * between 0.011 0.004 ((struck.Midi - 36.0) / 48.0) * between 1.5 0.9 struck.Strength
    let loud = gainOf ((struck.Strength - 1.0) * rod.RodRange)
    let spoken rings =
        ring rings blow |> Array.mapi (fun index x -> match index < first + 2 with | true -> 0.0 | false -> x * smooth (float (index - first) / opening))
    let rodSwing = spoken [ sung hertz fall 0.62; sung (hertz * 1.0006) (fall * 0.7) 0.14; sung hertz (fall * 0.16) 0.24 ]
    let tone = rodSwing |> Array.map (fun x -> x * loud * rod.Swing struck.Midi) |> pickedUp rod.Rest hertz |> Array.map (fun x -> x / rod.Swing struck.Midi)
    let bend =
        match 6.27 * hertz < 4200.0 with
        | true -> spoken [ sung (6.27 * hertz) rod.BendFall (loud * gainOf (rod.Bend struck)) ]
        | false -> Array.zeroCreate count
    let strike =
        ring
            [ { Hertz = 110.0; Decay = 0.05; Level = gainOf -33.0 }
              { Hertz = 187.0; Decay = 0.045; Level = gainOf -34.0 }
              { Hertz = 311.0; Decay = 0.035; Level = gainOf -37.0 }
              { Hertz = 523.0; Decay = 0.022; Level = gainOf -41.0 } ]
            (blowOf 0.003 0.005 count)
    let last = float count / sampleRate
    let voiced =
        Array.map3 (fun x y z -> x + y + loud * z) tone bend strike
        |> Array.mapi (fun index x ->
            let t = float index / sampleRate
            x * 10.0 ** (-3.0 * max 0.0 (t - struck.Held) / 0.22) * smooth ((last - t) / 0.05))
    { At = struck.Onset; Inner = voiced; Outer = [||] }

/// <summary>An electric piano: rods, pickups, a gentle tremolo and a small warm amplifier.</summary>
/// <param name="notes">The notes.</param>
/// <returns>The sound.</returns>
let electricPiano1 notes =
    let sounds = notes |> List.map (rodNote warmRod) |> Array.ofList
    let count = samplesIn 1.0 + (sounds |> Array.map (fun sound -> samplesIn sound.At + Array.length sound.Inner) |> Array.max)
    lay count _.Inner sounds
    |> highPass 35.0
    |> toned 220.0 0.7 2.0
    |> toned 1700.0 0.8 -1.5
    |> lowPass 4600.0
    |> heldDown -20.0 2.0 0.012 0.25
    |> warmed 0.40 1.5430506317425752
    |> Array.mapi (fun index x -> x * (1.0 - 0.13 * (0.5 - 0.5 * Math.Cos(tau * 4.7 * float index / sampleRate))))
