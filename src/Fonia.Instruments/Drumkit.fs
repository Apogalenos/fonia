module internal Fonia.Instruments.Drumkit

open Fonia.Instruments.Membrane
open Fonia.Instruments.StruckDrum
open Fonia.Instruments.Cymbals
open Fonia.Instruments.Knocking
open Fonia.Instruments.SmallRoom
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers

let deaf = { Struck = 0.0; Other = 0.0; Hollow = 0.0 }

let bassDrumPlan =
    { Batter =
        { Skin = { polyester 0.25e-3 0.28 62.0 with Loss = 3.0; LossByWave = 0.1 }
          Highest = 5000.0
          Modes = Every
          Radiating = 3.0
          Places = [ struct (0.030, 0.3); struct (0.036, 0.1); struct (0.026, 0.5) ]
          Contact = 0.009
          Tilt = 0.7
          Near = struct (0.05, 0.12, 1.0) }
      Carry =
        { Skin = { polyester 0.19e-3 0.28 70.0 with Loss = 3.0; LossByWave = 0.1 }
          Highest = 1500.0
          Modes = NoDiameters
          Radiating = 3.0
          Places = []
          Contact = 0.0
          Tilt = 0.5
          Near = struct (0.1, 0.1, 0.5) }
      Depth = 0.41
      Hole = 0.06
      HoleLoss = 20.0
      Stuffing = 2.0e-4
      Beater =
        { Weight = 0.09
          Stiffness = 2.0e9
          Exponent = 2.5
          Yielding = 0.1
          Slowest = 1.3
          Fastest = 6.0 }
      Wires = ValueNone
      Over = { Struck = 1.0; Other = -0.6; Hollow = -0.4 }
      Under = deaf
      Ringing = 0.65 }

let snarePlan =
    { Batter =
        { Skin = { polyester 0.25e-3 0.178 200.0 with LossByWave = 0.035 }
          Highest = 9000.0
          Modes = Every
          Radiating = 0.3
          Places = [ struct (0.018, 0.3); struct (0.026, 0.5); struct (0.012, 0.1); struct (0.034, 0.2) ]
          Contact = 0.004
          Tilt = 0.7
          Near = struct (0.05, 0.06, 0.35) }
      Carry =
        { Skin = { polyester 0.076e-3 0.178 300.0 with Loss = 2.0; LossByWave = 0.0006 }
          Highest = 9000.0
          Modes = EvenDiameters
          Radiating = 1.0
          Places = []
          Contact = 0.0
          Tilt = 0.7
          Near = struct (0.05, 0.06, 0.35) }
      Depth = 0.14
      Hole = 0.0
      HoleLoss = 0.0
      Stuffing = 2.0e-5
      Beater =
        { Weight = 0.018
          Stiffness = 9.0e7
          Exponent = 2.54
          Yielding = 0.02
          Slowest = 1.2
          Fastest = 10.0 }
      Wires =
        ValueSome
            { Strands = 10
              Apart = 0.0028
              Length = 0.30
              Linear = 0.0009
              Lowest = 150.0
              Unlike = 0.85
              Overtones = 8
              Touches = 8
              Hardness = 3.0e4
              Hardest = 1.5e5
              Rubbing = 0.006
              WireLoss = 0.5 }
      Over = { Struck = 1.0; Other = 0.0; Hollow = 0.0 }
      Under = { Struck = 0.0; Other = -1.0; Hollow = 0.0 }
      Ringing = 0.45 }

/// <summary>A cymbal of the hi-hat.</summary>
/// <param name="thickness">Its thickness in metres.</param>
/// <returns>The plate.</returns>
let private bronze thickness =
    { Rim = 0.1778
      Thickness = thickness
      Heaviness = 8860.0
      Young = 110.0e9
      Poisson = 0.33
      Bowl = 1.6 }

let hiHatPlan =
    { Upper = bronze 0.9e-3
      Lower = bronze 1.15e-3
      Highest = 19000.0
      Losing = 3.0
      Airing = 9.0
      Around = 32
      Touch = 3.0e5
      Rubbing = 3.0
      Uneven = 3.0e-4
      Pressed = 6.0e-4
      Clasp = 22.0
      Stick =
        { Weight = 0.003
          Stiffness = 1.0e11
          Exponent = 2.5
          Yielding = 0.05
          Slowest = 1.6
          Fastest = 9.0 }
      Spots = [ struct (0.88, 0.2); struct (0.84, 0.35); struct (0.92, 0.1); struct (0.86, 0.0) ]
      Aside = 1.0
      Below = 0.6
      Lasting = 0.25 }

let hoopAndTip =
    { Answers = hoopHertz 5050.0 0.0023 0.178 700.0 15000.0 |> List.map (fun hertz -> struct (hertz, 1.5 + (hertz / 3000.0) ** 1.5))
      Dull = 9.0
      Touching = 0.00009
      Softest = 1.0
      Hardest = 8.0
      Reach = 1.35 }

let beaterAndFilm =
    { Answers = [ 900.0; 1400.0; 2100.0; 2700.0; 3300.0; 4100.0; 5200.0 ] |> List.map (fun hertz -> struct (hertz, 1.0))
      Dull = 11.0
      Touching = 0.0003
      Softest = 1.3
      Hardest = 6.0
      Reach = 1.1 }

let private smallRoom =
    { Sides = struct (5.3, 4.1, 2.75)
      Source = struct (2.0, 1.45, 0.65)
      Listener = struct (3.3, 2.7, 1.35)
      Return = 0.80
      Longest = 0.40
      Close = 0.7 }

let private readyBassDrum = lazy make bassDrumPlan

let private readySnare = lazy make snarePlan

let private readyHiHat = lazy hatOf hiHatPlan

let private walls = lazy answer smallRoom

let private letGo = 0.05

/// <summary>Samples made louder.</summary>
/// <param name="decibels">The decibels, below nought for softer.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples.</returns>
let louder decibels samples =
    let gain = gainOf decibels
    samples |> Array.map ((*) gain)

/// <summary>Samples whose end is let go gently.</summary>
/// <param name="samples">The samples.</param>
/// <returns>The samples, the last of them silent.</returns>
let eased samples =
    let count = Array.length samples
    samples |> Array.mapi (fun index sample -> sample * smooth (float (count - 1 - index) / (letGo * sampleRate)))

/// <summary>Two runs of samples together, the shorter one followed by silence.</summary>
/// <param name="one">The first.</param>
/// <param name="other">The second.</param>
/// <returns>The sum, as long as the longer one.</returns>
let together one other =
    let at samples index = match index < Array.length samples with | true -> samples[index] | false -> 0.0
    Array.init (max (Array.length one) (Array.length other)) (fun index -> at one index + at other index)

/// <summary>The channels of a sound held below full scale.</summary>
/// <param name="channels">The channels.</param>
/// <returns>The channels, made softer together only when one of them would be too loud.</returns>
let belowFullScale channels =
    let peak = channels |> Array.map peakOf |> Array.max

    match peak > 0.96 with
    | true -> channels |> Array.map (Array.map ((*) (0.96 / peak)))
    | false -> channels

/// <summary>Samples with the small room round them.</summary>
/// <param name="decibels">The level of the room.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples and what the walls send back.</returns>
let private roomed decibels samples =
    returned walls.Value samples |> louder decibels |> together samples

/// <summary>What the model of a bass drum adds to a stroke.</summary>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples.</returns>
let bassDrumLayer strength place =
    let head = (strike readyBassDrum.Value strength place).Above |> eased |> withoutLows 120.0 |> louder -40.2
    let knock = knocked beaterAndFilm strength place |> louder -13.7
    together head knock |> lifted 900.0 8.0 0.8 |> roomed -6.0

/// <summary>What the model of a snare drum adds to a stroke.</summary>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples.</returns>
let snareLayer strength place =
    let take = strike readySnare.Value strength place
    let head = take.Above |> eased |> withoutLows 300.0 |> louder -32.5
    let wires = take.Beneath |> eased |> withoutLows 500.0 |> louder -33.1
    let knock = knocked hoopAndTip strength place |> louder -11.5
    head |> together wires |> together knock |> roomed -2.0

/// <summary>What the model of a closed hi-hat adds to a stroke.</summary>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck.</param>
/// <returns>The samples.</returns>
let hiHatLayer strength place =
    strikeHat readyHiHat.Value strength place |> withoutLows 1200.0 |> brightened 4000.0 10.0 |> eased

/// <summary>The pitch of the round body of a bass drum: it falls from 160 to 49 hertz in ninety milliseconds and then sinks to 45.</summary>
/// <param name="seconds">The seconds after the stroke.</param>
/// <returns>The hertz.</returns>
let private sinking seconds =
    match seconds < 0.09 with
    | true -> 160.0 * 2.0 ** (-1.7 * seconds / 0.09)
    | false -> between 48.0 45.0 ((seconds - 0.09) / 0.21)

let private bodyRise = 0.002

let private bodyFall = 0.28

/// <summary>The round body of a bass drum: one falling sine.</summary>
/// <param name="strength">The strength from nought to one; seven tenths give a peak of one.</param>
/// <returns>The samples.</returns>
/// <remarks>It grows with the speed of the beater, as the head does.</remarks>
let bassDrumBody strength =
    let count = samplesIn (bodyRise + bodyFall)
    let turns = Array.init count (fun index -> sinking (float index / sampleRate) / sampleRate) |> Array.scan (+) 0.0
    let level = speedOf bassDrumPlan.Beater strength / speedOf bassDrumPlan.Beater 0.7

    Array.init count (fun index ->
        let seconds = float index / sampleRate
        level * min (seconds / bodyRise) (1.0 - (seconds - bodyRise) / bodyFall) * sin (tau * turns[index]))
