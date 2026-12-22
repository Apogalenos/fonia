module internal Fonia.Instruments.Timbres

open System
open Fonia.Instruments.Signal
open Fonia.Instruments.Voice
open Fonia.Instruments.Performing

/// <summary>The level of a harmonic between the spectra of two registers.</summary>
/// <param name="anchors">The spectra in decibels, each with its note number, from low to high.</param>
/// <param name="midi">The note number.</param>
/// <param name="harmonic">The number of the harmonic.</param>
/// <returns>The decibels.</returns>
let register anchors midi harmonic =
    let levelIn levels =
        match List.tryItem (harmonic - 1) levels with
        | Some level -> level
        | None -> List.last levels - 4.5 * float (harmonic - List.length levels)
    let below = anchors |> List.filter (fun (key, _) -> key <= midi) |> List.tryLast |> Option.defaultValue (List.head anchors)
    let above = anchors |> List.tryFind (fun (key, _) -> key > midi) |> Option.defaultValue (List.last anchors)
    match fst above - fst below with
    | span when span <= 0.0 -> levelIn (snd below)
    | span -> between (levelIn (snd below)) (levelIn (snd above)) ((midi - fst below) / span)

/// <summary>Whether a guitar note is played on a wound string.</summary>
/// <param name="midi">The note number.</param>
/// <returns>True below the open third string.</returns>
let wound midi = midi < 55.0

let guitarStrings =
    { Stiffness = fun midi -> match wound midi with | true -> 3.0e-5 | false -> 6.5e-5 * 2.0 ** ((midi - 64.0) / 12.0)
      Unison = fun midi -> [ 1.6 + 0.5 * drawn 37 (int midi) ]
      Spectrum =
        fun plucked n hertz ->
            let place = 0.19 + 0.02 * drawn 41 (int plucked.Midi)
            let shape = Math.Sqrt(Math.Sin(Math.PI * n * place) ** 2.0 + 0.025)
            let finger = 2800.0 + 4200.0 * plucked.Strength ** 1.4
            shape / n ** 0.72 * (1.0 + (hertz / finger) ** 2.0) ** -0.9
      PromptDecay =
        fun midi hertz ->
            let near centre width = 1.0 / (1.0 + ((hertz - centre) / width) ** 2.0)
            let body = 0.6 * near 98.0 6.0 + 0.9 * near 200.0 10.0 + 0.5 * near 240.0 9.0
            let k = hertz / 1000.0
            match wound midi with
            | true -> 6.9 / (0.7 + 0.8 * k + 0.12 * k * k + body)
            | false -> 6.9 / (0.8 + 1.2 * k + 0.2 * k * k + body)
      AfterRatio = 2.0
      AfterLevel = 0.32
      MostPartials = 70 }

/// <summary>A pluck, stroke or roll of a marimba bar.</summary>
/// <param name="struck">The note.</param>
/// <returns>The modes: ratio, decay and level.</returns>
let marimbaBar struck =
    let wobble place spread = 1.0 + spread * drawn 53 (int struck.Midi * 7 + place)
    let first = 1.7 * 2.0 ** ((60.0 - struck.Midi) / 15.0)
    let hard = 0.35 + 0.65 * struck.Strength
    let high = held ((struck.Midi - 60.0) / 36.0)
    [ 1.0, first, 1.0
      3.98 * wobble 1 0.006 - 0.15 * high, first * 0.2, 0.48 * hard
      9.7 * wobble 2 0.02 - 1.6 * high, first * 0.075, 0.34 * hard
      17.0 * wobble 3 0.03 - 2.5 * high, first * 0.04, 0.18 * hard
      1.72 * wobble 4 0.05, first * 0.06, 0.06
      5.9 * wobble 5 0.05, first * 0.05, 0.07 * hard ]

let fluteRegisters =
    [ 60.0, [ 0.0; 2.0; -3.0; -9.0; -14.0; -21.0; -24.0; -30.0; -35.0; -40.0 ]
      72.0, [ 0.0; -6.0; -13.0; -22.0; -28.0; -35.0; -41.0; -47.0 ]
      84.0, [ 0.0; -14.0; -25.0; -35.0; -45.0; -52.0 ]
      96.0, [ 0.0; -23.0; -37.0; -50.0 ] ]

let fluteVoice =
    { Source =
        Harmonics(
            16,
            (fun midi force harmonic _ -> register fluteRegisters midi harmonic + 15.0 * (force - 0.65) * float (harmonic - 1) ** 0.7),
            (fun harmonic -> -31.0 - 1.4 * float (harmonic - 1)))
      Hisses =
        [ { HissBand = 900.0, 3800.0; HissDecibels = -37.0; BurstDecibels = -25.0; BurstFall = 0.10; Pulsed = 0.25 }
          { HissBand = 4000.0, 9500.0; HissDecibels = -44.0; BurstDecibels = -37.0; BurstFall = 0.07; Pulsed = 0.1 }
          { HissBand = 250.0, 800.0; HissDecibels = -44.0; BurstDecibels = -30.0; BurstFall = 0.06; Pulsed = 0.0 } ]
      Lead = 0.022
      Speak = fun midi -> between 0.075 0.03 ((midi - 60.0) / 30.0)
      Lateness = 0.12
      Scoop = 22.0
      Vibrato = { Rate = 5.1; Cents = 9.0; Swell = 0.16; Wait = 0.28 }
      Drift = 4.0
      Shimmer = 0.09
      Stop = 0.10
      Dip = 0.30
      HeldRange = 17.0
      Arch = 0.06
      Blip = 0.0 }

let clarinetRegisters =
    [ 50.0, [ 0.0; -34.0; -4.0; -29.0; -8.0; -19.0; -12.0; -17.0; -16.0; -20.0; -21.0; -24.0; -25.0; -28.0; -30.0; -33.0 ]
      60.0, [ 0.0; -33.0; -7.0; -27.0; -13.0; -20.0; -18.0; -23.0; -25.0; -29.0; -32.0; -36.0 ]
      68.0, [ 0.0; -25.0; -13.0; -25.0; -21.0; -29.0; -30.0; -36.0 ]
      71.0, [ 0.0; -17.0; -8.0; -17.0; -19.0; -25.0; -29.0; -34.0 ]
      80.0, [ 0.0; -14.0; -14.0; -23.0; -30.0; -36.0 ]
      90.0, [ 0.0; -18.0; -23.0; -34.0; -42.0 ] ]

let clarinetVoice =
    { Source =
        Harmonics(
            40,
            (fun midi force harmonic hertz ->
                register clarinetRegisters midi harmonic
                + (match force > 0.65 with | true -> 8.0 | false -> 19.0) * (force - 0.65) * float (harmonic - 1) ** 0.55
                - 9.0 * max 0.0 (Math.Log2(hertz / 3200.0))),
            (fun harmonic -> -47.0 - 1.0 * float (harmonic - 1)))
      Hisses =
        [ { HissBand = 1200.0, 4200.0; HissDecibels = -52.0; BurstDecibels = -31.0; BurstFall = 0.035; Pulsed = 0.7 }
          { HissBand = 180.0, 700.0; HissDecibels = -55.0; BurstDecibels = -30.0; BurstFall = 0.03; Pulsed = 0.0 } ]
      Lead = 0.008
      Speak = fun midi -> between 0.042 0.022 ((midi - 50.0) / 30.0)
      Lateness = 0.16
      Scoop = 9.0
      Vibrato = { Rate = 4.6; Cents = 1.5; Swell = 0.015; Wait = 0.6 }
      Drift = 3.0
      Shimmer = 0.06
      Stop = 0.09
      Dip = 0.42
      HeldRange = 22.0
      Arch = 0.06
      Blip = 0.0 }

let celloVoice =
    { Source = BowedSaw((fun midi force -> (1100.0 + 5200.0 * force ** 1.5) * 2.0 ** ((midi - 50.0) / 40.0)), 5.0)
      Hisses =
        [ { HissBand = 700.0, 3200.0; HissDecibels = -33.0; BurstDecibels = -20.0; BurstFall = 0.13; Pulsed = 0.65 }
          { HissBand = 3200.0, 8000.0; HissDecibels = -42.0; BurstDecibels = -31.0; BurstFall = 0.09; Pulsed = 0.5 }
          { HissBand = 120.0, 500.0; HissDecibels = -36.0; BurstDecibels = -24.0; BurstFall = 0.10; Pulsed = 0.0 } ]
      Lead = 0.012
      Speak = fun midi -> between 0.13 0.07 ((midi - 36.0) / 36.0)
      Lateness = 0.0
      Scoop = 14.0
      Vibrato = { Rate = 5.4; Cents = 17.0; Swell = 0.0; Wait = 0.22 }
      Drift = 5.0
      Shimmer = 0.0
      Stop = 0.32
      Dip = 0.22
      HeldRange = 17.0
      Arch = 0.06
      Blip = 0.0 }

let nylonVoice =
    { Vibrator = Strings guitarStrings
      Contact = fun plucked -> 0.0003 - 0.00012 * plucked.Strength
      Strike = 0.009
      Coupled = fun _ -> []
      Knocks =
        [ { Moment = AtOnset
            Delay = 0.001
            Band = fun plucked -> match wound plucked.Midi with | true -> 1100.0, 4200.0 | false -> 1800.0, 6000.0
            Rise = 0.006
            Fall = 0.018
            Decibels = fun plucked -> -35.0 + 5.0 * (plucked.Strength - 0.6)
            Path = Straight }
          { Moment = AtOnset
            Delay = 0.0085
            Band = fun _ -> 90.0, 700.0
            Rise = 0.001
            Fall = 0.05
            Decibels = fun _ -> -24.0
            Path = ThroughBody }
          { Moment = AtRelease
            Delay = 0.0
            Band = fun _ -> 150.0, 1400.0
            Rise = 0.006
            Fall = 0.05
            Decibels = fun _ -> -42.0
            Path = ThroughBody } ]
      Damping = fun _ -> 0.16
      StruckRange = 20.0
      Longest = 9.0 }

let marimbaVoice =
    { Vibrator = Bar { BarModes = marimbaBar }
      Contact = fun struck -> 0.0016 * 2.0 ** ((48.0 - struck.Midi) / 26.0) * (1.35 - 0.6 * struck.Strength)
      Strike = 0.003
      Coupled = fun struck -> [ mode (hertzOf struck.Midi * 1.003) 32.0 0.9 ]
      Knocks =
        [ { Moment = AtOnset
            Delay = 0.002
            Band = fun struck -> 180.0, between 700.0 1700.0 ((struck.Midi - 45.0) / 40.0)
            Rise = 0.001
            Fall = 0.035
            Decibels = fun struck -> -24.0 + 0.12 * (struck.Midi - 60.0) + 4.0 * (struck.Strength - 0.6)
            Path = ThroughBody } ]
      Damping = fun midi -> 1.7 * 2.0 ** ((60.0 - midi) / 15.0)
      StruckRange = 22.0
      Longest = 6.0 }

let nylonBody =
    {
        Direct = 0.70
        Body =
          [ mode 98.0 28.0 1.0; mode 200.0 26.0 1.1; mode 240.0 30.0 -0.9 ]
          @ spread 307 70 310.0 6000.0 (fun hertz -> 24.0 + hertz / 60.0) (fun hertz -> 0.85 / (1.0 + (hertz / 4800.0) ** 1.8))
        RestingStrings = [ 40.0; 45.0; 50.0; 55.0; 59.0; 64.0 ] |> List.collect (freeString 8 3.0 0.035)
        OpenStrings = [ 40.0; 45.0; 50.0; 55.0; 59.0; 64.0 ] |> List.collect (freeString 8 3.0 0.035)
        Room = 0.22
    }

let marimbaBody =
    {
        Direct = 1.0
        Body = spread 401 24 190.0 2600.0 (fun _ -> 9.0) (fun _ -> 0.16)
        RestingStrings = []
        OpenStrings = []
        Room = 0.22
    }

let fluteBody =
    {
        Direct = 1.0
        Body = [ mode 1130.0 60.0 0.02; mode 1870.0 70.0 0.02; mode 2740.0 80.0 0.02; mode 3910.0 90.0 0.02; mode 5200.0 100.0 0.02 ]
        RestingStrings = []
        OpenStrings = []
        Room = 0.22
    }

let clarinetBody =
    {
        Direct = 0.9
        Body = [ mode 410.0 3.0 0.15; mode 1250.0 3.5 0.35; mode 1650.0 4.0 0.35; mode 2700.0 5.0 0.2; mode 3900.0 6.0 -0.15; mode 5200.0 7.0 0.1 ]
        RestingStrings = []
        OpenStrings = []
        Room = 0.22
    }

let celloBody =
    {
        Direct = 0.16
        Body =
          [ mode 104.0 18.0 0.9; mode 187.0 18.0 0.72; mode 214.0 22.0 0.65; mode 226.0 26.0 -0.5; mode 295.0 24.0 0.75 ]
          @ spread 503 80 350.0 6000.0 (fun hertz -> 20.0 + hertz / 90.0) (fun hertz ->
              (0.6 + 0.55 * Math.Exp(-(Math.Log(hertz / 1800.0) ** 2.0) / 0.3)) / (1.0 + (hertz / 3600.0) ** 3.0))
        RestingStrings = [ 36.0; 43.0; 50.0; 57.0 ] |> List.collect (freeString 6 2.2 0.04)
        OpenStrings = [ 36.0; 43.0; 50.0; 57.0 ] |> List.collect (freeString 6 2.2 0.04)
        Room = 0.22
    }
