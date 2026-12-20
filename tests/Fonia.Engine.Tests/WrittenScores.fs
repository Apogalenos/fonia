module Fonia.Engine.Tests.WrittenScores

open Fonia.Engine
open Fonia.Flow
open Fonia.Primitives

/// <summary>
/// A sample from a plain number.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The sample.</returns>
let private samples count = int64 count * 1L<sample>

let chord =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 261.63 ])
      Score.at (samples 0) (Score.start 1 2 [ "pitch", 329.63 ])
      Score.at (samples 1000) (Score.start 1 3 [ "pitch", 392.0; "level", 0.5 ])
      Score.at (samples 5000) (Score.release 1)
      Score.at (samples 5000) (Score.release 2)
      Score.at (samples 6500) (Score.release 3) ]

let ramps =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 220.0 ])
      Score.at (samples 2000) (Score.ramp 1 "pitch" 440.3 (samples 8000))
      Score.at (samples 5003) (Score.ramp 1 "pitch" 330.1 (samples 4000))
      Score.at (samples 7000) (Score.ramp 1 "pitch" 523.25 (samples 3000))
      Score.at (samples 7000) (Score.ramp 1 "level" 0.25 (samples 6000))
      Score.at (samples 14000) (Score.set 1 "level" 0.7)
      Score.at (samples 16000) (Score.set 1 "pitch" 262.0) ]

let steals =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 200.0 ])
      Score.at (samples 1000) (Score.start 1 2 [ "pitch", 250.0 ])
      Score.at (samples 2000) (Score.start 1 3 [ "pitch", 300.0 ])
      Score.at (samples 3000) (Score.release 2)
      Score.at (samples 4000) (Score.start 1 4 [ "pitch", 350.0 ])
      Score.at (samples 6000) (Score.start 1 5 [ "pitch", 400.0 ])
      Score.at (samples 6000) (Score.start 1 6 [ "pitch", 450.0 ])
      Score.at (samples 9000) (Score.start 1 7 [ "pitch", 500.0 ])
      Score.at (samples 9000) (Score.start 1 8 [ "pitch", 550.0 ])
      Score.at (samples 11000) (Score.release 6)
      Score.at (samples 13400) (Score.start 1 9 [ "pitch", 600.0 ])
      Score.at (samples 13500) (Score.start 1 1 [ "pitch", 650.0 ]) ]

let replacing =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 300.0 ])
      Score.at (samples 3000) (Score.start 1 2 [ "pitch", 400.0 ])
      Score.at (samples 6000) (Score.replace 1 2)
      Score.at (samples 6000) (Score.start 1 3 [])
      Score.at (samples 6001) (Score.set 1 "pitch" 310.0)
      Score.at (samples 8000) (Score.release 1)
      Score.at (samples 9000) (Score.start 1 4 [ "pitch", 500.0 ])
      Score.at (samples 9500) (Score.release 2)
      Score.at (samples 10000) (Score.release 3) ]

let late =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 220.0 ])
      Score.at (samples 2500) (Score.start 1 2 [ "pitch", 330.0 ])
      Score.at (samples 3000) (Score.set 1 "pitch" 233.08)
      Score.at (samples 5000) (Score.ramp 2 "level" 0.3 (samples 2000))
      Score.at (samples 7000) (Score.release 1)
      Score.at (samples 8000) (Score.release 2) ]

let refusals =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 300.0 ])
      Score.at (samples 1000) (Score.start 1 2 [ "pitch", 400.0 ])
      Score.at (samples 2000) (Score.set 9 "pitch" 500.0)
      Score.at (samples 2500) (Score.set 1 "detune" 0.5)
      Score.at (samples 3000) (Score.set 1 "pitch" 30000.0)
      Score.at (samples 3200) (Score.set 1 "pitch" -nan)
      Score.at (samples 3300) (Score.ramp 1 "level" infinity (samples 100))
      Score.at (samples 3500) (Score.start 1 1 [])
      Score.at (samples 4000) (Score.start 99 5 [])
      Score.at (samples 4500) (Score.replace 99 2)
      Score.at (samples 5000) (Score.start 1 6 [ "pitch", 300.0; "detune", 1.0 ])
      Score.at (samples 5200) (Score.start 1 7 [ "pitch", 40000.0 ])
      Score.at (samples 6000) (Score.release 2)
      Score.at (samples 6100) (Score.release 2)
      Score.at (samples 6200) (Score.set 2 "pitch" 410.0)
      Score.at (samples 6300) (Score.release 8)
      Score.at (samples 9000) (Score.set 2 "pitch" 410.0)
      Score.at (samples 9500) (Score.start 1 2 [ "pitch", 420.0 ])
      Score.at (samples 10500) (Score.set 3 "pitch" 450.0)
      Score.at (samples 10500) (Score.start 1 3 [ "pitch", 350.0 ])
      Score.at (samples 11000) (Score.start 1 4 [ "pitch", 380.0 ])
      Score.at (samples 11000) (Score.set 4 "pitch" 500.0) ]

let echoRelease =
    [ Score.at (samples 500) (Score.start 3 1 [])
      Score.at (samples 4000) (Score.release 1)
      Score.at (samples 9000) (Score.start 3 2 [ "level", 0.5 ])
      Score.at (samples 12000) (Score.release 2) ]

let placedChord =
    [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.1, 0.0, -1.0) [ "pitch", 261.63 ])
      Score.writtenAt (samples 0) (Score.startPlaced 1 2 (0.5, 0.0, -3.0) [ "pitch", 329.63 ])
      Score.writtenAt (samples 1000) (Score.startPlaced 1 3 (0.9, 0.0, -5.0) [ "pitch", 392.0; "level", 0.5 ])
      Score.at (samples 2000) (Score.start 1 4 [ "pitch", 523.25 ])
      Score.at (samples 5000) (Score.release 1)
      Score.at (samples 5000) (Score.release 2)
      Score.at (samples 6500) (Score.release 3)
      Score.at (samples 7000) (Score.release 4) ]

let placedGlide =
    [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.0, 0.0, -1.0) [ "pitch", 220.0 ])
      Score.at (samples 0) (Score.start 1 2 [ "pitch", 330.0 ])
      Score.writtenAt (samples 2000) (Score.glideTo 1 (1.0, 0.0, -8.0) (OnClock(samples 8000)))
      Score.writtenAt (samples 5003) (Score.glideTo 1 (0.25, 0.0, -2.0) (OnClock(samples 4000)))
      Score.writtenAt (samples 6000) (Score.moveTo 2 (0.5, 0.0, -1.0))
      Score.writtenAt (samples 6500) (Score.startPlaced 1 3 (1.5, 0.0, -1.0) [ "pitch", 440.0 ])
      Score.writtenAt (samples 6600) (Score.startPlaced 1 4 (0.5, 0.0, 1.0) [ "pitch", 440.0 ])
      Score.writtenAt (samples 6700) (Score.glideTo 9 (0.5, 0.0, -1.0) (OnClock(samples 100)))
      Score.writtenAt (samples 7000) (Score.glideTo 1 (0.75, 0.0, -6.0) (OnClock(samples 3000)))
      Score.writtenAt (samples 14000) (Score.moveTo 1 (0.5, 0.0, -3.0))
      Score.writtenAt (samples 15000) (Score.startPlaced 1 5 (0.3, 0.0, -12.0) [ "pitch", 262.0 ])
      Score.writtenAt (samples 15200) (Score.glideTo 5 (0.7, 0.0, -1.0) (OnClock(samples 1000)))
      Score.at (samples 16000) (Score.release 1)
      Score.at (samples 16500) (Score.release 5)
      Score.at (samples 17000) (Score.release 2) ]

let placedSteals =
    [ Score.writtenAt (samples 0) (Score.startPlaced 1 1 (0.2, 0.0, -1.0) [ "pitch", 200.0 ])
      Score.at (samples 1000) (Score.start 1 2 [ "pitch", 250.0 ])
      Score.writtenAt (samples 2000) (Score.startPlaced 1 3 (0.8, 0.0, -3.0) [ "pitch", 300.0 ])
      Score.at (samples 3000) (Score.release 2)
      Score.writtenAt (samples 4000) (Score.startPlaced 1 4 (0.5, 0.0, -2.0) [ "pitch", 350.0 ])
      Score.writtenAt (samples 5000) (Score.glideTo 1 (0.9, 0.0, -5.0) (OnClock(samples 2000)))
      Score.writtenAt (samples 6000) (Score.startPlaced 1 5 (0.0, 0.0, -1.0) [ "pitch", 400.0 ])
      Score.writtenAt (samples 6200) (Score.moveTo 1 (0.0, 0.0, -1.0))
      Score.at (samples 7000) (Score.start 1 6 [ "pitch", 450.0 ])
      Score.at (samples 9000) (Score.release 4)
      Score.at (samples 10000) (Score.release 5)
      Score.at (samples 10500) (Score.release 6) ]

let placedOnechannel =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 300.0 ])
      Score.writtenAt (samples 500) (Score.startPlaced 1 2 (0.5, 0.0, -1.0) [ "pitch", 400.0 ])
      Score.writtenAt (samples 1000) (Score.moveTo 1 (0.5, 0.0, -1.0))
      Score.writtenAt (samples 1500) (Score.glideTo 1 (0.5, 0.0, -1.0) (OnClock(samples 100)))
      Score.at (samples 2000) (Score.release 1) ]

let private tone = { DefinitionKey.Id = DefinitionId 1L; Version = 1 }

let private pitch = Port.hertz tone "pitch"

let private level = Port.dimensionless tone "level"

/// <summary>
/// A vibrato in hertz: a sine of a frequency scaled to an amplitude.
/// </summary>
/// <param name="frequency">The frequency.</param>
/// <param name="amplitude">The amplitude.</param>
/// <returns>The flow.</returns>
let private wobble frequency amplitude = Flow.sine (Units.hertz frequency) |> Flow.scale (Units.hertz amplitude)

/// <summary>
/// A tremolo with no unit: a sine of a frequency scaled to an amplitude.
/// </summary>
/// <param name="frequency">The frequency.</param>
/// <param name="amplitude">The amplitude.</param>
/// <returns>The flow.</returns>
let private shake frequency amplitude = Flow.sine (Units.hertz frequency) |> Flow.scale amplitude

let flowLayers =
    [ Score.at (samples 0) (Score.start 1 1 [ "pitch", 220.0 ])
      Score.at (samples 1000) (Score.sendFlow pitch 1 Base (Flow.fromNow (Units.hertz 440.0) (Units.seconds 0.1) Ease.smooth))
      Score.at (samples 3000) (Score.sendFlow pitch 1 (Modulation(LayerName "vibrato")) (wobble 5.0 6.0))
      Score.at (samples 3500) (Score.sendFlow pitch 1 (Modulation(LayerName "drift")) (wobble 0.5 3.0))
      Score.at (samples 4000) (Score.sendFlow level 1 Base (Flow.fromNow 0.5 (Units.seconds 0.05) Ease.linear))
      Score.at (samples 6000) (Score.sendFlow pitch 1 Base (Flow.fromNow (Units.hertz 330.0) (Units.seconds 0.05) Ease.cubicInOut))
      Score.at (samples 8000) (Score.sendFlow pitch 1 (Modulation(LayerName "vibrato")) (Flow.fromNow (Units.hertz 0.0) (Units.seconds 0.02) Ease.linear))
      Score.at (samples 9000) (Score.sendFlow level 1 (Modulation(LayerName "tremolo")) (shake 7.0 0.1))
      Score.at (samples 10000) (Score.sendFlow pitch 1 AllLayers (Flow.fromNow (Units.hertz 262.0) (Units.seconds 0.01) Ease.linear))
      Score.at (samples 10500) (Score.sendFlow level 1 AllLayers (Flow.fromNow 0.8 (Units.seconds 0.002) Ease.linear))
      Score.at (samples 11000) (Score.sendFlow (Port.seconds tone "pitch") 1 Base (Flow.constant (Units.seconds 1.0)))
      Score.at (samples 11000) (Score.sendFlow (Port.hertz tone "nosuch") 1 Base (Flow.constant (Units.hertz 1.0)))
      Score.at
          (samples 11100)
          (SendFlow(InstanceId 1L, ParameterName "pitch", Base, Flow.expressionIn UnitName.hertz (Flow.constant (Units.hertz 1.0)), InHertz, Unstamped))
      Score.at
          (samples 11200)
          (Score.sendFlow (Port.hertz { tone with Version = 2 } "pitch") 1 Base (Flow.constant (Units.hertz 1.0)))
      Score.at (samples 11300) (Score.sendFlow pitch 9 Base (Flow.constant (Units.hertz 1.0)))
      Score.at (samples 11400) (Score.sendFlow (Port.hertz tone "level") 1 Base (Flow.constant (Units.hertz 1.0)))
      Score.at (samples 12000) (Score.release 1) ]

let private threeLegs =
    let leg start finish ease =
        Flow.between (Units.hertz start) (Units.hertz finish) (Units.seconds 0.0123) ease
        |> Flow.forSeconds (Units.seconds 0.0123)

    Flow.sequence
        [ leg 300.0 400.0 Ease.linear; leg 400.0 300.0 Ease.smooth; leg 300.0 500.0 Ease.linear ]
        (Flow.constant (Units.hertz 250.0))

let flowLegs =
    [ for identity in 1..4 -> Score.at (samples 0) (Score.start 1 identity [ "pitch", 300.0 ])
      for identity in 1..4 -> Score.at (samples 1000) (Score.sendFlow pitch identity Base threeLegs)
      for identity, offset in [ 1, 589; 2, 590; 3, 1180; 4, 1181 ] ->
          Score.at
              (samples (1000 + offset))
              (Score.sendFlow pitch identity Base (Flow.fromNow (Units.hertz 350.0) (Units.seconds 0.01) Ease.linear)) ]

let flowEdges =
    [ Score.at (samples 0) (Score.start 1 1 [ "level", -0.0; "pitch", 220.0 ])
      Score.at (samples 1000) (Score.sendFlow level 1 Base (Flow.fromNow 0.5 (Units.seconds 0.01) Ease.linear))
      Score.at (samples 2000) (Score.ramp 1 "pitch" 440.0 (samples 2000))
      Score.at (samples 3000) (Score.sendFlow pitch 1 Base (Flow.constant (Units.hertz 300.0)))
      Score.at
          (samples 3500)
          (Score.sendFlow pitch 1 Base (Flow.between (Units.hertz 100.0) (Units.hertz 200.0) (Units.seconds 0.01) Ease.linear))
      Score.at (samples 4000) (Score.sendFlow pitch 1 Base (Flow.fromNow (Units.hertz 250.0) (Units.seconds 0.01) Ease.linear))
      Score.at (samples 4500) (Score.set 1 "level" -3.0e38)
      Score.at (samples 5000) (Score.sendFlow level 1 Base (Flow.fromNow 3.0e38 (Units.seconds 0.01) Ease.linear))
      Score.at
          (samples 5500)
          (Score.sendFlow pitch 1 Base (Flow.between (Units.hertz 100.0) (Units.hertz 30000.0) (Units.seconds 0.01) Ease.linear))
      Score.at (samples 6000) (Score.sendFlow level 1 (Modulation(LayerName "wobble")) (Flow.constant 4.0e38))
      Score.at (samples 7000) (Score.release 1) ]

let allByName =
    Map.ofList
        [ "chord", chord
          "ramps", ramps
          "steals", steals
          "replace", replacing
          "late-w1", late
          "late-w2", late
          "late-w3", late
          "refusals", refusals
          "echo-release", echoRelease
          "placed-chord", placedChord
          "placed-glide", placedGlide
          "placed-steals", placedSteals
          "placed-onechannel", placedOnechannel
          "flow-layers", flowLayers
          "flow-legs", flowLegs
          "flow-edges", flowEdges ]
