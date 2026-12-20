module Fonia.Engine.Tests.ReadmeScore

open Fonia.Primitives
open Fonia.Patch
open Fonia.Synth
open Fonia.Engine

let voice =
    Synth.sineAt (Synth.parameter "pitch" Frequency 220.0)
    |> Synth.envelope
        [ Synth.straight 0.0 (float 480 / 48000.0) 0.0 1.0
          Synth.exponential (float 480 / 48000.0) (float 9600 / 48000.0) 1.0 -6.0
          Synth.straight (float 9600 / 48000.0) (float 10000 / 48000.0) 0.015625 0.0 ]
    |> Synth.ringModulate (Synth.parameter "level" Level 0.8)

let definitions = [ Score.definition 4 1 0.02 voice ]

let melody =
    [ Score.atSecond 0.0 (Score.start 4 1 [ "pitch", 220.0 ])
      Score.at 5500L<sample> (Score.release 1)
      Score.atSecond 0.125 (Score.start 4 2 [ "pitch", 261.63 ])
      Score.at 11500L<sample> (Score.release 2)
      Score.atSecond 0.25 (Score.start 4 3 [ "pitch", 329.63; "level", 0.6 ])
      Score.atSecond 0.25 (Score.ramp 3 "pitch" 392.0 4000L<sample>)
      Score.at 17500L<sample> (Score.release 3)
      Score.atSecond 0.375 (Score.start 4 4 [ "pitch", 440.0 ])
      Score.place (InSeconds 0.375) (Score.rampOver 4 "level" 0.1 (InSeconds 0.25))
      Score.atSecond 0.5 (Score.release 4) ]

let rendered = Score.render 48000 4 0.01 4096 definitions melody 30000

let refused = rendered |> Result.map (snd >> Score.refusals)
