namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Transition =

    let range = { Lowest = C3; Home = C3; Highest = C5 }

    let laser =
        { Fall = 4800.0<cent>
          Drop = 0.25<s>
          Overtone = 0.3
          Attack = 0.005<s>
          Decay = 0.8<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.163 }

    let entries = [ PitchDrop.entry Category.Transition "laser" range laser ]
