namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Chip =

    let range = { Lowest = C3; Home = C3; Highest = C5 }

    let bellRange = { Lowest = C5; Home = C5; Highest = C7 }

    let tingRange = { Lowest = C4; Home = C5; Highest = C7 }

    let bell =
        { Ratio = 2.76
          Index = 1.5
          Settled = 0.2
          Sweep = 0.1<s>
          Attack = 0.003<s>
          Decay = 0.5<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.177 }

    let ting =
        { Ratio = 1.0
          Index = 2.0
          Settled = 2.0
          Sweep = 0.02<s>
          Attack = 0.003<s>
          Decay = 0.2<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.26 }

    let kick =
        { Fall = 4800.0<cent>
          Drop = 0.025<s>
          Attack = 0.003<s>
          Decay = 0.12<s>
          Snap = 0.0
          Level = 0.249 }

    let zip =
        { Fall = -1200.0<cent>
          Drop = 0.05<s>
          Overtone = 0.5
          Attack = 0.003<s>
          Decay = 0.18<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.193 }

    let zipRange = { Lowest = C4; Home = C4; Highest = C6 }

    let entries =
        [ SineDrop.entry Category.Chip "kick" range kick
          PitchDrop.entry Category.Chip "zip" zipRange zip
          Fm2.entry Category.Chip "bell" bellRange bell
          Fm2.entry Category.Chip "ting" tingRange ting ]
