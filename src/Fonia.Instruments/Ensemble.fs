namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Ensemble =

    let range = { Lowest = C3; Home = C4; Highest = C6 }

    let peal =
        { Ratio = 2.4
          Index = 2.0
          Settled = 0.3
          Sweep = 0.5<s>
          Attack = 0.005<s>
          Decay = 2.5<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.162 }

    let entries =
        [ Fm2.entry Category.Ensemble "peal" range peal ]
