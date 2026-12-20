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

    let suspire =
        { Spread = 3.0<Hz>
          Voices = 5
          Side = 0.2
          Upper = 0.35
          Twelfth = 0.35
          Sway = 0.2<Hz>
          SwayDepth = 0.9
          Attack = 0.5<s>
          Release = 1.2<s>
          Level = 0.104 }

    let entries =
        [ Fm2.entry Category.Ensemble "peal" range peal
          SineChorus.entry Category.Ensemble "suspire" range suspire ]
