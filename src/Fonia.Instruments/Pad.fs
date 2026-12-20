namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Pad =

    let range = { Lowest = C2; Home = C3; Highest = C6 }

    let glass =
        { Ratio = 2.0
          Index = 1.2
          Settled = 1.2
          Sweep = 0.1<s>
          Attack = 0.6<s>
          Decay = 0.3<s>
          Sustain = 0.85
          Release = 1.0<s>
          Level = 0.131 }

    let plasma =
        { Ratio = 3.0
          Index = 3.0
          Settled = 1.0
          Sweep = 2.5<s>
          Attack = 0.4<s>
          Decay = 0.3<s>
          Sustain = 0.8
          Release = 1.0<s>
          Level = 0.163 }

    let entries =
        [ Fm2.entry Category.Pad "glass" range glass
          Fm2.entry Category.Pad "plasma" range plasma ]
