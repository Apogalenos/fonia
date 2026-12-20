namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Arp =

    let range = { Lowest = C4; Home = C4; Highest = C6 }

    let carillon =
        { Ratio = 3.5
          Index = 3.0
          Settled = 0.4
          Sweep = 0.3<s>
          Attack = 0.003<s>
          Decay = 1.4<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.165 }

    let spangle =
        { Ratio = 5.19
          Index = 2.0
          Settled = 0.5
          Sweep = 0.2<s>
          Attack = 0.003<s>
          Decay = 1.0<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.168 }

    let entries =
        [ Fm2.entry Category.Arp "carillon" range carillon
          Fm2.entry Category.Arp "spangle" range spangle ]
