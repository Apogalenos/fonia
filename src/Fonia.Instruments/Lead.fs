namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Lead =

    let range = { Lowest = C3; Home = C4; Highest = C6 }

    let whistle =
        { Ratio = 7.0
          Index = 1.0
          Settled = 1.0
          Sweep = 0.1<s>
          Attack = 0.03<s>
          Decay = 0.1<s>
          Sustain = 0.8
          Release = 0.15<s>
          Level = 0.175 }

    let glass =
        { Ratio = 2.0
          Index = 2.0
          Settled = 0.6
          Sweep = 0.6<s>
          Attack = 0.01<s>
          Decay = 0.5<s>
          Sustain = 0.5
          Release = 0.3<s>
          Level = 0.164 }

    let entries =
        [ Fm2.entry Category.Lead "whistle" range whistle
          Fm2.entry Category.Lead "glass" range glass ]
