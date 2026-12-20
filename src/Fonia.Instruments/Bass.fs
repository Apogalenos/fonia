namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Bass =

    let range = { Lowest = C1; Home = C2; Highest = C4 }

    let digi =
        { Ratio = 1.0
          Index = 2.5
          Settled = 0.8
          Sweep = 0.15<s>
          Attack = 0.004<s>
          Decay = 0.6<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.216 }

    let growl =
        { Ratio = 2.0
          Index = 6.0
          Settled = 2.0
          Sweep = 0.25<s>
          Attack = 0.004<s>
          Decay = 0.9<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.164 }

    let sampler =
        { Fall = 0.0<cent>
          Drop = 0.12<s>
          Attack = 0.03<s>
          Decay = 1.4<s>
          Snap = 0.0
          Level = 0.168 }

    let entries =
        [ Fm2.entry Category.Bass "digi" range digi
          Fm2.entry Category.Bass "growl" range growl
          SineDrop.entry Category.Bass "sampler" range sampler ]
