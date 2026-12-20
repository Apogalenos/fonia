namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Bell =

    let range = { Lowest = C4; Home = C4; Highest = C6 }

    let iceBell =
        { Ratio = 3.5
          Index = 2.0
          Settled = 0.3
          Sweep = 0.6<s>
          Attack = 0.003<s>
          Decay = 3.0<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.162 }

    let arc =
        { Ratio = 1.41
          Index = 3.0
          Settled = 0.8
          Sweep = 1.0<s>
          Attack = 0.003<s>
          Decay = 3.0<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.162 }

    let digitalChime =
        { Ratio = 5.07
          Index = 2.0
          Settled = 1.0
          Sweep = 0.2<s>
          Attack = 0.003<s>
          Decay = 1.5<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.165 }

    let doorChime =
        { Ratio = 6.0
          Index = 1.2
          Settled = 0.2
          Sweep = 0.3<s>
          Attack = 0.003<s>
          Decay = 2.5<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.162 }

    let entries =
        [ Fm2.entry Category.Bell "iceBell" range iceBell
          Fm2.entry Category.Bell "arc" range arc
          Fm2.entry Category.Bell "digitalChime" range digitalChime
          Fm2.entry Category.Bell "doorChime" range doorChime ]
