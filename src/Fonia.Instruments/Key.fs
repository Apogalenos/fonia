namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Key =

    let range = { Lowest = C2; Home = C3; Highest = C6 }

    let fm =
        { Ratio = 1.0
          Index = 3.0
          Settled = 0.5
          Sweep = 0.6<s>
          Attack = 0.003<s>
          Decay = 1.6<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.155 }

    let fmBell =
        { Ratio = 4.0
          Index = 2.5
          Settled = 0.5
          Sweep = 0.4<s>
          Attack = 0.003<s>
          Decay = 1.4<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.166 }

    let fmFull =
        { Ratio = 2.0
          Index = 2.5
          Settled = 0.8
          Sweep = 0.8<s>
          Attack = 0.003<s>
          Decay = 2.0<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.179 }

    let fmSoft =
        { Ratio = 1.0
          Index = 1.2
          Settled = 0.2
          Sweep = 0.5<s>
          Attack = 0.01<s>
          Decay = 2.2<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.199 }

    let fmBright =
        { Ratio = 3.0
          Index = 4.0
          Settled = 1.0
          Sweep = 0.3<s>
          Attack = 0.003<s>
          Decay = 1.2<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.167 }

    let entries =
        [ Fm2.entry Category.Key "fm" range fm
          Fm2.entry Category.Key "fmBell" range fmBell
          Fm2.entry Category.Key "fmFull" range fmFull
          Fm2.entry Category.Key "fmSoft" range fmSoft
          Fm2.entry Category.Key "fmBright" range fmBright ]
