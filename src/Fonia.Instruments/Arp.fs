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

    let sparkle =
        { Partials = 8
          Rolloff = 0.7
          Damping = 0.9
          Attack = 0.003<s>
          Decay = 0.3<s>
          Level = 0.140 }

    let cascade =
        { Partials = 6
          Rolloff = 0.6
          Damping = 0.95
          Attack = 0.004<s>
          Decay = 1.8<s>
          Level = 0.132 }

    let tracer =
        { Fall = 1800.0<cent>
          Drop = 0.08<s>
          Overtone = 0.5
          Attack = 0.004<s>
          Decay = 0.22<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.181 }

    let entries =
        [ AdditivePluck.entry Category.Arp "sparkle" range sparkle
          AdditivePluck.entry Category.Arp "cascade" range cascade
          Fm2.entry Category.Arp "carillon" range carillon
          Fm2.entry Category.Arp "spangle" range spangle
          PitchDrop.entry Category.Arp "tracer" range tracer ]
