namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Pluck =

    let range = { Lowest = C3; Home = C4; Highest = C6 }

    let high = { Lowest = C4; Home = C4; Highest = C6 }

    let mid = { Lowest = C3; Home = C4; Highest = C5 }

    let plink =
        { Ratio = 2.0
          Index = 2.0
          Settled = 0.2
          Sweep = 0.1<s>
          Attack = 0.003<s>
          Decay = 0.35<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.158 }

    let plunk =
        { Ratio = 1.0
          Index = 1.5
          Settled = 0.1
          Sweep = 0.2<s>
          Attack = 0.004<s>
          Decay = 0.5<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.227 }

    let thorn =
        { Ratio = 3.0
          Index = 4.0
          Settled = 0.5
          Sweep = 0.15<s>
          Attack = 0.003<s>
          Decay = 0.4<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.181 }

    let spike =
        { Ratio = 2.0
          Index = 8.0
          Settled = 0.5
          Sweep = 0.03<s>
          Attack = 0.003<s>
          Decay = 0.12<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.225 }

    let icicle =
        { Ratio = 5.0
          Index = 2.0
          Settled = 0.3
          Sweep = 0.2<s>
          Attack = 0.003<s>
          Decay = 0.6<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.174 }

    let shard =
        { Ratio = 7.0
          Index = 3.0
          Settled = 1.0
          Sweep = 0.1<s>
          Attack = 0.003<s>
          Decay = 0.25<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.197 }

    let glimmer =
        { Partials = 10
          Rolloff = 0.8
          Damping = 0.85
          Attack = 0.003<s>
          Decay = 0.9<s>
          Level = 0.104 }

    let shine =
        { Partials = 16
          Rolloff = 0.88
          Damping = 0.92
          Attack = 0.003<s>
          Decay = 1.3<s>
          Level = 0.081 }

    let entries =
        [ Fm2.entry Category.Pluck "plink" range plink
          Fm2.entry Category.Pluck "plunk" range plunk
          Fm2.entry Category.Pluck "thorn" range thorn
          Fm2.entry Category.Pluck "spike" high spike
          Fm2.entry Category.Pluck "icicle" high icicle
          Fm2.entry Category.Pluck "shard" mid shard
          AdditivePluck.entry Category.Pluck "glimmer" range glimmer
          AdditivePluck.entry Category.Pluck "shine" range shine ]
