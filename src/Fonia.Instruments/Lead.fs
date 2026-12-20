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

    let crystal =
        { Bell = 0.5
          BellDecay = 1.5<s>
          Vibrato = 4.0<cent>
          VibratoRate = 5.0<Hz>
          Attack = 0.02<s>
          Release = 0.2<s>
          Level = 0.137 }

    let slideRange = { Lowest = C5; Home = C5; Highest = C7 }

    let brassy =
        { RatioB = 1.0
          RatioC = 1.0
          RatioD = 2.0
          IndexB = 3.0
          IndexC = 1.0
          IndexD = 0.5
          Swell = 0.2
          Sweep = 0.08<s>
          Attack = 0.015<s>
          Decay = 0.2<s>
          Sustain = 0.8
          Release = 0.15<s>
          Level = 0.197 }

    let drop =
        { Fall = 1200.0<cent>
          Drop = 0.06<s>
          Overtone = 0.25
          Attack = 0.01<s>
          Decay = 0.15<s>
          Sustain = 0.8
          Release = 0.2<s>
          Level = 0.165 }

    let slide =
        { Harm2 = 0.7
          Harm3 = 0.7
          Breath = 0.0<Hz>
          BreathDepth = 0.0
          From = -500.0<cent>
          Glide = 0.12<s>
          Attack = 0.01<s>
          Decay = 0.2<s>
          Sustain = 0.8
          Release = 0.2<s>
          Level = 0.119 }

    let entries =
        [ Fm2.entry Category.Lead "whistle" range whistle
          Fm4.entry Category.Lead "brassy" range brassy
          Fm2.entry Category.Lead "glass" range glass
          CrystalAdd.entry Category.Lead "crystal" range crystal
          PitchDrop.entry Category.Lead "drop" range drop
          OneOsc.entry Category.Lead "slide" slideRange slide ]
