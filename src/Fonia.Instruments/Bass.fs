namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Bass =

    let range = { Lowest = C1; Home = C2; Highest = C4 }

    let glideRange = { Lowest = C1; Home = C2; Highest = C3 }

    let sub =
        { Harm2 = 0.0
          Harm3 = 0.0
          Breath = 0.0<Hz>
          BreathDepth = 0.0
          From = 0.0<cent>
          Glide = 0.01<s>
          Attack = 0.01<s>
          Decay = 0.1<s>
          Sustain = 1.0
          Release = 0.15<s>
          Level = 0.158 }

    let driveSub =
        { Harm2 = 0.5
          Harm3 = 0.4
          Breath = 0.0<Hz>
          BreathDepth = 0.0
          From = 0.0<cent>
          Glide = 0.01<s>
          Attack = 0.005<s>
          Decay = 0.1<s>
          Sustain = 1.0
          Release = 0.1<s>
          Level = 0.130 }

    let mist =
        { Harm2 = 0.3
          Harm3 = 0.0
          Breath = 0.0<Hz>
          BreathDepth = 0.0
          From = 0.0<cent>
          Glide = 0.01<s>
          Attack = 0.25<s>
          Decay = 0.3<s>
          Sustain = 0.9
          Release = 0.6<s>
          Level = 0.152 }

    let drone =
        { Harm2 = 0.1
          Harm3 = 0.35
          Breath = 0.25<Hz>
          BreathDepth = 1.0
          From = 0.0<cent>
          Glide = 0.01<s>
          Attack = 0.5<s>
          Decay = 0.5<s>
          Sustain = 1.0
          Release = 1.5<s>
          Level = 0.127 }

    let droneDark =
        { Harm2 = 0.4
          Harm3 = 0.0
          Breath = 0.1<Hz>
          BreathDepth = 1.0
          From = -15.0<cent>
          Glide = 1.5<s>
          Attack = 1.0<s>
          Decay = 0.5<s>
          Sustain = 1.0
          Release = 2.0<s>
          Level = 0.123 }

    let glide =
        { Harm2 = 0.0
          Harm3 = 0.3
          Breath = 0.0<Hz>
          BreathDepth = 0.0
          From = -700.0<cent>
          Glide = 0.3<s>
          Attack = 0.01<s>
          Decay = 0.1<s>
          Sustain = 1.0
          Release = 0.2<s>
          Level = 0.151 }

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
        [ OneOsc.entry Category.Bass "sub" range sub
          OneOsc.entry Category.Bass "driveSub" range driveSub
          OneOsc.entry Category.Bass "mist" range mist
          OneOsc.entry Category.Bass "drone" range drone
          OneOsc.entry Category.Bass "droneDark" range droneDark
          OneOsc.entry Category.Bass "glide" glideRange glide
          Fm2.entry Category.Bass "digi" range digi
          Fm2.entry Category.Bass "growl" range growl
          SineDrop.entry Category.Bass "sampler" range sampler ]
