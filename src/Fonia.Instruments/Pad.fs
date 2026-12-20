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

    let copper =
        { RatioB = 1.0
          RatioC = 3.0
          RatioD = 2.0
          IndexB = 2.0
          IndexC = 1.0
          IndexD = 0.6
          Swell = 0.1
          Sweep = 0.9<s>
          Attack = 0.5<s>
          Decay = 0.5<s>
          Sustain = 0.8
          Release = 1.0<s>
          Level = 0.173 }

    let polar =
        { Spread = 2.0<Hz>
          Voices = 5
          Side = 0.2
          Upper = 0.0
          Twelfth = 0.0
          Sway = 0.0<Hz>
          SwayDepth = 0.0
          Attack = 0.5<s>
          Release = 1.5<s>
          Level = 0.09 }

    let glacier =
        { Spread = 0.8<Hz>
          Voices = 3
          Side = 0.4
          Upper = 0.7
          Twelfth = 0.0
          Sway = 0.0<Hz>
          SwayDepth = 0.0
          Attack = 0.5<s>
          Release = 2.0<s>
          Level = 0.083 }

    let lull =
        { Spread = 1.5<Hz>
          Voices = 3
          Side = 0.3
          Upper = 0.0
          Twelfth = 0.7
          Sway = 0.25<Hz>
          SwayDepth = 0.6
          Attack = 0.5<s>
          Release = 1.5<s>
          Level = 0.108 }

    let entries =
        [ Fm2.entry Category.Pad "glass" range glass
          Fm2.entry Category.Pad "plasma" range plasma
          Fm4.entry Category.Pad "copper" range copper
          SineChorus.entry Category.Pad "polar" range polar
          SineChorus.entry Category.Pad "glacier" range glacier
          SineChorus.entry Category.Pad "lull" range lull ]
