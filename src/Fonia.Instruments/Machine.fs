namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Machine =

    let range = { Lowest = C1; Home = C2; Highest = C4 }

    let clickRange = { Lowest = C2; Home = C2; Highest = C4 }

    let gatedRange = { Lowest = D4; Home = D4; Highest = D6 }

    let blipRange = { Lowest = D5; Home = G5; Highest = D7 }

    let sine =
        { Fall = 1200.0<cent>
          Drop = 0.08<s>
          Attack = 0.004<s>
          Decay = 0.65<s>
          Snap = 0.0
          Level = 0.172 }

    let click =
        { Fall = 3600.0<cent>
          Drop = 0.012<s>
          Attack = 0.004<s>
          Decay = 0.3<s>
          Snap = 1.0
          Level = 0.195 }

    let boom =
        { Fall = 3600.0<cent>
          Drop = 0.2<s>
          Attack = 0.005<s>
          Decay = 2.2<s>
          Snap = 0.0
          Level = 0.163 }

    let gated =
        { Fall = 2400.0<cent>
          Drop = 0.025<s>
          Attack = 0.003<s>
          Decay = 0.1<s>
          Snap = 0.0
          Level = 0.27 }

    let blip =
        { Fall = 300.0<cent>
          Drop = 0.015<s>
          Attack = 0.003<s>
          Decay = 0.07<s>
          Snap = 0.0
          Level = 0.322 }

    let sub =
        { Fall = 0.0<cent>
          Drop = 0.6<s>
          Attack = 0.1<s>
          Decay = 4.0<s>
          Snap = 0.0
          Level = 0.162 }

    let zap =
        { Fall = 3600.0<cent>
          Drop = 0.1<s>
          Overtone = 0.0
          Attack = 0.003<s>
          Decay = 0.35<s>
          Sustain = 0.0
          Release = 0.05<s>
          Level = 0.185 }

    let zapRange = { Lowest = C3; Home = C4; Highest = C6 }

    let entries =
        [ SineDrop.entry Category.Machine "sine" range sine
          SineDrop.entry Category.Machine "click" clickRange click
          SineDrop.entry Category.Machine "boom" range boom
          SineDrop.entry Category.Machine "gated" gatedRange gated
          SineDrop.entry Category.Machine "blip" blipRange blip
          PitchDrop.entry Category.Machine "zap" zapRange zap
          SineDrop.entry Category.Machine "sub" range sub ]
