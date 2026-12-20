namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Early =

    let range = { Lowest = C3; Home = C4; Highest = C6 }

    let deepRange = { Lowest = C2; Home = C2; Highest = C4 }

    let theremin =
        { Second = 0.25
          Third = 0.1
          Vibrato = 6.0<cent>
          VibratoRate = 5.5<Hz>
          From = -200.0<cent>
          Glide = 0.2<s>
          Attack = 0.1<s>
          Release = 0.35<s>
          Level = 0.152 }

    let thereminDeep =
        { Second = 0.5
          Third = 0.2
          Vibrato = 4.0<cent>
          VibratoRate = 3.5<Hz>
          From = -1200.0<cent>
          Glide = 0.9<s>
          Attack = 0.2<s>
          Release = 0.6<s>
          Level = 0.134 }

    let entries =
        [ HeterodynePair.entry Category.Early "theremin" range theremin
          HeterodynePair.entry Category.Early "thereminDeep" deepRange thereminDeep ]
