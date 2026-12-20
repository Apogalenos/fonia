namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Organ =

    let range = { Lowest = C2; Home = C3; Highest = C6 }

    let drawbar =
        { Sub = 8
          Quint = 8
          Unison = 8
          Octave = 0
          Twelfth = 0
          Fifteenth = 0
          Seventeenth = 0
          Nineteenth = 0
          TwentySecond = 0
          Percussion = 0.0
          PercussionDecay = 0.2<s>
          Attack = 0.008<s>
          Release = 0.08<s>
          Level = 0.089 }

    let gospel = { drawbar with Octave = 8; Twelfth = 3; Fifteenth = 8; Level = 0.068 }

    let jazz =
        { drawbar with
            Sub = 0
            Quint = 0
            Octave = 6
            Nineteenth = 4
            TwentySecond = 4
            Level = 0.11 }

    let blues =
        { drawbar with
            Sub = 0
            Quint = 0
            Twelfth = 8
            Seventeenth = 5
            Level = 0.102 }

    let perc =
        { drawbar with
            Sub = 0
            Quint = 0
            Octave = 4
            Percussion = 0.9
            PercussionDecay = 0.25<s>
            Level = 0.121 }

    let entries =
        [ Drawbar.entry Category.Organ "drawbar" range drawbar
          Drawbar.entry Category.Organ "gospel" range gospel
          Drawbar.entry Category.Organ "jazz" range jazz
          Drawbar.entry Category.Organ "blues" range blues
          Drawbar.entry Category.Organ "perc" range perc ]
