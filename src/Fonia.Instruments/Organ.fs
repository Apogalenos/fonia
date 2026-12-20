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

    let pipeRange = { Lowest = C2; Home = C3; Highest = C6 }

    let mixtureRange = { Lowest = C3; Home = C3; Highest = C6 }

    let pipe =
        { Bourdon = 0.0
          Foundation = 1.0
          Principal = 0.6
          Piccolo = 0.3
          Mixture = 0.0
          Harmonics = 8
          Taper = 0.7
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.01
          Attack = 0.03<s>
          Release = 0.25<s>
          Level = 0.0725 }
    let pipeFlute =
        { Bourdon = 0.4
          Foundation = 1.0
          Principal = 0.0
          Piccolo = 0.35
          Mixture = 0.0
          Harmonics = 3
          Taper = 0.2
          Hollow = 0.05
          Opening = 0.0<s>
          Wind = 0.03
          Attack = 0.06<s>
          Release = 0.25<s>
          Level = 0.137 }
    let pipeReed =
        { Bourdon = 0.0
          Foundation = 1.0
          Principal = 0.8
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 16
          Taper = 0.9
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.01
          Attack = 0.02<s>
          Release = 0.2<s>
          Level = 0.0428 }
    let pipeFull =
        { Bourdon = 0.7
          Foundation = 1.0
          Principal = 0.8
          Piccolo = 0.6
          Mixture = 0.4
          Harmonics = 10
          Taper = 0.8
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.01
          Attack = 0.04<s>
          Release = 0.3<s>
          Level = 0.0358 }
    let pipeBaroque =
        { Bourdon = 0.0
          Foundation = 0.5
          Principal = 0.8
          Piccolo = 0.8
          Mixture = 0.7
          Harmonics = 8
          Taper = 0.75
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.02
          Attack = 0.02<s>
          Release = 0.2<s>
          Level = 0.0436 }
    let pipeRomantic =
        { Bourdon = 0.4
          Foundation = 1.0
          Principal = 0.3
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 14
          Taper = 0.85
          Hollow = 0.7
          Opening = 1.2<s>
          Wind = 0.01
          Attack = 0.15<s>
          Release = 0.5<s>
          Level = 0.0666 }
    let chapel =
        { Bourdon = 0.0
          Foundation = 1.0
          Principal = 0.0
          Piccolo = 0.4
          Mixture = 0.0
          Harmonics = 5
          Taper = 0.55
          Hollow = 0.6
          Opening = 0.0<s>
          Wind = 0.0
          Attack = 0.02<s>
          Release = 0.12<s>
          Level = 0.129 }
    let cathedral =
        { Bourdon = 0.8
          Foundation = 1.0
          Principal = 0.5
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 8
          Taper = 0.6
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.02
          Attack = 0.12<s>
          Release = 1.5<s>
          Level = 0.069 }
    let positif =
        { Bourdon = 0.0
          Foundation = 1.0
          Principal = 0.5
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 7
          Taper = 0.6
          Hollow = 0.25
          Opening = 0.0<s>
          Wind = 0.0
          Attack = 0.02<s>
          Release = 0.2<s>
          Level = 0.1235 }
    let portative =
        { Bourdon = 0.0
          Foundation = 1.0
          Principal = 0.0
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 4
          Taper = 0.5
          Hollow = 0.0
          Opening = 0.0<s>
          Wind = 0.12
          Attack = 0.08<s>
          Release = 0.2<s>
          Level = 0.153 }
    let mixture =
        { Bourdon = 0.0
          Foundation = 0.25
          Principal = 0.6
          Piccolo = 1.0
          Mixture = 1.0
          Harmonics = 6
          Taper = 0.6
          Hollow = 1.0
          Opening = 0.0<s>
          Wind = 0.0
          Attack = 0.02<s>
          Release = 0.3<s>
          Level = 0.0504 }
    let echo =
        { Bourdon = 0.5
          Foundation = 1.0
          Principal = 0.2
          Piccolo = 0.0
          Mixture = 0.0
          Harmonics = 3
          Taper = 0.45
          Hollow = 0.4
          Opening = 0.8<s>
          Wind = 0.01
          Attack = 0.1<s>
          Release = 0.4<s>
          Level = 0.1216 }

    let droneRange = { Lowest = A1; Home = C2; Highest = C4 }

    let droneRank =
        { Beat = 0.7<Hz>
          Below = 0.6
          Fifth = 0.5
          Above = 0.35
          Harmonics = 6
          Taper = 0.55
          Wind = 0.02
          Attack = 0.4<s>
          Release = 0.8<s>
          Level = 0.0727 }

    let entries =
        [ Drawbar.entry Category.Organ "drawbar" range drawbar
          Drawbar.entry Category.Organ "gospel" range gospel
          Drawbar.entry Category.Organ "jazz" range jazz
          Drawbar.entry Category.Organ "blues" range blues
          Drawbar.entry Category.Organ "perc" range perc
          PipeRank.entry Category.Organ "pipe" pipeRange pipe
          PipeRank.entry Category.Organ "pipeFlute" pipeRange pipeFlute
          PipeRank.entry Category.Organ "pipeReed" pipeRange pipeReed
          PipeRank.entry Category.Organ "pipeFull" pipeRange pipeFull
          PipeRank.entry Category.Organ "pipeBaroque" pipeRange pipeBaroque
          PipeRank.entry Category.Organ "pipeRomantic" pipeRange pipeRomantic
          PipeRank.entry Category.Organ "chapel" pipeRange chapel
          PipeRank.entry Category.Organ "cathedral" pipeRange cathedral
          PipeRank.entry Category.Organ "positif" pipeRange positif
          PipeRank.entry Category.Organ "portative" pipeRange portative
          PipeRank.entry Category.Organ "mixture" mixtureRange mixture
          PipeRank.entry Category.Organ "echo" pipeRange echo
          DroneRank.entry Category.Organ "droneRank" droneRange droneRank ]
