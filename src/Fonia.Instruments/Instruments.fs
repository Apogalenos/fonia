namespace Fonia.Instruments

module Instruments =

    let all =
        List.concat
            [ Bass.entries
              Lead.entries
              Pad.entries
              Pluck.entries
              Arp.entries
              Chip.entries
              Ensemble.entries
              Key.entries
              Organ.entries
              Bell.entries
              Machine.entries
              Early.entries
              Transition.entries ]
