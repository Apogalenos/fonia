namespace Fonia

open Fonia.Instruments.Voice
open Fonia.Instruments.Circuit
open Fonia.Instruments.Circuits
open Fonia.Instruments.Synthesis

module Synths =

    /// <summary>
    /// The channels of a voice for a list of notes, at the level of the accepted sound.
    /// </summary>
    /// <param name="architecture">The voice.</param>
    /// <param name="wide">Whether it spreads to both sides.</param>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The performance of notes.</returns>
    let private voiced architecture wide level _ _ notes =
        match notes with
        | [] -> [| [||] |]
        | _ ->
            let keys =
                notes
                |> List.map (fun ({ Midi = midi; Onset = onset; Held = held; Strength = strength }, _) ->
                    { Midi = int midi
                      Onset = onset
                      Duration = held
                      Velocity = strength })

            let left, right = mixPhrase architecture keys (phraseLength architecture keys)
            let scaled = scaleChannels level [| left; right |]
            let peak = peakOf scaled

            let final =
                match peak > 0.96 with
                | true -> scaleChannels (0.96 / peak) scaled
                | false -> scaled

            match wide with
            | true -> final
            | false -> [| final[0] |]

    /// <summary>
    /// A synth instrument.
    /// </summary>
    /// <param name="title">The name in words.</param>
    /// <param name="home">The note of a hit, with its seconds and strength.</param>
    /// <param name="perform">The performance of notes.</param>
    /// <returns>The instrument.</returns>
    let private instrument title home perform =
        let struct (number, seconds, force) = home

        { Title = title
          Lowest = 24
          Highest = 108
          Home = number
          HomeSeconds = seconds
          Touch = force
          Pedals = []
          Perform = perform }

    let warmBass =
        instrument "Warm Bass" (struct (33, 0.2, 1.0)) (voiced warmBassCircuit false 0.41606017914982263)

    let tightBass =
        instrument "Tight Bass" (struct (33, 0.2, 1.0)) (voiced tightBassCircuit false 0.4213025987219588)

    let acidBass =
        instrument "Acid Bass" (struct (33, 0.2, 1.0)) (voiced acidBassCircuit false 0.37267820633065746)

    let growlBass =
        instrument "Growl Bass" (struct (33, 0.2, 1.0)) (voiced growlBassCircuit false 0.31166814847349705)

    let woodBass =
        instrument "Wood Bass" (struct (33, 0.4, 1.0)) (voiced woodBassCircuit false 0.6232623720993998)

    let punchBass =
        instrument "Punch Bass" (struct (33, 0.2, 1.0)) (voiced punchBassCircuit false 0.4199472162053835)

    let pluckedBass =
        instrument "Plucked Bass" (struct (33, 0.16, 1.0)) (voiced pluckedBassCircuit false 0.8974805919477967)

    let wideLead =
        instrument "Wide Lead" (struct (69, 0.45, 0.9)) (voiced wideLeadCircuit true 0.7432593701435674)

    let stackedLead =
        instrument "Stacked Lead" (struct (69, 0.45, 0.9)) (voiced stackedLeadCircuit true 0.689935365945866)

    let hollowLead =
        instrument "Hollow Lead" (struct (69, 0.45, 0.9)) (voiced hollowLeadCircuit true 0.44436201685462356)

    let lushPad =
        instrument "Lush Pad" (struct (57, 1.9, 0.8)) (voiced lushPadCircuit true 0.6772533173437899)

    let bloomPad =
        instrument "Bloom Pad" (struct (57, 1.9, 0.8)) (voiced bloomPadCircuit true 0.27200946260422576)

    let ensemblePad =
        instrument "Ensemble Pad" (struct (57, 1.9, 0.8)) (voiced ensemblePadCircuit true 0.5540712097328003)

    let darkPad =
        instrument "Dark Pad" (struct (57, 1.9, 0.8)) (voiced darkPadCircuit true 0.47283702618355944)

    let polyPad =
        instrument "Poly Pad" (struct (57, 1.9, 0.8)) (voiced polyPadCircuit true 0.3961697472776869)

    let brightPluck =
        instrument "Bright Pluck" (struct (57, 0.3, 0.9)) (voiced brightPluckCircuit true 1.5528287899393742)

    let pluckedString =
        instrument "Plucked String" (struct (52, 0.25, 0.9)) (voiced pluckedStringCircuit true 0.9627061912894174)

    let roundPluck =
        instrument "Round Pluck" (struct (57, 0.3, 0.9)) (voiced roundPluckCircuit true 0.9028558121423584)

    let singingPluck =
        instrument "Singing Pluck" (struct (57, 0.3, 0.9)) (voiced singingPluckCircuit true 0.7860783818100917)

    let arpKeys =
        instrument "Arp Keys" (struct (57, 0.55, 0.9)) (voiced arpKeysCircuit true 0.8301772398937414)

    let electricKeys =
        instrument "Electric Keys" (struct (57, 0.55, 0.9)) (voiced electricKeysCircuit true 0.421225898534404)

    let tineKeys =
        instrument "Tine Keys" (struct (57, 0.55, 0.9)) (voiced tineKeysCircuit false 0.40769712066637714)

    let organ =
        instrument "Organ" (struct (57, 0.55, 0.9)) (voiced organCircuit true 0.23018345780030405)

    let air =
        instrument "Air" (struct (60, 4.5, 0.75)) (voiced airCircuit true 0.8059965648486287)

    let snare =
        instrument "Snare" (struct (38, 0.15, 1.0)) (voiced snareCircuit false 0.9009061251545577)

    let hat =
        instrument "Hat" (struct (60, 0.09, 0.8)) (voiced hatCircuit true 2.1910841624631217)

    let riser =
        instrument "Riser" (struct (48, 4.5, 1.0)) (voiced riserCircuit true 0.21321153127297912)

    let all =
        [ warmBass
          tightBass
          acidBass
          growlBass
          woodBass
          punchBass
          pluckedBass
          wideLead
          stackedLead
          hollowLead
          lushPad
          bloomPad
          ensemblePad
          darkPad
          polyPad
          brightPluck
          pluckedString
          roundPluck
          singingPluck
          arpKeys
          electricKeys
          tineKeys
          organ
          air
          snare
          hat
          riser ]
