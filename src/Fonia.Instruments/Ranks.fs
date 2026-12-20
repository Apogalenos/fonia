namespace Fonia.Instruments

module Ranks =

    let ceiling = 12000.0

    /// <summary>
    /// The partials of one rank whose fundamental is a frequency in hertz, its harmonics falling by the taper.
    /// </summary>
    /// <param name="frequency">The fundamental frequency in hertz.</param>
    /// <param name="loudness">The amplitude of the first harmonic.</param>
    /// <param name="taper">The factor by which each harmonic is quieter than the one below it.</param>
    /// <param name="harmonics">The number of harmonics, from one up.</param>
    /// <returns>The partials whose frequency is under the ceiling and whose amplitude is not nothing, starting at phase zero.</returns>
    let partials frequency loudness taper harmonics =
        let amplitudes =
            [ for _ in 2..harmonics -> () ]
            |> List.scan (fun amplitude _ -> amplitude * taper) loudness

        List.map2
            (fun harmonic amplitude -> float harmonic * frequency, amplitude)
            [ 1..harmonics ]
            amplitudes
        |> List.filter (fun (frequency, amplitude) -> frequency < ceiling && amplitude <> 0.0)
        |> List.map (fun (frequency, amplitude) ->
            Fonia.Synth.Synth.partial
                (Fonia.Synth.Synth.hertz frequency)
                (Fonia.Patch.Loudness.Constant(Fonia.Patch.Real32.ofNumber (float32 amplitude)))
                0u)

    /// <summary>
    /// The partials of one voiced rank whose fundamental is a frequency in hertz, its harmonics falling by the taper and its even harmonics by the hollowness, the harmonics from the third up opening over a swell time.
    /// </summary>
    /// <param name="frequency">The fundamental frequency in hertz.</param>
    /// <param name="loudness">The amplitude of the first harmonic.</param>
    /// <param name="taper">The factor by which each harmonic is quieter than the one below it.</param>
    /// <param name="hollow">The factor on the even harmonics.</param>
    /// <param name="harmonics">The number of harmonics, from one up.</param>
    /// <param name="opening">The seconds the swell box takes to open the harmonics from the third up; nothing for a box that is open.</param>
    /// <returns>The partials whose frequency is under the ceiling and whose amplitude is not nothing, starting at phase zero.</returns>
    let voiced frequency loudness taper hollow harmonics opening =
        let amplitudes =
            [ for _ in 2..harmonics -> () ]
            |> List.scan (fun amplitude _ -> amplitude * taper) loudness

        let voicedAmplitude harmonic amplitude =
            match harmonic % 2 with
            | 0 -> amplitude * hollow
            | _ -> amplitude

        let loudnessOf harmonic amount =
            match opening, harmonic with
            | 0.0, _ -> Fonia.Patch.Loudness.Constant(Fonia.Patch.Real32.ofNumber (float32 amount))
            | _, harmonic when harmonic >= 3 ->
                Fonia.Patch.Loudness.Moving(Fonia.Synth.Synth.line 0.0 opening 0.0 amount)
            | _ -> Fonia.Patch.Loudness.Constant(Fonia.Patch.Real32.ofNumber (float32 amount))

        List.map2
            (fun harmonic amplitude -> float harmonic * frequency, voicedAmplitude harmonic amplitude, harmonic)
            [ 1..harmonics ]
            amplitudes
        |> List.filter (fun (frequency, amplitude, _) -> frequency < ceiling && amplitude <> 0.0)
        |> List.map (fun (frequency, amplitude, harmonic) ->
            Fonia.Synth.Synth.partial
                (Fonia.Synth.Synth.hertz frequency)
                (loudnessOf harmonic amplitude)
                0u)

    /// <summary>
    /// The patch of one rank whose frequency is taken from the pitch port: the same sines as `voiced` makes, each a sine of a frequency signal.
    /// </summary>
    /// <param name="multiple">The multiple of the written note that is the rank's fundamental.</param>
    /// <param name="added">The hertz added to the rank's fundamental before the harmonics are taken.</param>
    /// <param name="loudness">The amplitude of the first harmonic.</param>
    /// <param name="taper">The factor by which each harmonic is quieter than the one below it.</param>
    /// <param name="hollow">The factor on the even harmonics.</param>
    /// <param name="harmonics">The number of harmonics, from one up.</param>
    /// <param name="opening">The seconds the harmonics from the third up take to open from nothing; nothing for none.</param>
    /// <returns>The sum of the sines, or a constant nothing when every amplitude is nothing. No partial is left out for its frequency: the caller keeps the highest note under the limit of the band.</returns>
    let driven multiple added loudness taper hollow harmonics opening =
        let amplitudes =
            [ for _ in 2..harmonics -> () ]
            |> List.scan (fun amplitude _ -> amplitude * taper) loudness

        let voicedAmplitude harmonic amplitude =
            match harmonic % 2 with
            | 0 -> amplitude * hollow
            | _ -> amplitude

        let sineOf harmonic amplitude =
            let frequency =
                match added with
                | 0.0 -> Pitch.times (float harmonic * multiple)
                | _ -> Pitch.times (float harmonic * multiple) |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant (float harmonic * added))

            let sine = Pitch.sine frequency

            match opening, harmonic with
            | 0.0, _ -> sine |> Fonia.Synth.Synth.gain amplitude
            | _, harmonic when harmonic >= 3 ->
                sine
                |> Fonia.Synth.Synth.envelope
                    [ Fonia.Synth.Synth.straight 0.0 opening 0.0 amplitude
                      Fonia.Synth.Synth.straight opening (opening + 60.0) amplitude amplitude ]
            | _ -> sine |> Fonia.Synth.Synth.gain amplitude

        List.map2 (fun harmonic amplitude -> harmonic, voicedAmplitude harmonic amplitude) [ 1..harmonics ] amplitudes
        |> List.filter (fun (_, amplitude) -> amplitude <> 0.0)
        |> List.map (fun (harmonic, amplitude) -> sineOf harmonic amplitude)
        |> function
            | [] -> Fonia.Synth.Synth.constant 0.0
            | first :: rest -> List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) first rest

    /// <summary>
    /// The patch summing the patches of several ranks driven by the pitch port.
    /// </summary>
    /// <param name="patches">The patches, at least one.</param>
    /// <returns>Their sum.</returns>
    let together patches =
        patches |> List.reduce (fun total next -> total |> Fonia.Synth.Synth.mix next)

    /// <summary>
    /// The patch summing the partials of a rank.
    /// </summary>
    /// <param name="partials">The partials.</param>
    /// <returns>The bank of the partials, or a constant nothing when there are none.</returns>
    let sum partials =
        match partials with
        | [] -> Fonia.Synth.Synth.constant 0.0
        | _ -> Fonia.Synth.Synth.bank partials

    /// <summary>
    /// The patch of seeded noise run through a one-pole low pass at fifteen hundred hertz and scaled by a gain.
    /// </summary>
    /// <param name="seed">The seed of the noise source.</param>
    /// <param name="gain">The factor on the filtered noise.</param>
    /// <returns>The wind patch.</returns>
    let wind seed gain =
        Fonia.Patch.Operators.sequence
            (Fonia.Synth.Synth.noise seed)
            (Fonia.Patch.Patch.onePole (Fonia.Patch.NodeKey.named "wind") 1500.0f)
        |> Fonia.Synth.Synth.gain gain
