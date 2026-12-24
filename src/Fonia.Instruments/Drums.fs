namespace Fonia

open Fonia.Instruments.Voice
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers
open Fonia.Instruments.Drumkit

/// <summary>
/// How evenly a player strikes a drum again and again.
/// </summary>
type internal Hand =
    {
        /// The place the first stroke falls on.
        First: int
        /// How far the strength strays to either side.
        Sway: float
        /// How many decibels the body strays to either side.
        Uneven: float
        /// The first of the numbers from which chance is drawn.
        Seed: int
        /// The first of those for the body.
        BodySeed: int
    }

/// <summary>
/// A drum: a body, and over it what a model of a real one adds.
/// </summary>
type internal LayeredDrum =
    {
        /// The channels of the body at a strength.
        Body: float -> float array array
        /// What the model adds at a strength, at one of the places that can be struck.
        Layer: float -> int -> float array
        /// The decibels of the layer over the body.
        Over: float
        /// The decibels of both together.
        Whole: float
        /// How it is struck.
        Hand: Hand
    }

module Drums =

    /// <summary>
    /// One stroke of a run, never twice quite the same.
    /// </summary>
    /// <param name="drum">The drum.</param>
    /// <param name="index">The place of the stroke in the run; the first is struck exactly as asked.</param>
    /// <param name="strength">The strength asked for.</param>
    /// <returns>The channels.</returns>
    let private struckOnce drum index strength =
        let hand = drum.Hand

        let strays width salt =
            match index with
            | 0 -> 0.0
            | _ -> width * (2.0 * chance salt - 1.0)

        let place =
            match index with
            | 0 -> hand.First
            | _ -> int (97.0 * chance (hand.Seed + 2 * index + 1))

        let force = strength + strays hand.Sway (hand.Seed + 2 * index) |> max 0.02 |> min 1.0
        let uneven = strays hand.Uneven (hand.BodySeed + 3 * index)

        let sounds =
            [| fun () -> drum.Body strength |> Array.map (louder uneven)
               fun () -> [| drum.Layer force place |> louder drum.Over |] |]
            |> Array.Parallel.map (fun made -> made ())

        let layer = Array.head sounds[1]
        sounds[0] |> Array.map (together layer >> louder drum.Whole)

    /// <summary>
    /// A run of strokes on a drum, each over what still rings of those before.
    /// </summary>
    /// <param name="drum">The drum.</param>
    /// <param name="notes">The strokes with their slides, which a drum does not know.</param>
    /// <returns>The channels.</returns>
    let private beaten drum _ _ notes =
        match notes with
        | [] -> [| [||] |]
        | _ ->
            let strokes =
                notes
                |> List.map fst
                |> List.sortBy _.Onset
                |> Array.ofList
                |> Array.Parallel.mapi (fun index stroke -> samplesIn stroke.Onset, struckOnce drum index stroke.Strength)

            let count = strokes |> Array.map (fun (start, channels) -> start + Array.length channels[0]) |> Array.max

            strokes[0]
            |> snd
            |> Array.mapi (fun side _ ->
                let sum = Array.zeroCreate count

                strokes
                |> Array.iter (fun (start, channels) ->
                    channels[side] |> Array.iteri (fun index sample -> Array.set sum (start + index) (sum[start + index] + sample)))

                sum)
            |> belowFullScale

    /// <summary>
    /// A drum as an instrument. It sounds its own note for its own time, whatever is asked for.
    /// </summary>
    /// <param name="title">The name in words.</param>
    /// <param name="touch">The strength of a stroke that states none.</param>
    /// <param name="drum">The drum.</param>
    /// <returns>The instrument.</returns>
    let private instrument title touch drum =
        { Title = title
          Lowest = 24
          Highest = 108
          Home = 60
          HomeSeconds = 0.15
          Touch = touch
          Pedals = []
          Perform = beaten drum }

    /// <summary>
    /// One stroke of a drum of the synthesisers at its own note.
    /// </summary>
    /// <param name="drum">The drum.</param>
    /// <param name="strength">The strength.</param>
    /// <returns>The channels.</returns>
    let private synthetic drum strength =
        drum.Perform true [] [ { Midi = float drum.Home; Onset = 0.0; Held = drum.HomeSeconds; Strength = strength }, ValueNone ]

    /// <summary>
    /// The strength of the snare's body, which is full from the usual stroke on.
    /// </summary>
    /// <param name="strength">The strength of the stroke.</param>
    /// <returns>The strength of the body.</returns>
    let private snareBody strength =
        match strength < 0.45 with
        | true -> strength
        | false -> between 0.45 1.0 ((strength - 0.45) / 0.29)

    let bassDrum =
        instrument
            "Bass Drum"
            0.70
            { Body = bassDrumBody >> Array.singleton
              Layer = bassDrumLayer
              Over = -12.1615
              Whole = -10.8469
              Hand = { First = 53; Sway = 0.05; Uneven = 1.0; Seed = 1000; BodySeed = 8000 } }

    let snare =
        instrument
            "Snare"
            0.74
            { Body = snareBody >> synthetic Synths.snare
              Layer = snareLayer
              Over = -3.2552
              Whole = -18.9351
              Hand = { First = 72; Sway = 0.06; Uneven = 1.2; Seed = 5000; BodySeed = 7000 } }

    let closedHiHat =
        instrument
            "Closed Hi-Hat"
            0.60
            { Body = synthetic Synths.hat
              Layer = hiHatLayer
              Over = 0.0843
              Whole = -17.6997
              Hand = { First = 0; Sway = 0.05; Uneven = 0.0; Seed = 9000; BodySeed = 9000 } }
