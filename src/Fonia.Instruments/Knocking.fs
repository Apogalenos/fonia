module internal Fonia.Instruments.Knocking

open System
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers

/// <summary>What a stick or a beater does to the hard parts of a drum: a short knock on hoop, wood and tip.</summary>
type HardPart =
    {
        /// The frequencies that answer, in hertz, each with how loud it is.
        Answers: struct (float * float) list
        /// How many radians each turns while its energy falls to a part in e.
        Dull: float
        /// The seconds the hardest stroke touches.
        Touching: float
        /// The speed of the softest stroke in metres a second.
        Softest: float
        /// The speed of the hardest.
        Hardest: float
        /// The power of the speed by which it grows, above one for a hoop that only hard strokes reach.
        Reach: float
    }

/// <summary>The frequencies of a ring that bends in its plane.</summary>
/// <param name="swift">The speed of sound along the ring in metres a second.</param>
/// <param name="thickness">Its thickness in metres.</param>
/// <param name="radius">Its radius in metres.</param>
/// <param name="lowest">The lowest frequency wanted.</param>
/// <param name="highest">The highest frequency wanted.</param>
/// <returns>The frequencies in hertz.</returns>
/// <remarks>Hoppe's formula for the bending of a thin ring.</remarks>
let hoopHertz swift thickness radius lowest highest =
    [ 2.0 .. 60.0 ]
    |> List.map (fun waves ->
        swift * thickness / (sqrt 12.0 * radius * radius) / tau * waves * (waves * waves - 1.0) / sqrt (waves * waves + 1.0))
    |> List.filter (fun hertz -> hertz >= lowest && hertz <= highest)

let private knockSeconds = 0.1

/// <summary>What one knock sounds like.</summary>
/// <param name="part">What is knocked.</param>
/// <param name="strength">The strength from nought to one.</param>
/// <param name="place">Which of the places is struck; each excites the frequencies a little differently.</param>
/// <returns>A tenth of a second of samples.</returns>
/// <remarks>The force is half a turn of a sine whose length shrinks with the fifth root of the speed, as Hertz found for two hard bodies. The frequencies answer it as damped springs, stepped exactly.</remarks>
let knocked part strength place =
    let share = (part.Hardest / part.Softest) ** (strength - 1.0)
    let touching = part.Touching * share ** -0.2

    let push =
        Array.init (samplesIn knockSeconds) (fun index ->
            match float index / sampleRate / touching with
            | through when through < 1.0 -> share ** part.Reach * sin (Math.PI * through)
            | _ -> 0.0)

    part.Answers
    |> List.mapi (fun index struct (hertz, loud) ->
        let loss = exp (-Math.PI * hertz / part.Dull / sampleRate)
        let angle = tau * hertz / sampleRate
        let side = match chance (400 + 7 * index) > 0.5 with | true -> 1.0 | false -> -1.0
        let level = side * loud * (0.7 + 0.6 * chance (900 + 11 * index + 131 * place)) * sin angle * loss
        section (struct (level, 0.0, 0.0)) (struct (-2.0 * loss * cos angle, loss * loss)) push)
    |> List.reduce (Array.map2 (+))
