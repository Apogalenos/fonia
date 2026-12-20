namespace Fonia.Patch

open Fonia.Primitives

/// <summary>
/// The kinds of memory and work a patch is held to.
/// </summary>
type Resource =
    | Nodes
    | DelayMemory
    | StateCells

/// <summary>
/// The most a patch may ask for (ADR-0001 rule 6).
/// </summary>
type Budgets =
    {
        /// The most nodes in the table.
        MostNodes: int
        /// The most samples of delay, the lengths of all delay lines added.
        MostDelaySamples: int
        /// The most cells of flat state, a cell being one phase.
        MostStateCells: int
    }

module Budgets =

    let defaults =
        { MostNodes = 4096
          MostDelaySamples = 4194304
          MostStateCells = 65536 }

/// <summary>
/// The parameters a render specification may move along a line.
/// </summary>
type MoveTarget =
    | SteadyFrequency
    | GainFactor

/// <summary>
/// A ramp that moves one parameter of one node: the only event of this phase (ADR-0013 rule 5).
/// </summary>
type ParameterMove =
    {
        /// The index of the node in the patch's table.
        OfNode: int
        /// The parameter that moves.
        Target: MoveTarget
        /// The line it follows, from the time in seconds where it starts to the time where it ends.
        Line: Line
    }

/// <summary>
/// Why a move is refused.
/// </summary>
type MoveFault =
    | MoveClock of RampError
    | MoveTime of which: TimePoint * fault: TimeFault
    | MoveParameter of ParameterError
    | MoveNodeNegative of node: int

/// <summary>
/// Why a render specification is refused.
/// </summary>
type RenderSpecificationError =
    | RateRefused of SampleRateError
    | LengthNegative of length: int64
    | BudgetNegative of resource: Resource * limit: int
    | EngineVersionDiffers of found: int * current: int
    | MoveRefused of move: int * fault: MoveFault

/// <summary>
/// Everything a render specification is made of, before it is checked.
/// </summary>
type RenderDraft =
    {
        /// The patch to render.
        Patch: Patch
        /// The sample rate in hertz.
        RateHertz: int
        /// The number of samples to render, the first having the clock 0.
        LengthSamples: int64
        /// The ramps that move parameters.
        Moves: ParameterMove list
        /// The budgets the patch is held to.
        Budgets: Budgets
        /// The engine's version the specification was written for.
        EngineVersion: int
    }

/// <summary>
/// Everything the output depends on: the patch, the sample rate, the length, the ramps that move parameters, the budgets and
/// the engine's version (ADR-0001 rule 11).
/// </summary>
/// <remarks>
/// The seed is not a field: a noise node carries its key in the patch, so the patch holds every seed. The first sample has
/// the clock 0 (reference decision D1) and the rate is the rate of every conversion in the patch (D3). The one maker checks
/// every field and returns every fault.
/// </remarks>
type RenderSpecification =
    private
        {
            /// The patch.
            Patch: Patch
            /// The sample rate.
            Rate: SampleRate
            /// The length in samples.
            Length: int64<sample>
            /// The ramps that move parameters.
            Moves: ParameterMove list
            /// The budgets.
            Budgets: Budgets
        }

module RenderSpecification =

    let engineVersion = 1

    /// <summary>
    /// The roles whose specifications bound a move's two values.
    /// </summary>
    /// <param name="target">The parameter moved.</param>
    /// <returns>The role of the value at the start and the role of the value at the end.</returns>
    let moveRoles target =
        match target with
        | SteadyFrequency -> FrequencyFrom, FrequencyTo
        | GainFactor -> LevelFrom, LevelTo

    /// <summary>
    /// The faults of one move.
    /// </summary>
    /// <param name="rate">The rate, when it was valid; none leaves the values unchecked.</param>
    /// <param name="move">The move.</param>
    /// <returns>The faults of its node number, its clocks and its two values.</returns>
    let private moveFaults rate move =
        let from, until = moveRoles move.Target

        let nodeFault =
            match move.OfNode < 0 with
            | true -> [ MoveNodeNegative move.OfNode ]
            | false -> []

        let clockFault =
            match rate with
            | Some known ->
                Parameter.lineClocks known move.Line
                |> List.map (fun fault ->
                    match fault with
                    | ClockRampRefused found -> MoveClock found
                    | ClockTimeRefused(which, found) -> MoveTime(which, found))
            | None -> []

        let valueFaults =
            match rate with
            | Some known ->
                Parameter.errors known (Parameter.lineReadings Whole from until move.Line)
                |> List.map MoveParameter
            | None -> []

        nodeFault @ clockFault @ valueFaults

    /// <summary>
    /// The one maker of a render specification.
    /// </summary>
    /// <param name="draft">The fields, unchecked.</param>
    /// <returns>The specification, or every fault of every field in the order rate, length, moves, budgets, engine.</returns>
    /// <remarks>
    /// The default budgets (`Budgets.defaults`) are 4096 nodes, 4194304 samples of delay (2^22, about 87 seconds at 48000 hertz in 16 MiB of single-precision numbers) and 65536 cells of state (256 KiB). The engine's version is `RenderSpecification.engineVersion`, 1.
    /// </remarks>
    let create draft =
        let rate =
            SampleRate.create draft.RateHertz |> Result.mapError (fun refused -> [ RateRefused refused ])

        let length =
            match draft.LengthSamples < 0L with
            | true -> Error [ LengthNegative draft.LengthSamples ]
            | false -> Ok(draft.LengthSamples * 1L<sample>)

        let moves =
            let known = rate |> Result.toOption

            match draft.Moves |> List.indexed |> List.collect (fun (index, move) -> moveFaults known move |> List.map (fun fault -> MoveRefused(index, fault))) with
            | [] -> Ok draft.Moves
            | found -> Error found

        let budgets =
            let negatives =
                [ Nodes, draft.Budgets.MostNodes
                  DelayMemory, draft.Budgets.MostDelaySamples
                  StateCells, draft.Budgets.MostStateCells ]
                |> List.filter (fun (_, limit) -> limit < 0)
                |> List.map BudgetNegative

            match negatives with
            | [] -> Ok draft.Budgets
            | found -> Error found

        let engine =
            match draft.EngineVersion = engineVersion with
            | true -> Ok()
            | false -> Error [ EngineVersionDiffers(draft.EngineVersion, engineVersion) ]

        let counted = Validated.map3 (fun known sized moved -> known, sized, moved) rate length moves
        let held = Validated.map2 (fun limits () -> limits) budgets engine

        Validated.map2
            (fun (known, sized, moved) limits ->
                { Patch = draft.Patch
                  Rate = known
                  Length = sized
                  Moves = moved
                  Budgets = limits })
            counted
            held

    /// <summary>
    /// The patch of a specification.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The patch.</returns>
    let patch specification = specification.Patch

    /// <summary>
    /// The sample rate of a specification.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The rate, which every conversion of the patch uses.</returns>
    let rate specification = specification.Rate

    /// <summary>
    /// The length of a specification in samples.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The number of samples; the first has the clock 0.</returns>
    let length specification = specification.Length

    /// <summary>
    /// The ramps of a specification that move parameters.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The moves, in the order they were given.</returns>
    let moves specification = specification.Moves

    /// <summary>
    /// The budgets of a specification.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The limits `compile` holds the patch to.</returns>
    let budgets specification = specification.Budgets
