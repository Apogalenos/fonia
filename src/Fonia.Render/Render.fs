namespace Fonia.Render

open System
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Why a render is refused.
/// </summary>
type RenderFault =
    | PlanRefused of faults: CompileError list
    | StateRefused of fault: StateFault
    | WorkspaceRefused of fault: WorkspaceFault
    | StepRefused of fault: StepFault
    | OuterBlockLengthBelowOne of blockLength: int
    | LengthBeyondMemory of length: int64

/// <summary>
/// What a render gives: the samples of each output and the state after the last sample.
/// </summary>
[<NoEquality; NoComparison>]
type Rendering =
    private
        {
            /// The samples of each output, as long as the specification's length.
            Outputs: float32[] list
            /// The state after the last sample.
            Final: State
        }

module Rendering =

    /// <summary>
    /// The number of outputs.
    /// </summary>
    /// <param name="rendering">The rendering.</param>
    /// <returns>The count, one or two.</returns>
    let outputCount rendering = List.length rendering.Outputs

    /// <summary>
    /// The samples of one output.
    /// </summary>
    /// <param name="index">The output, from zero.</param>
    /// <param name="rendering">The rendering.</param>
    /// <returns>The samples, or none when the plan has no such output.</returns>
    let output index rendering =
        List.tryItem index rendering.Outputs |> Option.map ReadOnlyMemory

    /// <summary>
    /// The state after the last sample.
    /// </summary>
    /// <param name="rendering">The rendering.</param>
    /// <returns>The state, whose clock is the specification's length.</returns>
    let finalState rendering = rendering.Final

module Render =

    [<Literal>]
    let standardBlockLength = 4096

    /// <summary>
    /// The part of an output's samples that one outer block fills.
    /// </summary>
    /// <param name="samples">The samples of one output, or none for a second output the plan does not have.</param>
    /// <param name="position">The index of the block's first sample.</param>
    /// <param name="count">The samples in the block.</param>
    /// <returns>The window onto the samples, empty when there are none.</returns>
    let private window samples position count =
        match Array.length samples with
        | 0 -> Span<float32>()
        | _ -> Span<float32>(samples, position, count)

    /// <summary>
    /// Steps the outer blocks one after another, the state of each from the one before.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace, made for the plan, kept by this render alone.</param>
    /// <param name="ports">The blocks lent for the parameter ports: every sample the default of its port.</param>
    /// <param name="blockLength">The length of an outer block.</param>
    /// <param name="length">The number of samples to render.</param>
    /// <param name="first">The samples of the first output, as many as the length.</param>
    /// <param name="second">The samples of the second output, as many as the length, or none.</param>
    /// <param name="position">The index of the next sample to render.</param>
    /// <param name="state">The state before it.</param>
    /// <returns>The state after the last sample, or the first fault.</returns>
    [<TailCall>]
    let rec private fold plan workspace ports blockLength length first second position state =
        match position >= length with
        | true -> Ok state
        | false ->
            let count = min blockLength (length - position)

            match Stepping.runWith plan workspace ports state (window first position count) (window second position count) with
            | Error fault -> Error(StepRefused fault)
            | Ok next -> fold plan workspace ports blockLength length first second (position + count) next

    /// <summary>
    /// Renders a compiled plan: the first state, a workspace of its own, the blocks folded in turn.
    /// </summary>
    /// <param name="blockLength">The length of an outer block, at least one.</param>
    /// <param name="plan">The plan.</param>
    /// <returns>The samples and the final state, or the fault.</returns>
    let private ofPlan blockLength plan =
        let length = Plan.length plan

        match length > int64 Int32.MaxValue * 1L<sample> with
        | true -> Error(LengthBeyondMemory(int64 length))
        | false ->
            State.initial plan
            |> Result.mapError StateRefused
            |> Result.bind (fun state ->
                Workspace.make plan
                |> Result.mapError WorkspaceRefused
                |> Result.bind (fun workspace ->
                    let samples = int length
                    let first = Array.zeroCreate samples

                    let second =
                        match List.length (Plan.outputs plan) with
                        | 1 -> Array.empty
                        | _ -> Array.zeroCreate samples

                    fold plan workspace (PortBlocks.defaults blockLength plan) blockLength samples first second 0 state
                    |> Result.map (fun final ->
                        { Outputs =
                            match Array.length second with
                            | 0 -> [ first ]
                            | _ -> [ first; second ]
                          Final = final })))

    /// <summary>
    /// Renders a specification in outer blocks of a stated length.
    /// </summary>
    /// <param name="blockLength">The length of the outer blocks, at least one.</param>
    /// <param name="specification">The specification.</param>
    /// <returns>The samples and the final state, or the fault.</returns>
    /// <remarks>
    /// Pure for its caller: the same specification gives the same bits whatever the outer block length (ADR-0001 rule 12,
    /// ADR-0013 rule 4), because the step cuts every block into inner blocks of at most the plan's cap. The workspace is made
    /// here and not shared, and the arrays of samples are written only through the step's block applications before they
    /// leave as read-only memory.
    /// </remarks>
    let inBlocks blockLength specification =
        match blockLength < 1 with
        | true -> Error(OuterBlockLengthBelowOne blockLength)
        | false ->
            Compile.compile specification
            |> Result.mapError PlanRefused
            |> Result.bind (ofPlan blockLength)

    /// <summary>
    /// Renders a specification.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <returns>The samples and the final state, or the fault.</returns>
    let run specification = inBlocks standardBlockLength specification
