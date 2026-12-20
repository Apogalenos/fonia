namespace Fonia.Engine

open Fonia.Patch

/// <summary>
/// Why an admission is not made, or not applied.
/// </summary>
type AdmissionFault =
    | AdmitsNothing
    | NotAdmitted of fault: AdmitFault
    | LaneRefused of fault: LentRefused

/// <summary>
/// New definitions, each with the lane it is rendered in, made entirely apart from the engine and the buffers that will take them.
/// </summary>
/// <remarks>
/// A value: built on any thread, applied on the thread that advances the engine, between two calls and in the order of
/// the events around it. Nothing in it is written after it is made, so it can cross a mailbox like an event. The
/// definitions only grow (Engine.admit), and the lanes join the buffers (Lent.admit).
/// </remarks>
[<NoEquality; NoComparison>]
type Admission =
    private
        {
            /// <summary>The definitions.</summary>
            AdmitDefinitions: Definition<Plan> list
            /// <summary>One lane for each definition, in the same order.</summary>
            AdmitLanes: Lane list
        }

module Admission =

    /// <summary>
    /// Makes an admission: the lane of each definition, and the checks that need only the definitions.
    /// </summary>
    /// <param name="rate">The sample rate of the engine that will take it.</param>
    /// <param name="callLength">The most samples a call may have, the same as the buffers the lanes will join.</param>
    /// <param name="definitions">The definitions to add.</param>
    /// <returns>The admission, or that there is nothing to add, that a key is there twice or a plan was compiled for another rate, or why a lane is not made.</returns>
    let make rate callLength definitions =
        let keyed = definitions |> List.map _.Named

        let twice =
            keyed |> List.countBy id |> List.tryFind (fun (_, count) -> count > 1) |> Option.map fst

        let otherRate =
            definitions |> List.tryFind (fun each -> Plan.rate each.Compiled <> rate) |> Option.map _.Named

        match definitions, twice, otherRate with
        | [], _, _ -> Error AdmitsNothing
        | _, Some key, _ -> Error(NotAdmitted(HeldAlready key))
        | _, _, Some key -> Error(NotAdmitted(AdmitRateDiffers key))
        | _ ->
            definitions
            |> List.fold
                (fun lanes each ->
                    lanes
                    |> Result.bind (fun made -> Lent.lane callLength each |> Result.map (fun lane -> lane :: made)))
                (Ok [])
            |> Result.mapError LaneRefused
            |> Result.map (fun lanes ->
                { AdmitDefinitions = definitions
                  AdmitLanes = List.rev lanes })

    /// <summary>
    /// The keys an admission adds, in the order given.
    /// </summary>
    /// <param name="admission">The admission.</param>
    /// <returns>The keys.</returns>
    let keys admission = admission.AdmitDefinitions |> List.map _.Named

    /// <summary>
    /// Applies an admission to an engine and the buffers it is advanced with.
    /// </summary>
    /// <param name="admission">The admission.</param>
    /// <param name="engine">The engine.</param>
    /// <param name="lent">The buffers.</param>
    /// <returns>The engine and the buffers, each holding what the admission adds, or the engine's fault, in which case nothing is taken.</returns>
    let apply admission engine lent =
        Engine.admit admission.AdmitDefinitions engine
        |> Result.map (fun grown -> struct (grown, Lent.admit admission.AdmitLanes lent))

    /// <summary>
    /// Applies an admission to an engine alone, as when a stopped player enters what was left.
    /// </summary>
    /// <param name="admission">The admission.</param>
    /// <param name="engine">The engine.</param>
    /// <returns>The engine holding what the admission adds, or the engine's fault.</returns>
    let applyToEngine admission engine = Engine.admit admission.AdmitDefinitions engine
