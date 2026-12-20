namespace Fonia

open Fonia.Music

/// <summary>
/// A part of a phrase that is sent through an effect: the notes inside it share one bus.
/// </summary>
type internal Group =
    {
        /// The number of the group, from one, by where its first note starts and then by where it is written.
        GroupNumber: int
        /// The place of the group in the phrase, which is what makes it one group.
        GroupPath: int list
        /// The effect, as the sound a bus carries through it.
        GroupEffect: Sound
        /// The number of the group this one is inside, whose bus it delivers to; none for a group that delivers to the main mix.
        GroupParent: int option
        /// The exact start in beats of the first note inside it, wherever it is nested.
        GroupFirst: Beats
    }

module internal Groups =

    /// <summary>
    /// The routing scopes a note is inside, the outermost first.
    /// </summary>
    /// <param name="reading">The note.</param>
    /// <returns>The path and the effect of each.</returns>
    let private routingsOf reading =
        reading.NoteScopes
        |> List.choose (fun scope ->
            match scope.ScopeKind with
            | Routing effect -> Some(scope.ScopePath, effect)
            | Steering _ -> None)

    /// <summary>
    /// What one note says of the groups it is inside: each group's path, effect, enclosing group's path and the note's start.
    /// </summary>
    /// <param name="reading">The note.</param>
    /// <returns>One entry for each group the note is inside.</returns>
    let private sightings reading =
        let routings = routingsOf reading

        routings
        |> List.mapi (fun depth (path, effect) ->
            let parent =
                match depth with
                | 0 -> None
                | inner -> Some(fst routings[inner - 1])

            path, effect, parent, reading.NoteStart)

    /// <summary>
    /// The first of two exact starts.
    /// </summary>
    /// <param name="first">The first start.</param>
    /// <param name="second">The second start.</param>
    /// <returns>The earlier.</returns>
    let private earlier first second =
        match Beats.compare first second <= 0 with
        | true -> first
        | false -> second

    /// <summary>
    /// The groups of the notes of a phrase, numbered.
    /// </summary>
    /// <param name="notes">The notes of the phrase.</param>
    /// <returns>One group for each routing scope with a note inside it, numbered from one by the exact start of its first note and then by its path, so that an enclosing group comes before the groups inside it that start with it, and a phrase that has no through has none.</returns>
    let ofNotes notes =
        let gathered =
            notes
            |> List.collect sightings
            |> List.groupBy (fun (path, _, _, _) -> path)
            |> List.map (fun (path, seen) ->
                let _, effect, parent, _ = List.head seen
                path, effect, parent, seen |> List.map (fun (_, _, _, start) -> start) |> List.reduce earlier)
            |> List.sortWith (fun (firstPath, _, _, firstStart) (secondPath, _, _, secondStart) ->
                match Beats.compare firstStart secondStart with
                | 0 -> compare firstPath secondPath
                | order -> order)

        let numbered = gathered |> List.mapi (fun index (path, _, _, _) -> path, index + 1) |> Map.ofList

        gathered
        |> List.mapi (fun index (path, effect, parent, first) ->
            { GroupNumber = index + 1
              GroupPath = path
              GroupEffect = effect
              GroupParent = parent |> Option.bind (fun above -> Map.tryFind above numbered)
              GroupFirst = first })

    /// <summary>
    /// The group a note is routed to: the innermost one it is inside.
    /// </summary>
    /// <param name="groups">The groups of the phrase.</param>
    /// <param name="reading">The note.</param>
    /// <returns>The number of the innermost group, or none for a note that is not inside a through.</returns>
    let routeOf groups reading =
        routingsOf reading
        |> List.tryLast
        |> Option.bind (fun (path, _) ->
            groups
            |> List.tryFind (fun group -> group.GroupPath = path)
            |> Option.map _.GroupNumber)
