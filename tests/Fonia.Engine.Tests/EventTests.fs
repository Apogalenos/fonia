module Fonia.Engine.Tests.EventTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// Identities are ordered by their number, and names by the ordinal order of their text.
/// </summary>
[<Fact>]
let ``identities are ordered by their number and names by their ordinal text`` () =
    same true (InstanceId 1L < InstanceId 2L)
    same true (InstanceId -5L < InstanceId 0L)
    same true (DefinitionId 3L < DefinitionId 40L)
    same true (ParameterName "B" < ParameterName "a")
    same true (ParameterName "a" < ParameterName "ab")
    same true (ParameterName "" < ParameterName "a")

/// <summary>
/// Events are ordered by sample, then by sequence number.
/// </summary>
[<Fact>]
let ``events are ordered by sample and then by sequence number`` () =
    let a = ev 5L 2L (release 1L)
    let b = ev 5L 1L (release 2L)
    let c = ev 3L 9L (release 3L)
    same [ c; b; a ] (List.sort [ a; b; c ])
    same [ c; b; a ] (List.sort [ b; a; c ])

/// <summary>
/// Two events of one sample and one sequence number are ordered by their content, the first of them by the order of the cases.
/// </summary>
[<Fact>]
let ``a tie of sample and sequence number is broken by content and never by order of arrival`` () =
    let low = ev 5L 1L (release 1L)
    let high = ev 5L 1L (release 2L)
    same [ low; high ] (List.sort [ high; low ])
    same [ low; high ] (List.sort [ low; high ])

    let start = StartInstance(DefinitionId 1L, InstanceId 9L, Map.empty)
    let set = SetParameter(InstanceId 1L, ParameterName "a", 1.0f)
    let ramp = RampParameter(InstanceId 1L, ParameterName "a", 1.0f, 4L<sample>)
    let replace = ReplaceDefinition(DefinitionId 1L, "body")
    let events = [ replace; release 0L; ramp; set; start ] |> List.map (ev 5L 1L)
    same [ start; set; ramp; release 0L; replace ] (List.sort events |> List.map _.Event)

/// <summary>
/// Events are equal by content, and the arguments of a start do not depend on how the map was built.
/// </summary>
[<Fact>]
let ``events are equal by content and arguments do not depend on how they were built`` () =
    let forward = Map.ofList [ ParameterName "a", 1.0f; ParameterName "b", 2.0f ]
    let backward = Map.ofList [ ParameterName "b", 2.0f; ParameterName "a", 1.0f ]
    let start arguments = ev 7L 3L (StartInstance(DefinitionId 1L, InstanceId 2L, arguments))
    same (start forward) (start backward)
    same 0 (compare (start forward) (start backward))
    same true (start forward <> start (Map.ofList [ ParameterName "a", 1.0f ]))
    same true (ev 7L 3L (release 1L) <> ev 7L 4L (release 1L))
    same true (ev 7L 3L (release 1L) <> ev 8L 3L (release 1L))

/// <summary>
/// A replacement carries its definition by value, which takes part in equality and order.
/// </summary>
[<Fact>]
let ``a replacement carries its definition and the definition takes part in the order`` () =
    let replace body = ev 1L 1L (ReplaceDefinition(DefinitionId 1L, body))
    same (replace "x") (replace "x")
    same true (replace "x" <> replace "y")
    same [ replace "x"; replace "y" ] (List.sort [ replace "y"; replace "x" ])
