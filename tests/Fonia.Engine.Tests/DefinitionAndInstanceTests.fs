module Fonia.Engine.Tests.DefinitionAndInstanceTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.VoiceSupport

/// <summary>
/// A fade of no samples or fewer is refused; one sample is the least.
/// </summary>
[<Fact>]
let ``a release policy of less than one sample is refused`` () =
    same (Error(DurationBelowOne 0L<sample>)) (ReleasePolicy.fadeOut 0L<sample>)
    same (Error(DurationBelowOne -4L<sample>)) (ReleasePolicy.fadeOut -4L<sample>)
    same (Ok 1L<sample>) (ReleasePolicy.fadeOut 1L<sample> |> Result.map ReleasePolicy.duration)
    same (Ok 4410L<sample>) (ReleasePolicy.fadeOut 4410L<sample> |> Result.map ReleasePolicy.duration)

/// <summary>
/// The removal sample is the release sample plus the duration, and is held at the last sample that exists.
/// </summary>
[<Fact>]
let ``the removal sample is the release sample plus the duration and never overflows`` () =
    same 25L<sample> (ReleasePolicy.removalSample (fade 5L) 20L<sample>)
    same 21L<sample> (ReleasePolicy.removalSample (fade 1L) 20L<sample>)
    same 5L<sample> (ReleasePolicy.removalSample (fade 5L) 0L<sample>)
    let last = System.Int64.MaxValue * 1L<sample>
    same last (ReleasePolicy.removalSample (fade 5L) (last - 5L<sample>))
    same last (ReleasePolicy.removalSample (fade 5L) (last - 4L<sample>))
    same last (ReleasePolicy.removalSample (fade 5L) last)
    same (last - 1L<sample>) (ReleasePolicy.removalSample (fade 5L) (last - 6L<sample>))

let private first =
    { Named = { Id = DefinitionId 1L; Version = 1 }
      Release = fade 8L
      Compiled = "first plan" }

let private second = { first with Named = { first.Named with Version = 2 }; Compiled = "second plan" }

/// <summary>
/// Every registered version is found by its key, an older one still after a newer is registered, and a key is taken once.
/// </summary>
[<Fact>]
let ``definitions are found by key and a key is taken once`` () =
    let definitions =
        Definitions.empty
        |> Definitions.register first
        |> Result.bind (Definitions.register second)

    same (Ok 2) (definitions |> Result.map Definitions.count)
    same (Ok(Some "first plan")) (definitions |> Result.map (Definitions.find first.Named >> Option.map _.Compiled))
    same (Ok(Some "second plan")) (definitions |> Result.map (Definitions.find second.Named >> Option.map _.Compiled))
    same (Ok None) (definitions |> Result.map (Definitions.find { first.Named with Version = 3 }))
    same (Error(KeyTaken first.Named)) (definitions |> Result.bind (Definitions.register { first with Compiled = "other" }))
    same 0 (Definitions.count Definitions.empty)
    same None (Definitions.find first.Named Definitions.empty)

/// <summary>
/// The keys of definitions compare by identity then version, so that an event holding one is comparable by content.
/// </summary>
[<Fact>]
let ``definition keys compare by identity then version`` () =
    let key id version = { Id = DefinitionId id; Version = version }
    same [ key 1L 1; key 1L 2; key 2L 1 ] (List.sort [ key 2L 1; key 1L 2; key 1L 1 ])

/// <summary>
/// A started instance is sounding for the main destination and keeps the version and the plan of its definition.
/// </summary>
[<Fact>]
let ``a started instance keeps the version and the plan it started on`` () =
    let one = Instance.start (InstanceId 9L) second 40L<sample> 17
    same (InstanceId 9L) one.Identity
    same second.Named one.DefinedBy
    same "second plan" one.Plan
    same 40L<sample> one.StartedAt
    same Sounding one.Life
    same Main one.Destination
    same 17 one.State

/// <summary>
/// Only a releasing or stolen phase has a removal sample.
/// </summary>
[<Fact>]
let ``only a releasing or stolen phase has a removal sample`` () =
    same None (Life.removedAt Sounding)
    same (Some 9L<sample>) (Life.removedAt (Releasing 9L<sample>))
    same (Some 12L<sample>) (Life.removedAt (Stolen 12L<sample>))

/// <summary>
/// An event that replaces a definition holds its key and compares by content.
/// </summary>
[<Fact>]
let ``an event that replaces a definition holds the key and compares by content`` () =
    let replace version = ReplaceDefinition(DefinitionId 1L, { Id = DefinitionId 1L; Version = version })
    same (replace 2) (replace 2)
    same true (replace 2 <> replace 3)
    same true (replace 2 < replace 3)
