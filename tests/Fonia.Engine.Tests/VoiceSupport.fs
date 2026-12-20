module Fonia.Engine.Tests.VoiceSupport

open Fonia.Engine
open Fonia.Primitives

/// <summary>
/// A sample from a plain number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The sample.</returns>
let sample number = number * 1L<sample>

/// <summary>
/// The release policy of a fade of a stated length, which must be allowed.
/// </summary>
/// <param name="samples">The length in samples.</param>
/// <returns>The policy.</returns>
let fade samples =
    match ReleasePolicy.fadeOut (sample samples) with
    | Ok policy -> policy
    | Error refused -> failwith $"the policy of the test was refused: %A{refused}"

/// <summary>
/// A capacity of the test, which must be allowed.
/// </summary>
/// <param name="voices">The number of voices.</param>
/// <returns>The capacity.</returns>
let capacityOf voices =
    match Capacity.create voices with
    | Ok capacity -> capacity
    | Error refused -> failwith $"the capacity of the test was refused: %A{refused}"

/// <summary>
/// An empty table.
/// </summary>
/// <param name="voices">The number of voices.</param>
/// <param name="stealFade">The length of the fade of a stolen instance.</param>
/// <returns>The table.</returns>
let emptyTable voices stealFade =
    VoiceTable.make (capacityOf voices) (fade (int64 stealFade))

/// <summary>
/// The number inside an instance's identity.
/// </summary>
/// <param name="identity">The identity.</param>
/// <returns>The number.</returns>
let numberOf identity =
    match identity with
    | InstanceId number -> number

let private key =
    { Id = DefinitionId 1L
      Version = 1 }

/// <summary>
/// A sounding instance of a test, started at a sample.
/// </summary>
/// <param name="identity">The number of its identity.</param>
/// <param name="at">The sample it starts at.</param>
/// <returns>The instance.</returns>
let instance identity at =
    { Identity = InstanceId identity
      DefinedBy = key
      Plan = "plan"
      StartedAt = sample at
      Life = Sounding
      Destination = Main
      State = 0
      Generation = 0 }

/// <summary>
/// Starts an instance in a table where the start must be allowed.
/// </summary>
/// <param name="table">The table.</param>
/// <param name="identity">The number of the identity.</param>
/// <param name="at">The sample.</param>
/// <returns>The next table.</returns>
let started table (identity, at) =
    match VoiceTable.start (instance identity at) table with
    | Ok(next, _) -> next
    | Error refused -> failwith $"the start of the test was refused: %A{refused}"

/// <summary>
/// Starts instances one after another, each of which must be allowed.
/// </summary>
/// <param name="table">The table.</param>
/// <param name="starts">The identity numbers and samples.</param>
/// <returns>The last table.</returns>
let startedAll table starts = List.fold started table starts

/// <summary>
/// Releases an instance where the release must be allowed.
/// </summary>
/// <param name="table">The table.</param>
/// <param name="identity">The number of the identity.</param>
/// <param name="at">The sample.</param>
/// <param name="length">The length of the fade.</param>
/// <returns>The next table.</returns>
let released table (identity, at, length) =
    match VoiceTable.release (InstanceId identity) (sample at) (fade length) table with
    | Ok next -> next
    | Error refused -> failwith $"the release of the test was refused: %A{refused}"

/// <summary>
/// What a table holds, in the order of mixing, as plain facts: identity number, start sample, phase of life.
/// </summary>
/// <param name="table">The table.</param>
/// <returns>One triple for each instance.</returns>
let facts table =
    VoiceTable.instances table
    |> List.map (fun one -> numberOf one.Identity, one.StartedAt / 1L<sample>, one.Life)

/// <summary>
/// The identity numbers of the instances in slot order, a free slot as nothing.
/// </summary>
/// <param name="table">The table.</param>
/// <returns>One entry for each slot.</returns>
let slotNumbers table =
    VoiceTable.slots table
    |> List.map (Option.map (fun one -> numberOf one.Identity))
