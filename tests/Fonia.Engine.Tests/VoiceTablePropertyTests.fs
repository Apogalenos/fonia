module Fonia.Engine.Tests.VoiceTablePropertyTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.VoiceSupport

/// <summary>
/// One operation of a generated sequence; the second number of each is the samples the clock moves before it.
/// </summary>
type Op =
    | Start of identity: int64 * after: int64
    | Release of identity: int64 * after: int64
    | Remove of after: int64

/// <summary>
/// The voices of the table and the lengths of its fades.
/// </summary>
type Setup =
    {
        /// <summary>The number of voices.</summary>
        VoiceCount: int
        /// <summary>The length of the fade of a stolen instance.</summary>
        StealLength: int64
        /// <summary>The length of the fade of a release.</summary>
        ReleaseLength: int64
    }

/// <summary>
/// What an operation answered.
/// </summary>
type Outcome =
    | Started of started: Result<Steal option, Refusal>
    | Released of released: Result<unit, Refusal>
    | Removed of removed: int64 list

/// <summary>
/// An instance of the model: a plain record in a plain list, with no slot.
/// </summary>
type Member =
    {
        /// <summary>The identity number.</summary>
        Number: int64
        /// <summary>The start sample as a plain number.</summary>
        Began: int64
        /// <summary>The phase of its life.</summary>
        Phase: Life
    }

/// <summary>
/// One step of a run: the table before and after, what the table answered, what the model answered and what the model holds.
/// </summary>
type Trace =
    {
        /// <summary>The table the operation was given.</summary>
        TableBefore: VoiceTable<string, int>
        /// <summary>The table the operation returned.</summary>
        TableAfter: VoiceTable<string, int>
        /// <summary>What the table answered.</summary>
        Answered: Outcome
        /// <summary>What the model answered.</summary>
        Expected: Outcome
        /// <summary>What the model holds afterwards.</summary>
        Members: Member list
        /// <summary>The slots of the returned table at the moment it was made.</summary>
        SlotsWhenMade: Instance<string, int> option list
    }

/// <summary>
/// The model's reading of the phase as a removal sample.
/// </summary>
/// <param name="phase">The phase.</param>
/// <returns>The removal sample as a plain number, if it has one.</returns>
let private removalOf phase =
    match phase with
    | Sounding -> None
    | Releasing removedAt -> Some(removedAt / 1L<sample>)
    | Stolen removedAt -> Some(removedAt / 1L<sample>)

/// <summary>
/// The model's answer to a start: the same rules as the table's, written over a plain list.
/// </summary>
/// <param name="setup">The setup.</param>
/// <param name="members">What the model holds.</param>
/// <param name="identity">The identity number.</param>
/// <param name="at">The sample.</param>
/// <returns>What the model holds afterwards and its answer.</returns>
let private modelStart setup members identity at =
    let newcomer = { Number = identity; Began = at; Phase = Sounding }
    let notStolen =
        members
        |> List.filter (fun one ->
            match one.Phase with
            | Stolen _ -> false
            | Sounding -> true
            | Releasing _ -> true)

    let rank one =
        (match one.Phase with
         | Releasing _ -> 0
         | Sounding -> 1
         | Stolen _ -> 2),
        one.Began,
        one.Number

    let victims = notStolen |> List.sortBy rank
    let slotFree = List.length members < 2 * setup.VoiceCount

    match List.exists (fun one -> one.Number = identity) members, List.length notStolen < setup.VoiceCount, slotFree, victims with
    | true, _, _, _ -> members, Started(Error(DuplicateInstance(InstanceId identity)))
    | false, true, true, _ -> members @ [ newcomer ], Started(Ok None)
    | false, true, false, _ -> members, Started(Error(GhostsFull(InstanceId identity)))
    | false, false, false, _ -> members, Started(Error(GhostsFull(InstanceId identity)))
    | false, false, true, [] -> members, Started(Error(GhostsFull(InstanceId identity)))
    | false, false, true, victim :: _ ->
        let removal =
            match victim.Phase with
            | Releasing removedAt -> removedAt / 1L<sample>
            | Sounding -> at + setup.StealLength
            | Stolen removedAt -> removedAt / 1L<sample>

        let stolen = { victim with Phase = Stolen(sample removal) }
        let others = members |> List.map (fun one -> if one.Number = victim.Number then stolen else one)

        others @ [ newcomer ],
        Started(
            Ok(
                Some
                    { StolenAt = sample at
                      Victim = InstanceId victim.Number
                      Replacement = InstanceId identity
                      RemovedAt = sample removal }
            )
        )

/// <summary>
/// The model's answer to a release.
/// </summary>
/// <param name="setup">The setup.</param>
/// <param name="members">What the model holds.</param>
/// <param name="identity">The identity number.</param>
/// <param name="at">The sample.</param>
/// <returns>What the model holds afterwards and its answer.</returns>
let private modelRelease setup members identity at =
    match members |> List.tryFind (fun one -> one.Number = identity) with
    | None -> members, Released(Error(UnknownInstance(InstanceId identity)))
    | Some one ->
        match one.Phase with
        | Sounding ->
            let leaving = { one with Phase = Releasing(sample (at + setup.ReleaseLength)) }
            members |> List.map (fun other -> if other.Number = identity then leaving else other), Released(Ok())
        | Releasing _ -> members, Released(Error(NotSounding(InstanceId identity)))
        | Stolen _ -> members, Released(Error(NotSounding(InstanceId identity)))

/// <summary>
/// The model's answer to a removal of everything due.
/// </summary>
/// <param name="members">What the model holds.</param>
/// <param name="at">The sample.</param>
/// <returns>What the model holds afterwards and the identity numbers removed in the order of mixing.</returns>
let private modelRemove members at =
    let due, kept =
        members
        |> List.partition (fun one ->
            match removalOf one.Phase with
            | Some removedAt -> removedAt <= at
            | None -> false)

    kept, Removed(due |> List.sortBy (fun one -> one.Began, one.Number) |> List.map _.Number)

/// <summary>
/// Runs a sequence of operations on the table and on the model.
/// </summary>
/// <param name="setup">The setup.</param>
/// <param name="ops">The operations.</param>
/// <returns>One trace for each operation.</returns>
let private run setup ops =
    let table = emptyTable setup.VoiceCount (int setup.StealLength)
    let advance (state, clock, traces) op =
        let before, members = state

        let at, after, answered, members, expected =
            match op with
            | Start(identity, delay) ->
                let at = clock + delay
                let kept, expected = modelStart setup members identity at

                match VoiceTable.start (instance identity at) before with
                | Ok(next, steal) -> at, next, Started(Ok steal), kept, expected
                | Error refused -> at, before, Started(Error refused), kept, expected
            | Release(identity, delay) ->
                let at = clock + delay
                let kept, expected = modelRelease setup members identity at

                match VoiceTable.release (InstanceId identity) (sample at) (fade setup.ReleaseLength) before with
                | Ok next -> at, next, Released(Ok()), kept, expected
                | Error refused -> at, before, Released(Error refused), kept, expected
            | Remove delay ->
                let at = clock + delay
                let kept, expected = modelRemove members at
                let next, removed = VoiceTable.removeDue (sample at) before
                at, next, Removed(removed |> List.map (fun one -> numberOf one.Identity)), kept, expected

        let trace =
            { TableBefore = before
              TableAfter = after
              Answered = answered
              Expected = expected
              Members = members
              SlotsWhenMade = VoiceTable.slots after }

        (after, members), at, trace :: traces

    let _, _, traces = List.fold advance ((table, []), 0L, []) ops
    List.rev traces

/// <summary>
/// The model's members as plain facts, in the order of mixing.
/// </summary>
/// <param name="members">The members.</param>
/// <returns>Identity number, start sample, phase.</returns>
let private modelFacts members =
    members
    |> List.sortBy (fun one -> one.Began, one.Number)
    |> List.map (fun one -> one.Number, one.Began, one.Phase)

/// <summary>
/// The table answers as the model does and holds what the model holds, after every operation.
/// </summary>
/// <param name="traces">The traces of a run.</param>
/// <returns>True when every step agrees.</returns>
let private agreesWithModel traces =
    traces
    |> List.forall (fun trace -> trace.Answered = trace.Expected && facts trace.TableAfter = modelFacts trace.Members)

/// <summary>
/// Identities are unique, the map and the order agree with the slots, nothing exceeds the capacity, and the order is by start sample then identity.
/// </summary>
/// <param name="table">The table.</param>
/// <returns>True when every invariant holds.</returns>
let private invariantsHold table =
    let held = VoiceTable.slots table |> List.choose id
    let identities = held |> List.map _.Identity
    let notStolen =
        held
        |> List.filter (fun one ->
            match one.Life with
            | Stolen _ -> false
            | Sounding -> true
            | Releasing _ -> true)

    let placed =
        VoiceTable.slots table
        |> List.indexed
        |> List.forall (fun (index, slot) ->
            match slot with
            | None -> true
            | Some one -> VoiceTable.slotOf one.Identity table = Some index && VoiceTable.find one.Identity table = Some one)

    List.length (List.distinct identities) = List.length identities
    && List.length held = VoiceTable.count table
    && List.length (VoiceTable.slots table) = VoiceTable.slotCount table
    && VoiceTable.count table <= VoiceTable.slotCount table
    && List.length notStolen <= Capacity.voices (VoiceTable.capacity table)
    && placed
    && VoiceTable.instances table = (held |> List.sortBy (fun one -> one.StartedAt, one.Identity))
    && VoiceTable.slotOf (InstanceId 99L) table = None

let private setups =
    Gen.map3
        (fun voices steal release ->
            { VoiceCount = voices
              StealLength = steal
              ReleaseLength = release })
        (Gen.choose (1, 3))
        (Gen.choose (1, 4) |> Gen.map int64)
        (Gen.choose (1, 5) |> Gen.map int64)

let private anyOp =
    let identities = Gen.choose (0, 6) |> Gen.map int64
    let delays = Gen.frequency [ 4, Gen.constant 0L; 3, Gen.constant 1L; 2, Gen.choose (2, 6) |> Gen.map int64 ]

    Gen.frequency
        [ 5, Gen.map2 (fun identity delay -> Start(identity, delay)) identities delays
          2, Gen.map2 (fun identity delay -> Release(identity, delay)) identities delays
          2, Gen.map Remove delays ]

let private anyRun =
    Gen.zip setups (Gen.choose (0, 25) |> Gen.bind (fun length -> Gen.listOfLength length anyOp))

let private pinnedRuns =
    let one = { VoiceCount = 1; StealLength = 4L; ReleaseLength = 3L }
    let three = { VoiceCount = 3; StealLength = 2L; ReleaseLength = 2L }

    [ one, []
      one, [ Start(1L, 0L) ]
      one, [ Remove 0L ]
      one, [ Release(1L, 0L) ]
      one, [ Start(1L, 0L); Start(2L, 5L); Start(3L, 0L); Remove 4L; Start(3L, 0L) ]
      one, [ Start(1L, 0L); Start(2L, 0L); Start(1L, 1L) ]
      one, [ Start(1L, 0L); Release(1L, 1L); Start(2L, 1L); Release(1L, 0L); Release(2L, 0L); Remove 3L ]
      three, [ Start(1L, 0L); Start(2L, 0L); Start(3L, 0L); Start(4L, 0L); Start(4L, 1L); Start(5L, 0L) ]
      three, [ Start(1L, 0L); Start(2L, 1L); Start(3L, 1L); Release(2L, 1L); Start(4L, 1L); Start(5L, 1L); Start(6L, 0L); Remove 2L ]
      three, [ Start(1L, 0L); Release(1L, 0L); Remove 1L; Remove 1L; Start(1L, 0L) ] ]

/// <summary>
/// A generator and a test body over a setup and a run.
/// </summary>
/// <param name="check">The check of one run.</param>
/// <returns>The property.</returns>
let private overRuns check =
    Prop.forAll (Arb.fromGen anyRun) (fun (setup, ops) -> check setup ops)

/// <summary>
/// The generator reaches every kind of answer: steals, every refusal, removals that remove, and releases that take.
/// </summary>
[<Fact>]
let ``the generator reaches steals and every kind of refusal`` () =
    let answers =
        Gen.sample 3000 anyRun
        |> Array.toList
        |> List.collect (fun (setup, ops) -> run setup ops |> List.map _.Answered)

    let reached test = answers |> List.exists test
    Assert.True(reached (function Started(Ok(Some _)) -> true | _ -> false))
    Assert.True(reached (function Started(Ok None) -> true | _ -> false))
    Assert.True(reached (function Started(Error(DuplicateInstance _)) -> true | _ -> false))
    Assert.True(reached (function Started(Error(GhostsFull _)) -> true | _ -> false))
    Assert.True(reached (function Released(Ok()) -> true | _ -> false))
    Assert.True(reached (function Released(Error(UnknownInstance _)) -> true | _ -> false))
    Assert.True(reached (function Released(Error(NotSounding _)) -> true | _ -> false))
    Assert.True(reached (function Removed(_ :: _) -> true | _ -> false))
    Assert.True(reached (function Removed [] -> true | _ -> false))

/// <summary>
/// The table answers as a plain list model of the rules does, and holds what it holds, after every operation of a generated run.
/// </summary>
[<Property(MaxTest = 2000)>]
let ``the table agrees with a plain model after every operation`` () =
    overRuns (fun setup ops -> agreesWithModel (run setup ops))

/// <summary>
/// The invariants hold after every operation of a generated run.
/// </summary>
[<Property(MaxTest = 2000)>]
let ``the invariants of the table hold after every operation`` () =
    overRuns (fun setup ops -> run setup ops |> List.forall (fun trace -> invariantsHold trace.TableAfter))

/// <summary>
/// Every table an operation was given is the same after the operation as before it: nothing is changed in place.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``an operation leaves the table it was given unchanged`` () =
    overRuns (fun setup ops ->
        run setup ops |> List.forall (fun trace -> VoiceTable.slots trace.TableAfter = trace.SlotsWhenMade))

/// <summary>
/// The pinned runs, at the edges of capacity and of time, satisfy every property.
/// </summary>
[<Fact>]
let ``the pinned runs agree with the model and keep the invariants`` () =
    for setup, ops in pinnedRuns do
        let traces = run setup ops
        Assert.True(agreesWithModel traces, $"the model disagrees on %A{setup} %A{ops}")
        Assert.True(traces |> List.forall (fun trace -> invariantsHold trace.TableAfter), $"an invariant failed on %A{setup} %A{ops}")
        Assert.True(traces |> List.forall (fun trace -> VoiceTable.slots trace.TableAfter = trace.SlotsWhenMade), $"a table changed on %A{setup} %A{ops}")

/// <summary>
/// Starting the same instances in any order gives the same order of mixing, whatever slots they take.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the order of mixing is the same for any order of the same insertions`` () =
    let starts =
        Gen.choose (0, 6)
        |> Gen.bind (fun length -> Gen.shuffle [| 0L .. 9L |] |> Gen.map (Array.take length))
        |> Gen.bind (fun identities -> Gen.listOfLength identities.Length (Gen.choose (0, 5) |> Gen.map int64) |> Gen.map (List.zip (Array.toList identities)))
        |> Gen.bind (fun starts -> Gen.shuffle (List.toArray starts) |> Gen.map (fun shuffled -> starts, Array.toList shuffled))

    Prop.forAll (Arb.fromGen starts) (fun (starts, shuffled) ->
        let build order = facts (startedAll (emptyTable 8 4) order)
        build starts = build shuffled && build starts = build (List.rev starts))

/// <summary>
/// An order of insertion that changes the slots does not change the order of mixing: the slots differ while the facts agree.
/// </summary>
[<Fact>]
let ``orders of insertion that fill different slots mix the same`` () =
    let starts = [ (4L, 9L); (1L, 2L); (3L, 2L) ]
    let forward = startedAll (emptyTable 4 4) starts
    let backward = startedAll (emptyTable 4 4) (List.rev starts)
    Assert.NotEqual<int64 option list>(slotNumbers forward, slotNumbers backward)
    same (facts forward) (facts backward)
