module Fonia.Engine.Tests.WithdrawTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// An instance as a target.
/// </summary>
/// <param name="number">The instance's number.</param>
/// <returns>The target.</returns>
let private anInstance number = TargetInstance(InstanceId number)

/// <summary>
/// A bus as a target.
/// </summary>
/// <param name="name">The bus's name.</param>
/// <returns>The target.</returns>
let private aBus name = TargetBus(BusName name)

let private anyTarget =
    Gen.elements [ anInstance 0L; anInstance 1L; anInstance 2L; aBus "a"; aBus "b" ]

let private anyTargetSet =
    Gen.choose (1, 3)
    |> Gen.bind (fun count -> Gen.listOfLength count anyTarget)
    |> Gen.map Set.ofList

let private identities = Gen.choose (0, 2) |> Gen.map int64

let private busNames = Gen.elements [ "a"; "b" ]

let private anyEvent =
    Gen.oneof
        [ Gen.map2 (fun definition instance -> StartInstance(DefinitionId definition, InstanceId instance, Map.empty)) identities identities
          Gen.map (fun instance -> SetParameter(InstanceId instance, ParameterName "a", 1.0f)) identities
          Gen.map (fun instance -> RampParameter(InstanceId instance, ParameterName "a", 1.0f, 3L<sample>)) identities
          Gen.map (fun instance -> ReleaseInstance(InstanceId instance)) identities
          Gen.map (fun bus -> DeclareBus(BusName bus, DefinitionId 9L, Main)) busNames
          Gen.map (fun bus -> RemoveBus(BusName bus)) busNames
          Gen.map (fun instance -> RouteInstance(InstanceId instance, Main)) identities
          Gen.map2 (fun target level -> SetLevel(target, level)) anyTarget (Gen.elements [ 0.5f; 1.0f ])
          Gen.map (fun target -> RampLevel(target, 0.5f, 4L<sample>)) anyTarget
          Gen.constant (ReplaceDefinition(DefinitionId 1L, "body"))
          Gen.map WithdrawPending anyTargetSet
          Gen.map WithdrawPending anyTargetSet ]

let private anyEventList =
    Gen.choose (0, 14)
    |> Gen.bind (fun count -> Gen.listOfLength count (Gen.zip (Gen.choose (0, 40) |> Gen.map int64) anyEvent))
    |> Gen.map (List.mapi (fun index (at, event) -> ev at (int64 index + 1L) event))

/// <summary>
/// What an event names, written out again by hand for the oracle, apart from the engine's own function.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The targets.</returns>
let private namedBy event =
    match event with
    | StartInstance(_, instance, _) -> [ TargetInstance instance ]
    | StartPlaced(_, instance, _, _) -> [ TargetInstance instance ]
    | SetParameter(instance, _, _) -> [ TargetInstance instance ]
    | RampParameter(instance, _, _, _) -> [ TargetInstance instance ]
    | ReleaseInstance instance -> [ TargetInstance instance ]
    | SetPlace(instance, _) -> [ TargetInstance instance ]
    | RampPlace(instance, _, _) -> [ TargetInstance instance ]
    | SendFlow(instance, _, _, _, _, _) -> [ TargetInstance instance ]
    | RouteInstance(instance, _) -> [ TargetInstance instance ]
    | RemoveModulation(instance, _, _) -> [ TargetInstance instance ]
    | DeclareBus(bus, _, _) -> [ TargetBus bus ]
    | RemoveBus bus -> [ TargetBus bus ]
    | SetLevel(target, _) -> [ target ]
    | RampLevel(target, _, _) -> [ target ]
    | ReplaceDefinition(_, _) -> []
    | WithdrawPending _ -> []

/// <summary>
/// Whether an earlier withdrawal in the order drops an event: some withdrawal before it names one of its targets.
/// </summary>
/// <param name="before">The events before it in the total order.</param>
/// <param name="scheduled">The event.</param>
/// <returns>True when it is dropped.</returns>
let private droppedBy before scheduled =
    before
    |> List.exists (fun earlier ->
        match earlier.Event with
        | WithdrawPending targets -> namedBy scheduled.Event |> List.exists (fun target -> Set.contains target targets)
        | _ -> false)

/// <summary>
/// The events of a total order that survive the withdrawals among those due: the due events are filtered by every withdrawal before them, the others by every withdrawal among the due events.
/// </summary>
/// <param name="ending">The first sample not in the call.</param>
/// <param name="events">The events in their total order.</param>
/// <returns>The events applied and the events left, each in order.</returns>
let private surviving ending events =
    let due, later = events |> List.partition (fun scheduled -> scheduled.At < ending)

    let appliedOnes =
        due |> List.mapi (fun index scheduled -> index, scheduled) |> List.filter (fun (index, scheduled) -> not (droppedBy (List.take index due) scheduled)) |> List.map snd

    appliedOnes, later |> List.filter (fun scheduled -> not (droppedBy appliedOnes scheduled))

/// <summary>
/// Every call of a span in turn, each from what the one before left.
/// </summary>
/// <param name="cutsAt">The samples the span is cut at, which are the ends of the calls; the last is the end of the span.</param>
/// <param name="events">The events.</param>
/// <returns>The events applied in order, the events left, and what each withdrawal dropped.</returns>
let private called cutsAt events =
    let step (applied, pending, withdrawn, first) ending =
        let struct (cuts, made) = Pending.cutWithdrawing (span first (ending - first)) pending
        let now = cuts.Stretches |> List.collect (fun one -> one.Applied |> List.map _.Effective)
        applied @ now, cuts.Remaining, withdrawn @ made, ending

    let applied, left, withdrawn, _ = cutsAt |> List.fold step ([], Pending.ofList events, [], 0L)
    applied, Pending.toList left, withdrawn

/// <summary>
/// What a withdrawal names is what the oracle names, for an example of each case.
/// </summary>
[<Fact>]
let ``an event names the targets the oracle says`` () =
    let event = ReleaseInstance(InstanceId 3L)
    same [ anInstance 3L ] (Targeting.named event)
    same [ aBus "x" ] (Targeting.named (RemoveBus(BusName "x")))
    same [ aBus "x" ] (Targeting.named (DeclareBus(BusName "x", DefinitionId 1L, Main)))
    same [ anInstance 3L ] (Targeting.named (RouteInstance(InstanceId 3L, Bus(BusName "x"))))
    same [] (Targeting.named (ReplaceDefinition(DefinitionId 1L, "x")))
    same [] (Targeting.named (WithdrawPending(Set.ofList [ anInstance 3L ])))

/// <summary>
/// The generator makes withdrawals that drop something, withdrawals that drop nothing, and events at one sample.
/// </summary>
[<Fact>]
let ``the generator reaches a withdrawal that drops and one that does not`` () =
    let cases = Gen.sample 400 anyEventList |> Array.toList
    let droppedSome events = events |> List.exists (fun scheduled -> droppedBy (events |> List.sort |> List.takeWhile (fun other -> other <> scheduled)) scheduled)
    same true (cases |> List.exists droppedSome)
    same true (cases |> List.exists (fun events -> events |> List.exists (fun scheduled -> scheduled.Event.IsWithdrawPending) && not (droppedSome events)))
    same true (cases |> List.exists (fun events -> events |> List.exists (fun one -> events |> List.exists (fun other -> one <> other && one.At = other.At))))

/// <summary>
/// For any events and a span cut into calls at any places, the events applied are exactly those a plain filter by every earlier withdrawal leaves, whatever the cuts, and the events left are the later ones that the withdrawals applied do not drop.
/// </summary>
[<Property(MaxTest = 1500)>]
let ``the events applied are the events a plain filter leaves whatever the cuts`` () =
    let cases = Gen.zip anyEventList (Gen.listOfLength 3 (Gen.choose (1, 50)))

    Prop.forAll (Arb.fromGen cases) (fun (events, steps) ->
        let cutsAt = steps |> List.scan (+) 0 |> List.tail |> List.map int64
        let ending = List.last cutsAt * 1L<sample>
        let sorted = List.sort events
        let wantedApplied, wantedLeft = surviving ending sorted
        let applied, left, _ = called cutsAt events
        let wholeApplied, wholeLeft, _ = called [ List.last cutsAt ] events

        let sameAs (a, b) (c, d) = a = c && b = d
        sameAs (applied, left) (wantedApplied, wantedLeft) && sameAs (wholeApplied, wholeLeft) (wantedApplied, wantedLeft))

/// <summary>
/// Every event a withdrawal reports it dropped is named by it and sorts after it, no event is both applied and dropped, and applied, dropped and left are all the events there were.
/// </summary>
[<Property(MaxTest = 1500)>]
let ``what a withdrawal reports it dropped is named by it and sorts after it`` () =
    let cases = Gen.zip anyEventList (Gen.listOfLength 3 (Gen.choose (1, 50)))

    Prop.forAll (Arb.fromGen cases) (fun (events, steps) ->
        let cutsAt = steps |> List.scan (+) 0 |> List.tail |> List.map int64
        let applied, left, withdrawn = called cutsAt events
        let dropped = withdrawn |> List.collect _.Dropped

        let namedAndAfter =
            withdrawn
            |> List.forall (fun one ->
                match one.By.Event with
                | WithdrawPending targets ->
                    one.Dropped
                    |> List.forall (fun gone -> compare one.By gone < 0 && namedBy gone.Event |> List.exists (fun target -> Set.contains target targets))
                | _ -> false)

        namedAndAfter
        && List.sort (applied @ dropped @ left) = List.sort events
        && (dropped |> List.forall (fun gone -> not (List.contains gone applied))))

/// <summary>
/// Fixed cases of one call: nothing pending for the targets, a withdrawal that is the last event, two withdrawals at one sample, and ties of sample and sequence number with an event that sorts before or after it.
/// </summary>
[<Fact>]
let ``fixed cases of a withdrawal`` () =
    let start instance = StartInstance(DefinitionId 1L, InstanceId instance, Map.empty)
    let setA instance = SetParameter(InstanceId instance, ParameterName "a", 1.0f)
    let withdraw targets = WithdrawPending(Set.ofList targets)
    let applied events = called [ 100L ] events |> fun (a, _, _) -> a |> List.map _.Event

    same [ start 1L; withdraw [ anInstance 9L ]; setA 1L ] (applied [ ev 0L 1L (start 1L); ev 5L 2L (withdraw [ anInstance 9L ]); ev 6L 3L (setA 1L) ])
    same [ start 1L; setA 1L; withdraw [ anInstance 1L ] ] (applied [ ev 0L 1L (start 1L); ev 4L 2L (setA 1L); ev 5L 3L (withdraw [ anInstance 1L ]) ])
    same [ start 1L; withdraw [ anInstance 1L ]; withdraw [ anInstance 1L; anInstance 2L ] ] (applied [ ev 0L 1L (start 1L); ev 5L 2L (withdraw [ anInstance 1L ]); ev 5L 3L (withdraw [ anInstance 1L; anInstance 2L ]); ev 6L 4L (setA 1L); ev 7L 5L (setA 2L) ] |> List.truncate 3)

    let sameSample = [ ev 5L 2L (setA 1L); ev 5L 3L (withdraw [ anInstance 1L ]); ev 5L 4L (setA 1L); ev 5L 3L (setA 1L) ]
    same [ setA 1L; setA 1L; withdraw [ anInstance 1L ] ] (applied sameSample)

    let two = [ ev 5L 1L (withdraw [ anInstance 1L ]); ev 5L 2L (withdraw [ anInstance 1L ]); ev 6L 3L (setA 1L) ]
    let _, _, withdrawn = called [ 100L ] two
    same [ [ ev 6L 3L (setA 1L) ]; [] ] (withdrawn |> List.map _.Dropped)

/// <summary>
/// A withdrawal applied in one call drops the events it names that are still pending after the call, and an event for the target entered after the withdrawal was applied is not dropped.
/// </summary>
[<Fact>]
let ``events pending beyond the call are dropped and later arrivals are not`` () =
    let setA = SetParameter(InstanceId 1L, ParameterName "a", 1.0f)
    let withdraw = WithdrawPending(Set.ofList [ anInstance 1L ])
    let before = Pending.ofList [ ev 5L 1L withdraw; ev 50L 2L setA; ev 60L 3L (SetParameter(InstanceId 2L, ParameterName "a", 1.0f)) ]
    let struct (cuts, withdrawn) = Pending.cutWithdrawing (span 0L 10L) before
    same [ ev 60L 3L (SetParameter(InstanceId 2L, ParameterName "a", 1.0f)) ] (Pending.toList cuts.Remaining)
    same [ [ ev 50L 2L setA ] ] (withdrawn |> List.map _.Dropped)

    let after = Pending.insert (ev 70L 4L setA) cuts.Remaining
    same 2 (Pending.count after)

/// <summary>
/// A late event for a target sorts at the first sample of the call, before a withdrawal of a later sample, and is applied.
/// </summary>
[<Fact>]
let ``a late event is applied before a later withdrawal and a withdrawal that is late drops nothing before it`` () =
    let setA = SetParameter(InstanceId 1L, ParameterName "a", 1.0f)
    let withdraw = WithdrawPending(Set.ofList [ anInstance 1L ])
    let struct (cuts, _) = Pending.cutWithdrawing (span 100L 50L) (Pending.ofList [ ev 3L 1L setA; ev 120L 2L withdraw; ev 130L 3L setA ])
    same [ setA; withdraw ] (cuts.Stretches |> List.collect (fun one -> one.Applied |> List.map _.Effective.Event))

/// <summary>
/// With no withdrawal among the events the cuts are those of Pending.cut and nothing is reported.
/// </summary>
[<Property(MaxTest = 500)>]
let ``with no withdrawal the cut is the plain cut`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anySpan anyScheduledList)) (fun ((first, count), events) ->
        let pending = Pending.ofList events
        let struct (cuts, withdrawn) = Pending.cutWithdrawing (span first count) pending
        let plain = Pending.cut (span first count) pending
        cuts.Stretches = plain.Stretches && cuts.Remaining = plain.Remaining && List.isEmpty withdrawn)
