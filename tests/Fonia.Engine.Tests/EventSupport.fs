module Fonia.Engine.Tests.EventSupport

open FsCheck.FSharp
open Xunit
open Fonia.Engine
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value worked out by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A scheduled event of a test.
/// </summary>
/// <param name="at">The sample, as a plain number.</param>
/// <param name="sequence">The sequence number.</param>
/// <param name="event">The event.</param>
/// <returns>The scheduled event.</returns>
let ev at sequence event =
    { At = at * 1L<sample>
      Sequence = sequence
      Event = event }

/// <summary>
/// The event that releases an instance.
/// </summary>
/// <param name="instance">The number of the instance.</param>
/// <returns>The event.</returns>
let release instance : Event<string> = ReleaseInstance(InstanceId instance)

/// <summary>
/// A span of a test, which must be allowed.
/// </summary>
/// <param name="first">The first sample.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The span.</returns>
let span first count =
    match Span.create (first * 1L<sample>) (count * 1L<sample>) with
    | Ok made -> made
    | Error refused -> failwith $"the span of the test was refused: %A{refused}"

/// <summary>
/// A stretch of a test with events applied on time or late.
/// </summary>
/// <param name="from">The first sample, as a plain number.</param>
/// <param name="length">The length, as a plain number.</param>
/// <param name="applied">The events applied at its first sample.</param>
/// <returns>The stretch.</returns>
let stretchOf from length applied =
    { From = from * 1L<sample>
      Length = length * 1L<sample>
      Applied = applied }

/// <summary>
/// An event applied on time: asked for at the sample it took effect at.
/// </summary>
/// <param name="scheduled">The event, stamped with its effective sample.</param>
/// <returns>The applied event.</returns>
let onTime scheduled =
    { Effective = scheduled
      Requested = scheduled.At }

/// <summary>
/// An event applied late: asked for at an earlier sample than the one it took effect at.
/// </summary>
/// <param name="requested">The sample asked for, as a plain number.</param>
/// <param name="scheduled">The event, stamped with its effective sample.</param>
/// <returns>The applied event.</returns>
let late requested scheduled =
    { Effective = scheduled
      Requested = requested * 1L<sample> }

/// <summary>
/// A stretch of a test whose events were all applied on time.
/// </summary>
/// <param name="from">The first sample, as a plain number.</param>
/// <param name="length">The length, as a plain number.</param>
/// <param name="applied">The events applied at its first sample.</param>
/// <returns>The stretch.</returns>
let stretch from length applied = stretchOf from length (List.map onTime applied)

/// <summary>
/// The stretches of a call as plain facts: first sample, length and effective events, the sample asked for left out.
/// </summary>
/// <param name="stretches">The stretches.</param>
/// <returns>One triple for each stretch.</returns>
let effectiveOf stretches =
    stretches |> List.map (fun one -> one.From, one.Length, one.Applied |> List.map _.Effective)

/// <summary>
/// The stretches and the remaining events of a span cut by hand-built events.
/// </summary>
/// <param name="first">The first sample.</param>
/// <param name="count">The number of samples.</param>
/// <param name="events">The events, in the order they are put in.</param>
/// <returns>The stretches and the events that remain, in order.</returns>
let cutOf first count events =
    let cuts = events |> Pending.ofList |> Pending.cut (span first count)
    cuts.Stretches, Pending.toList cuts.Remaining

let private identities = Gen.choose (0, 3) |> Gen.map int64
let private names = Gen.elements [ ParameterName "a"; ParameterName "b" ]
let private values = Gen.elements [ 0.0f; 0.5f; 1.0f ]

let private arguments =
    Gen.zip names values
    |> Gen.listOfLength 2
    |> Gen.map Map.ofList

let private anyEvent =
    Gen.oneof
        [ Gen.map3 (fun definition instance args -> StartInstance(DefinitionId definition, InstanceId instance, args)) identities identities arguments
          Gen.map3 (fun instance name value -> SetParameter(InstanceId instance, name, value)) identities names values
          Gen.map3
              (fun (instance, name) target duration -> RampParameter(InstanceId instance, name, target, duration * 1L<sample>))
              (Gen.zip identities names)
              values
              (Gen.choose (0, 9) |> Gen.map int64)
          Gen.map (fun instance -> ReleaseInstance(InstanceId instance)) identities
          Gen.map2 (fun definition body -> ReplaceDefinition(DefinitionId definition, $"body {body}")) identities (Gen.choose (0, 1)) ]

let anyScheduled =
    Gen.map3 (fun at sequence event -> ev at sequence event) (Gen.choose (0, 30) |> Gen.map int64) (Gen.choose (0, 6) |> Gen.map int64) anyEvent

let anyScheduledList =
    Gen.choose (0, 12)
    |> Gen.bind (fun length -> Gen.listOfLength length anyScheduled)

let anySpan = Gen.zip (Gen.choose (0, 20) |> Gen.map int64) (Gen.choose (0, 15) |> Gen.map int64)

let anyCallWithNoLateEvent =
    anySpan
    |> Gen.bind (fun (first, count) ->
        anyScheduledList
        |> Gen.map (List.map (fun scheduled -> { scheduled with At = scheduled.At + first * 1L<sample> }))
        |> Gen.map (fun events -> first, count, events))
