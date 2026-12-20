module Fonia.Device.Contract.Contract

open Xunit
open Xunit.Sdk
open Fonia.Device.Contract

let checks = FaultChecks.checks @ StreamChecks.checks @ ShapeChecks.checks

/// <summary>
/// The rules that apply to a subject.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The checks, in order.</returns>
let applicable subject =
    checks |> List.filter (fun check -> check.Applies subject)

/// <summary>
/// The sentences of the rules that apply to a subject, for a test to run one by one.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The sentences, in order.</returns>
let sentences subject =
    applicable subject |> List.map _.Sentence

/// <summary>
/// Verifies one rule of the contract over a subject, failing the test when it does not hold or when no rule has the sentence.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="sentence">The rule's sentence.</param>
let run subject sentence =
    match applicable subject |> List.tryFind (fun check -> check.Sentence = sentence) with
    | Some check -> check.Verify subject
    | None -> Assert.Fail $"no rule applies to {subject.Name} with the sentence: {sentence}"

/// <summary>
/// Every rule that applies to a subject and does not hold over it.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The sentence of each failed rule with the failure's message, in order.</returns>
let failures subject =
    applicable subject
    |> List.choose (fun check ->
        try
            check.Verify subject
            None
        with :? XunitException as failure ->
            Some(check.Sentence, failure.Message))
