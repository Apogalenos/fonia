module Fonia.Device.Browser.Tests.ContractTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Browser.Tests.FakePage
open Fonia.Device.Browser.Tests.BrowserSubject
open Fonia.Device.Browser.Tests.BrowserDeviceTests

/// <summary>
/// The rules the browser backend is asked are every rule that does not need a callback of its own or a shape it has not declared.
/// </summary>
[<Fact>]
let ``the backend is asked the rules of its declared shapes and no callback rule`` () =
    let rules =
        [ Rules.startTwice
          Rules.stopFirst
          Rules.stopTwice
          Rules.statesFollow
          Rules.goneBeforeStart
          Rules.goneMidRun
          Rules.formatRefused
          Rules.negativeBlock
          Rules.offerAndGrant
          Rules.silentAfterStop
          Rules.bytesEqual
          Rules.padded
          Rules.continues
          Rules.lent
          Rules.starved
          Rules.gestureWaits
          Rules.latencyReported
          Rules.interruption
          Rules.faultingSource ]

    same rules (Contract.sentences chrome)
    same rules (Contract.sentences firefox)

/// <summary>
/// The browser backend meets every rule of the contract that applies to it, as each browser reports its latency.
/// </summary>
[<Fact>]
let ``the backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures chrome)
    same [] (Contract.failures firefox)

/// <summary>
/// The covers a subject declares that its system reports.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The covers, in the order the subject declares them.</returns>
let private declaredCovers subject =
    ShapeChecks.declaredFigures subject
    |> List.map (fun reported ->
        match reported with
        | ReportedInFrames covers
        | ReportedInSeconds covers -> covers)

/// <summary>
/// The covers a real context's figures tell once the backend has made them.
/// </summary>
/// <param name="script">What the context reports.</param>
/// <returns>The covers, in the order the backend tells them.</returns>
let private toldCovers script =
    let opened, _ = openedOn script (Request.automatic 1UL)

    match opened.Device.Latency() with
    | LatencyReported latency -> Latency.figures latency |> List.map (fun figure -> figure.Covers)
    | LatencyNotReported
    | LatencyNotYetKnown -> []

/// <summary>
/// Each browser's subject declares the covers that browser's context reported in the headless runs of P13.B2e and no others: Chrome a base latency and an output latency, Firefox an output latency alone.
/// </summary>
[<Fact>]
let ``each browser's subject declares the covers that browser really reports`` () =
    same (toldCovers { running with ScriptBaseLatency = 0.0058125; ScriptOutputLatency = 0.016 }) (declaredCovers chrome)
    same (toldCovers { running with ScriptBaseLatency = 0.0; ScriptOutputLatency = 0.008916666 }) (declaredCovers firefox)
