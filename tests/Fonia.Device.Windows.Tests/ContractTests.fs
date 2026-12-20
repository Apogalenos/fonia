module Fonia.Device.Windows.Tests.ContractTests

open Xunit
open Fonia.Device.Contract
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.WindowsSubject

/// <summary>
/// The rules of the shared contract that apply to the backend are the ones a backend with no callback of its own is asked.
/// </summary>
[<Fact>]
let ``the backend is asked every rule but the callback's allocation`` () =
    same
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
          Rules.systemRefusal
          Rules.systemAbsent
          Rules.latencyReported
          Rules.faultingSource ]
        (Contract.sentences subject)

/// <summary>
/// The backend declares the one encoding of a shared-mode endpoint's mix format, float32, and meets every rule that applies to it.
/// </summary>
[<Fact>]
let ``the backend meets every rule of the contract that applies to it`` () =
    same [] (Contract.failures subject)
