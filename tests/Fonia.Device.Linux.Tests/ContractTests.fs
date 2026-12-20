module Fonia.Device.Linux.Tests.ContractTests

open Xunit
open Fonia.Device.Contract
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// The PulseAudio client interface declares the shapes of a system that can be absent, can suspend a stream and stops a source that throws, and is asked every rule of the contract that applies to it.
/// </summary>
[<Fact>]
let ``the backend on the PulseAudio interface is asked every rule that applies to it`` () =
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
          Rules.allocation
          Rules.systemAbsent
          Rules.latencyReported
          Rules.interruption
          Rules.faultingSource ]
        (Contract.sentences PulseSubject.subject)

/// <summary>
/// The backend on the PulseAudio interface, over its fake seam, meets every rule that applies to it.
/// </summary>
[<Fact>]
let ``the backend on the PulseAudio interface meets every rule that applies to it`` () =
    same [] (Contract.failures PulseSubject.subject)

/// <summary>
/// The backend on ALSA, a push loop that sizes its own blocks and offers a range of rates, is asked every rule that applies to it.
/// </summary>
[<Fact>]
let ``the backend on ALSA is asked every rule that applies to it`` () =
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
          Rules.systemAbsent
          Rules.latencyReported
          Rules.interruption ]
        (Contract.sentences AlsaSubject.subject)

/// <summary>
/// The backend on ALSA, over its fake seam, meets every rule that applies to it.
/// </summary>
[<Fact>]
let ``the backend on ALSA meets every rule that applies to it`` () =
    same [] (Contract.failures AlsaSubject.subject)
