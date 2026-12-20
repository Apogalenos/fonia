module Fonia.Device.Contract.FaultChecks

open System.Threading
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract

/// <summary>
/// Verifies that starting a started device gives AlreadyStarted and leaves it started.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStartTwice subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4; 4 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)
    let first = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    let second = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same (Ok ()) (rig.Device.Start first)
    Streams.same (Error AlreadyStarted) (rig.Device.Start second)
    Streams.same Started (rig.Device.State())
    Streams.same (Ok ()) (rig.Device.Stop())

/// <summary>
/// Verifies that stopping a device that was never started gives NotStarted.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStopFirst subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)
    Streams.same (Error NotStarted) (rig.Device.Stop())
    Streams.same Stopped (rig.Device.State())

/// <summary>
/// Verifies that stopping a stopped device gives NotStarted.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStopTwice subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)
    let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same (Ok ()) (rig.Device.Start source)
    Streams.same (Ok ()) (rig.Device.Stop())
    Streams.same (Error NotStarted) (rig.Device.Stop())

/// <summary>
/// Verifies that the device reports Stopped before the start, Started after it and Stopped after the stop.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyStatesFollow subject =
    let rig = Streams.opened subject (Streams.planFor subject [ 4 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)
    let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same Stopped (rig.Device.State())
    Streams.same (Ok ()) (rig.Device.Start source)
    Streams.same Started (rig.Device.State())
    Streams.same (Ok ()) (rig.Device.Stop())
    Streams.same Stopped (rig.Device.State())

/// <summary>
/// Verifies that a device gone before the start refuses the start with DeviceGone, reports Gone and refuses the stop with DeviceGone.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyGoneBeforeStart subject =
    let plan = { Streams.planFor subject [ 4 ] with Presence = GoneBeforeStart }
    let rig = Streams.opened subject plan (Streams.requestOf FloatingPoint32 1 DitherNone)
    let source = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same (Error DeviceGone) (rig.Device.Start source)
    Streams.same Gone (rig.Device.State())
    Streams.same (Error DeviceGone) (rig.Device.Stop())

/// <summary>
/// Verifies that a device gone during a run reports Gone and refuses the stop and every later start with DeviceGone.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyGoneMidRun subject =
    let plan = { Streams.planFor subject [ 4; 4; 4; 4 ] with Presence = GoneAfter 2 }
    let rig = Streams.opened subject plan (Streams.requestOf FloatingPoint32 1 DitherNone)
    let first = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    let second = (Streams.listeningToFrames 1 (Streams.samplesOf 64)).Source
    Streams.same (Ok ()) (rig.Device.Start first)
    Streams.same Gone (rig.Device.State())
    Streams.same (Error DeviceGone) (rig.Device.Stop())
    Streams.same (Error DeviceGone) (rig.Device.Start second)
    Streams.same Gone (rig.Device.State())

/// <summary>
/// Verifies that a format the system refuses is refused at open with the pure grant over the encodings the subject declares, for a request of each encoding.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyFormatRefused subject =
    let declared = Streams.offerOf subject

    for encoding in Streams.encodings do
        let request = Streams.requestOf encoding 2 DitherTriangular
        let plan = { Streams.planFor subject [ 4 ] with Acceptance = RefusesFormat }

        match subject.Open plan request with
        | Error (FormatRefused refused) -> Streams.same (Request.grant request declared) refused
        | Error fault -> Xunit.Assert.Fail $"expected FormatRefused for %A{encoding} but got %A{fault}"
        | Ok _ -> Xunit.Assert.Fail $"expected FormatRefused for %A{encoding} but the device opened"

/// <summary>
/// Verifies that a block of negative length is refused at open with BlockLengthNegative.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyNegativeBlock subject =
    let plan = Streams.planFor subject [ 4; -3; 2 ]

    match subject.Open plan (Streams.requestOf FloatingPoint32 1 DitherNone) with
    | Error (BlockLengthNegative frames) -> Streams.same -3 frames
    | Error fault -> Xunit.Assert.Fail $"expected BlockLengthNegative but got %A{fault}"
    | Ok _ -> Xunit.Assert.Fail "expected BlockLengthNegative but the device opened"

/// <summary>
/// The rates a request asks of an offer: none, the offered rate or the bound, a rate below it and a rate above it.
/// </summary>
/// <param name="declared">What the subject's system offers.</param>
/// <returns>The rate requests.</returns>
let private ratesAsked declared =
    let bound =
        match declared.RatesOffered with
        | RatesUpTo maximum -> maximum
        | OnlyRate hertz -> hertz

    [ RateAutomatic; RateOf bound; RateOf(bound / 2); RateOf(bound + 1) ]

/// <summary>
/// Verifies that the device offers what the system reported, one rate or every rate up to a bound as the subject declares, and the encodings the subject declares, or exactly the grant when the subject declares that it knows its offer only for an open stream, and is granted what the pure grant gives for a request of each of the five encodings and of each rate asked of that offer.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifyOfferAndGrant subject =
    let declared = Streams.offerOf subject

    for encoding in Streams.encodings do
        for channels in [ 1; 2 ] do
            for dither in [ DitherNone; DitherTriangular; DitherAutomatic ] do
                for rate in ratesAsked declared do
                    let request = { Streams.requestOf encoding channels dither with AskedRate = rate }
                    let rig = Streams.opened subject (Streams.planFor subject [ 4 ]) request
                    let granted = Request.grant request declared

                    let expected =
                        match Streams.declares OffersWhatItOpens subject with
                        | true -> Streams.streamOffer granted
                        | false -> declared

                    Streams.same expected rig.Device.Offered
                    Streams.same granted rig.Device.Granted

/// <summary>
/// Verifies that the source is not called after the stop has returned, and that for a device that sizes its own blocks no block is handed to the system after it either.
/// </summary>
/// <param name="subject">The subject.</param>
let private verifySilentAfterStop subject =
    let listening = Streams.listeningToFrames 1 (Streams.samplesOf 64)
    let rig = Streams.opened subject (Streams.planFor subject [ 4; 4 ]) (Streams.requestOf FloatingPoint32 1 DitherNone)
    Streams.runOnce rig listening.Source
    let callsBefore = List.length (listening.Lengths())
    rig.Late()
    let callsAfter = List.length (listening.Lengths())
    Streams.same callsBefore callsAfter

    match Streams.blockingOf subject with
    | Dictated -> ()
    | OwnBlocks(_, most) ->
        let own = Streams.listeningToFrames 1 (Streams.samplesOf (8 * most))
        let running = Streams.opened subject (Streams.planOfCount subject 3) (Streams.requestOf FloatingPoint32 1 DitherNone)
        Streams.runOwn running own 3
        let heardBefore = running.Heard()
        let askedBefore = List.length (own.Lengths())
        running.Late()
        SpinWait.SpinUntil((fun () -> false), 20) |> ignore
        Streams.same askedBefore (List.length (own.Lengths()))
        Streams.same heardBefore (running.Heard())

let checks =
    [ { Sentence = Rules.startTwice; Applies = (fun _ -> true); Verify = verifyStartTwice }
      { Sentence = Rules.stopFirst; Applies = (fun _ -> true); Verify = verifyStopFirst }
      { Sentence = Rules.stopTwice; Applies = (fun _ -> true); Verify = verifyStopTwice }
      { Sentence = Rules.statesFollow; Applies = (fun _ -> true); Verify = verifyStatesFollow }
      { Sentence = Rules.goneBeforeStart; Applies = (fun _ -> true); Verify = verifyGoneBeforeStart }
      { Sentence = Rules.goneMidRun; Applies = (fun _ -> true); Verify = verifyGoneMidRun }
      { Sentence = Rules.formatRefused; Applies = (fun _ -> true); Verify = verifyFormatRefused }
      { Sentence = Rules.negativeBlock; Applies = (fun _ -> true); Verify = verifyNegativeBlock }
      { Sentence = Rules.offerAndGrant; Applies = (fun _ -> true); Verify = verifyOfferAndGrant }
      { Sentence = Rules.silentAfterStop; Applies = (fun _ -> true); Verify = verifySilentAfterStop } ]
