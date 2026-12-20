module Fonia.Device.Tests.ContractTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.BrokenSubjects

let private good = hasQuietCallback SimulatedSubject.subject

let private oneEncoding =
    { SimulatedSubject.subject with Name = "a simulated device that offers float32 only"; Encodings = [ FloatingPoint32 ] }

let private twoEncodings =
    { SimulatedSubject.subject with Name = "a simulated device that offers float32 and 16 bits"; Encodings = [ FloatingPoint32; Integer16 ] }


/// <summary>
/// Fails the test unless the rule holds over the right subject and the contract refuses the faulty subject by that rule.
/// </summary>
/// <param name="right">The subject that is right, of the kind the faulty one was made from.</param>
/// <param name="subject">The subject with one fault.</param>
/// <param name="sentence">The rule it breaks.</param>
let private refusesOver right subject sentence =
    let failedOverRight = Contract.failures right |> List.map fst

    if List.contains sentence failedOverRight then
        Assert.Fail $"the rule fails over the right subject: {sentence}"

    let failed = Contract.failures subject |> List.map fst

    if not (List.contains sentence failed) then
        Assert.Fail $"the rule was not broken: {sentence}; the rules broken were %A{failed}"

/// <summary>
/// Fails the test unless the rule holds over the good subject and the contract refuses the faulty subject by that rule.
/// </summary>
/// <param name="subject">The subject with one fault.</param>
/// <param name="sentence">The rule it breaks.</param>
let private refuses subject sentence = refusesOver good subject sentence

/// <summary>
/// The simulated device is the reference every backend is held to: it meets every rule that applies to it.
/// </summary>
[<Fact>]
let ``the simulated device meets every rule of the contract`` () =
    same [] (Contract.failures SimulatedSubject.subject)

/// <summary>
/// The rules a push or pull backend with no callback of its own is asked, in the order of the contract.
/// </summary>
[<Fact>]
let ``a subject without a callback is asked every rule but the callback's allocation`` () =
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
          Rules.starved ]
        (Contract.sentences SimulatedSubject.subject)

/// <summary>
/// A subject with a callback is asked the allocation rule too, and one that does nothing meets every rule.
/// </summary>
[<Fact>]
let ``a subject with a quiet callback meets every rule including the allocation of its body`` () =
    let subject = hasQuietCallback SimulatedSubject.subject
    same true (List.contains Rules.allocation (Contract.sentences subject))
    same [] (Contract.failures subject)

/// <summary>
/// A second start that is let through breaks the rule on starting twice.
/// </summary>
[<Fact>]
let ``a device that lets a second start through is refused by the rule on starting twice`` () =
    refuses (startsTwice good) Rules.startTwice

/// <summary>
/// A stop that is let through before any start breaks the rule on stopping first.
/// </summary>
[<Fact>]
let ``a device that lets a stop through before any start is refused by the rule on stopping first`` () =
    refuses (stopsWithoutStart good) Rules.stopFirst

/// <summary>
/// A second stop that is let through breaks the rule on stopping twice.
/// </summary>
[<Fact>]
let ``a device that lets a second stop through is refused by the rule on stopping twice`` () =
    refuses (stopsWithoutStart good) Rules.stopTwice

/// <summary>
/// A device that never says it is gone breaks the rule on a device gone before the start.
/// </summary>
[<Fact>]
let ``a device that hides that it is gone is refused by the rule on a device gone before the start`` () =
    refuses (goneIsHidden good) Rules.goneBeforeStart

/// <summary>
/// A stop that forgets the device went away breaks the rule on a device that goes during a run.
/// </summary>
[<Fact>]
let ``a device whose stop forgets that it went away is refused by the rule on a device that goes during a run`` () =
    refuses (stopForgetsGone good) Rules.goneMidRun

/// <summary>
/// A refused format reported as a device gone breaks the rule on the refusal.
/// </summary>
[<Fact>]
let ``a system that reports a refused format as a device gone is refused by the rule on the refusal`` () =
    refuses (refusalIsGone good) Rules.formatRefused

/// <summary>
/// A negative block taken for none breaks the rule on negative blocks.
/// </summary>
[<Fact>]
let ``a system that takes a negative block for none is refused by the rule on negative blocks`` () =
    refuses (negativeBlockAccepted good) Rules.negativeBlock

/// <summary>
/// A grant that is not the pure grant breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a device granted another rate than the pure grant gives is refused by the rule on the offer and the grant`` () =
    refuses (grantIsAnother good) Rules.offerAndGrant

/// <summary>
/// A callback that reaches the source after the stop breaks the rule on silence after the stop.
/// </summary>
[<Fact>]
let ``a backend whose callback reaches the source after the stop is refused by the rule on silence after the stop`` () =
    refuses (callsAfterStop good) Rules.silentAfterStop

/// <summary>
/// Padding that is not silence breaks the rule on padding.
/// </summary>
[<Fact>]
let ``a system whose padding is noise is refused by the rule on padding`` () =
    refuses (paddingIsNoise good) Rules.padded

/// <summary>
/// Bytes that are not the format function's break the rule on the bytes.
/// </summary>
[<Fact>]
let ``a system that swaps two bytes is refused by the rule on the bytes handed`` () =
    refuses (bytesAreSwapped good) Rules.bytesEqual

/// <summary>
/// A second run that begins the stream again breaks the rule on continuing.
/// </summary>
[<Fact>]
let ``a device that begins the stream again at a second start is refused by the rule on continuing`` () =
    refuses (restartsTheStream good) Rules.continues

/// <summary>
/// A source asked twice for each block breaks the rule on the spans lent.
/// </summary>
[<Fact>]
let ``a backend that asks the source twice for each block is refused by the rule on the spans lent`` () =
    refuses (callsSourceTwice good) Rules.lent

/// <summary>
/// A source asked twice for each block drops frames of a ring, which breaks the rule on a starved ring.
/// </summary>
[<Fact>]
let ``a backend that asks the source twice for each block is refused by the rule on a starved ring`` () =
    refuses (callsSourceTwice good) Rules.starved

/// <summary>
/// A callback that allocates breaks the rule on the callback's allocation.
/// </summary>
[<Fact>]
let ``a backend whose callback allocates is refused by the rule on the callback's allocation`` () =
    refuses (callbackAllocates good) Rules.allocation

let private model = ShapedSubject.subject

/// <summary>
/// The model of every shape meets every rule, the rules of the shapes among them.
/// </summary>
[<Fact>]
let ``the model device of every shape meets every rule of the contract`` () =
    same [] (Contract.failures model)

/// <summary>
/// The rules of the shapes apply only to a subject that declares the shape.
/// </summary>
[<Fact>]
let ``the rules of the shapes apply to the model and to no subject that declares none`` () =
    let shaped =
        [ Rules.systemRefusal; Rules.systemAbsent; Rules.gestureWaits; Rules.latencyReported; Rules.interruption; Rules.faultingSource ]

    same shaped (Contract.sentences model |> List.filter (fun sentence -> List.contains sentence shaped))
    same [] (Contract.sentences SimulatedSubject.subject |> List.filter (fun sentence -> List.contains sentence shaped))

/// <summary>
/// A refusal reported as a loss of the device breaks the rule on the system's status.
/// </summary>
[<Fact>]
let ``a system whose refusal is reported as a device gone is refused by the rule on the status`` () =
    refuses (refusalLosesItsStatus model) Rules.systemRefusal

/// <summary>
/// An absent interface reported as a refusal breaks the rule on absence.
/// </summary>
[<Fact>]
let ``a system whose absent interface is reported as a refusal is refused by the rule on absence`` () =
    refuses (absenceIsRefusal model) Rules.systemAbsent

/// <summary>
/// A device that waits and says it runs breaks the rule on the gesture.
/// </summary>
[<Fact>]
let ``a device that waits for a gesture and reports Started is refused by the rule on the gesture`` () =
    refuses (waitingIsStarted model) Rules.gestureWaits

/// <summary>
/// A latency not yet known reported as not reported breaks the rule on the gesture.
/// </summary>
[<Fact>]
let ``a device that answers not reported while it waits is refused by the rule on the gesture`` () =
    refuses (unknownIsNotReported model) Rules.gestureWaits

/// <summary>
/// A latency the system reports and the device drops breaks the rule on latency.
/// </summary>
[<Fact>]
let ``a device that drops the latency the system reports is refused by the rule on latency`` () =
    refuses (latencyDropped model) Rules.latencyReported

/// <summary>
/// Events that come newest first break the rule on interruption.
/// </summary>
[<Fact>]
let ``a device whose events come newest first is refused by the rule on interruption`` () =
    refuses (eventsNewestFirst model) Rules.interruption

/// <summary>
/// Events delivered twice break the rule on interruption and on the gesture.
/// </summary>
[<Fact>]
let ``a device that delivers an event twice is refused by the rule on interruption`` () =
    refuses (eventsRepeat model) Rules.interruption
    refuses (eventsRepeat model) Rules.gestureWaits

/// <summary>
/// An interruption reported as Started breaks the rule on interruption.
/// </summary>
[<Fact>]
let ``a device that hides an interruption is refused by the rule on interruption`` () =
    refuses (interruptionIsHidden model) Rules.interruption

/// <summary>
/// A fault of the source that is neither a state nor an event breaks the rule on the faulting source.
/// </summary>
[<Fact>]
let ``a device that hides the fault of its source is refused by the rule on the faulting source`` () =
    refuses (sourceFaultIsHidden model) Rules.faultingSource

/// <summary>
/// A subject that declares one encoding meets every rule: it grants that one and is told of the others by the reason.
/// </summary>
[<Fact>]
let ``a subject that declares one encoding meets every rule of the contract`` () =
    same [] (Contract.failures oneEncoding)

/// <summary>
/// A subject that declares two encodings meets every rule, each of them being asked.
/// </summary>
[<Fact>]
let ``a subject that declares two encodings meets every rule of the contract`` () =
    same [] (Contract.failures twoEncodings)

/// <summary>
/// An encoding that is declared and then refused breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a subject that declares an encoding and then refuses it is refused by the rule on the offer and the grant`` () =
    refusesOver twoEncodings (claimsThenRefuses twoEncodings) Rules.offerAndGrant

/// <summary>
/// An encoding granted without being declared breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a subject that grants an encoding it did not declare is refused by the rule on the offer and the grant`` () =
    refusesOver oneEncoding (grantsWhatItDidNotDeclare oneEncoding) Rules.offerAndGrant

/// <summary>
/// A refusal that tells a grant the offer does not hold breaks the rule on the refusal.
/// </summary>
[<Fact>]
let ``a subject whose refusal tells an encoding it did not declare is refused by the rule on the refusal`` () =
    refusesOver oneEncoding (refusesWithAnotherGrant oneEncoding) Rules.formatRefused

let private modelInFrames =
    { model with
        Name = "the model of every shape, reporting its latency in frames"
        Shapes = [ RefusesWithStatus; CanBeAbsent; WaitsForGesture; ReportsLatencyInFrames; MayReportNothing; CanBeInterrupted; StopsFaultingSource ] }

/// <summary>
/// A device that reports its latency in frames meets every rule, the rule on latency among them.
/// </summary>
[<Fact>]
let ``the model that reports its latency in frames meets every rule of the contract`` () =
    same [] (Contract.failures modelInFrames)
    same true (List.contains Rules.latencyReported (Contract.sentences modelInFrames))

/// <summary>
/// Figures in frames told as seconds break the rule on latency.
/// </summary>
[<Fact>]
let ``a device that tells frames as seconds is refused by the rule on latency`` () =
    refusesOver modelInFrames (framesToldAsSeconds modelInFrames) Rules.latencyReported

/// <summary>
/// Figures in seconds told as frames break the rule on latency.
/// </summary>
[<Fact>]
let ``a device that tells seconds as frames is refused by the rule on latency`` () =
    refusesOver model (secondsToldAsFrames model) Rules.latencyReported

/// <summary>
/// A device that writes blocks of one period of its own meets every rule of the contract.
/// </summary>
[<Fact>]
let ``a device that pushes blocks of its own period meets every rule of the contract`` () =
    same [] (Contract.failures PushSubject.period)

/// <summary>
/// A device whose bursts vary between a least and a most meets every rule of the contract.
/// </summary>
[<Fact>]
let ``a device that pushes bursts that vary within its bounds meets every rule of the contract`` () =
    same [] (Contract.failures PushSubject.burst)

/// <summary>
/// A device whose system offers every rate up to a bound meets every rule of the contract.
/// </summary>
[<Fact>]
let ``a device whose system offers rates up to a bound meets every rule of the contract`` () =
    same [] (Contract.failures PushSubject.range)

/// <summary>
/// Choosing its blocks changes how a rule is stated and not which rules apply.
/// </summary>
[<Fact>]
let ``a device that chooses its blocks is asked the rules the simulated device is asked, in the same order`` () =
    same (Contract.sentences SimulatedSubject.subject) (Contract.sentences PushSubject.period)
    same (Contract.sentences SimulatedSubject.subject) (Contract.sentences PushSubject.burst)

/// <summary>
/// A subject that declares two ways to size its blocks, or bounds that are not from one frame up, is refused by the rules that depend on them.
/// </summary>
[<Fact>]
let ``a subject that declares two ways to size its blocks fails the rules on the stream`` () =
    let both = { PushSubject.period with Shapes = [ OwnPeriod 480; OwnBurst(200, 480) ] }
    let backwards = { PushSubject.period with Shapes = [ OwnBurst(480, 200) ] }
    same true (List.contains Rules.bytesEqual (Contract.failures both |> List.map fst))
    same true (List.contains Rules.bytesEqual (Contract.failures backwards |> List.map fst))

/// <summary>
/// A block lost from the middle of the stream breaks the rule on the bytes, whatever the device's blocks.
/// </summary>
[<Fact>]
let ``a push device whose system loses a period is refused by the rule on the bytes handed`` () =
    refusesOver PushSubject.period (dropsAPeriod PushSubject.period) Rules.bytesEqual
    refusesOver PushSubject.burst (dropsAPeriod PushSubject.burst) Rules.bytesEqual

/// <summary>
/// A burst handed again when the device is started again breaks the rule on continuing.
/// </summary>
[<Fact>]
let ``a push device that repeats a burst at its second start is refused by the rule on continuing`` () =
    refusesOver PushSubject.period (repeatsABurstOnRestart PushSubject.period) Rules.continues

/// <summary>
/// A block handed that was not lent breaks the rule on the spans lent.
/// </summary>
[<Fact>]
let ``a push device that keeps a lent block is refused by the rule on the spans lent`` () =
    refusesOver PushSubject.period (keepsALentBlock PushSubject.period) Rules.lent
    refusesOver PushSubject.burst (keepsALentBlock PushSubject.burst) Rules.lent

/// <summary>
/// A block handed after the stop breaks the rule on silence after the stop, though the source is not asked.
/// </summary>
[<Fact>]
let ``a push device that writes after the stop is refused by the rule on silence after the stop`` () =
    refusesOver PushSubject.period (writesAfterStop PushSubject.period) Rules.silentAfterStop

/// <summary>
/// An offer of every rate up to a bound that grants only its own rate breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a device that offers rates up to a bound and grants only its own is refused by the rule on the offer and the grant`` () =
    refusesOver PushSubject.range (grantsOnlyItsOwnRate PushSubject.range) Rules.offerAndGrant

/// <summary>
/// An offer of every rate up to a bound that the port reports as one rate breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a device that offers rates up to a bound and reports one rate is refused by the rule on the offer and the grant`` () =
    refusesOver PushSubject.range (reportsOneRateOfARange PushSubject.range) Rules.offerAndGrant

/// <summary>
/// A subject that declares the figures it reports meets the rule on latency, whichever figures they are and in whichever unit.
/// </summary>
[<Fact>]
let ``a device that declares one stream figure in frames and another in seconds meets the rule on latency`` () =
    let one = { model with Name = "the model reporting one stream figure in frames"; Shapes = [ ReportsLatencyOf [ ReportedInFrames Covers.Stream ]; MayReportNothing; CanBeAbsent ] }
    let two = { model with Name = "the model reporting a buffer and a device in seconds"; Shapes = [ ReportsLatencyOf [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]; MayReportNothing ] }
    same [] (Contract.failures one)
    same [] (Contract.failures two)
    same true (List.contains Rules.latencyReported (Contract.sentences one))
    same true (List.contains Rules.latencyReported (Contract.sentences two))

/// <summary>
/// A figure the subject declares and the device leaves out breaks the rule on latency.
/// </summary>
[<Fact>]
let ``a device that leaves out a declared cover is refused by the rule on latency`` () =
    refusesOver model (omitsADeclaredCover model) Rules.latencyReported
    refusesOver modelInFrames (omitsADeclaredCover modelInFrames) Rules.latencyReported

/// <summary>
/// A figure the device reports and the subject does not declare breaks the rule on latency.
/// </summary>
[<Fact>]
let ``a device that reports a cover it did not declare is refused by the rule on latency`` () =
    refusesOver model (reportsAnUndeclaredCover model) Rules.latencyReported
    refusesOver modelInFrames (reportsAnUndeclaredCover modelInFrames) Rules.latencyReported

/// <summary>
/// A device that knows its offer only for an open stream and offers exactly its grant meets every rule of the contract.
/// </summary>
[<Fact>]
let ``a device that offers exactly what its open stream was granted meets every rule of the contract`` () =
    same [] (Contract.failures PushSubject.opening)

/// <summary>
/// A device that declares it offers what it opens and offers the system's whole offer instead breaks the rule on the offer and the grant.
/// </summary>
[<Fact>]
let ``a device that offers more than its open stream was granted is refused by the rule on the offer and the grant`` () =
    refusesOver PushSubject.opening { SimulatedSubject.subject with Shapes = [ OffersWhatItOpens ] } Rules.offerAndGrant

let private windowsLike =
    { model with
        Name = "the model that refuses a start and lacks a library under other names"
        Shapes = [ RefusesStartWith { Call = "IAudioClient::Start"; Code = -2004287480 }; AbsentWithout "ole32.dll"; CanBeInterrupted ] }

/// <summary>
/// A subject declares the call and the code its system refuses the start with and the name of what may be absent, and meets the two rules under its own names.
/// </summary>
[<Fact>]
let ``a subject that declares its own call, status and library name meets the rules on refusal and absence`` () =
    same [] (Contract.failures windowsLike)
    same true (List.contains Rules.systemRefusal (Contract.sentences windowsLike))
    same true (List.contains Rules.systemAbsent (Contract.sentences windowsLike))

/// <summary>
/// A refusal that loses the status the subject declares breaks the rule on the refusal.
/// </summary>
[<Fact>]
let ``a system that loses the declared status is refused by the rule on the refusal`` () =
    refusesOver windowsLike (refusalLosesItsStatus windowsLike) Rules.systemRefusal

/// <summary>
/// A refusal that names another call than the declared one breaks the rule on the refusal.
/// </summary>
[<Fact>]
let ``a system that names another call than the declared one is refused by the rule on the refusal`` () =
    refusesOver windowsLike (refusalNamesAnotherCall windowsLike) Rules.systemRefusal

/// <summary>
/// An absence told by another name than the declared one breaks the rule on absence.
/// </summary>
[<Fact>]
let ``a system that names another library than the declared one is refused by the rule on absence`` () =
    refusesOver windowsLike (namesAnotherLibrary windowsLike) Rules.systemAbsent

/// <summary>
/// A subject whose latency is told in frames for one cover and in seconds for the others meets the rule on latency.
/// </summary>
[<Fact>]
let ``a subject whose covers are told in different units meets the rule on latency`` () =
    let mixed = { model with Name = "the model with a buffer in frames and the rest in seconds"; Shapes = [ ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInSeconds Covers.Device; ReportedInSeconds Covers.Stream ]; MayReportNothing ] }
    same [] (Contract.failures mixed)
    refusesOver mixed (omitsADeclaredCover { mixed with Shapes = [ ReportsLatencyOf [ ReportedInFrames Covers.Buffer; ReportedInSeconds Covers.Device; ReportedInSeconds Covers.SafetyOffset ] ] }) Rules.latencyReported

let private onceStarted =
    latencyKnownOnceStarted
        { model with
            Name = "the model whose stream exists only once started"
            Shapes = [ ReportsLatencyOf [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]; MayReportNothing; LatencyOnceStarted ] }

/// <summary>
/// A subject that declares its latency is known only once started is asked the rule on latency after a start, and meets it.
/// </summary>
[<Fact>]
let ``a device whose latency is known once started meets the rule on latency at the declared moment`` () =
    same [] (Contract.failures onceStarted)
    same true (List.contains Rules.latencyReported (Contract.sentences onceStarted))

let private onceStartedWithoutNothing =
    { onceStarted with
        Name = "the same, that may not report nothing"
        Shapes = [ ReportsLatencyOf [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]; LatencyOnceStarted ] }

/// <summary>
/// A subject that declares its latency is known once started and answers nothing after the start is refused by the rule on latency, whether or not it may report nothing.
/// </summary>
[<Fact>]
let ``a device that declares its latency known once started and answers nothing after the start is refused by the rule on latency`` () =
    refusesOver onceStarted (latencyNeverKnown onceStarted) Rules.latencyReported
    refusesOver onceStartedWithoutNothing (latencyNeverKnown onceStartedWithoutNothing) Rules.latencyReported

/// <summary>
/// A subject whose latency is known only once started and that does not declare it is refused: the rule reads it before any start.
/// </summary>
[<Fact>]
let ``a device whose latency is known only once started and that does not declare it is refused by the rule on latency`` () =
    let undeclared = { onceStarted with Name = "the same, with nothing declared of the moment"; Shapes = [ ReportsLatencyOf [ ReportedInSeconds Covers.Buffer; ReportedInSeconds Covers.Device ]; MayReportNothing ] }
    refusesOver onceStarted undeclared Rules.latencyReported

/// <summary>
/// A device that says its latency is not reported after the start, where it declared the figures, is refused too.
/// </summary>
[<Fact>]
let ``a device whose latency is not reported after the start is refused by the rule on latency`` () =
    refusesOver onceStarted (latencyDropped onceStarted) Rules.latencyReported
