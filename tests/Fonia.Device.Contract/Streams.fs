module Fonia.Device.Contract.Streams

open System
open System.Threading
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or built by another path.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let encodings =
    [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ]

let offer =
    {
        RatesOffered = OnlyRate 48000
        NaturalRate = 48000
        ChannelsOffered = 2
        NaturalChannels = 2
        EncodingsOffered = encodings
        NaturalEncoding = FloatingPoint32
    }

/// <summary>
/// Whether a subject declares a shape.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="subject">The subject.</param>
/// <returns>True when the subject declares it.</returns>
let declares shape subject = List.contains shape subject.Shapes

/// <summary>
/// The destination a subject's system offers: the contract's rate, as one rate or as every rate up to it as the subject declares, the contract's channels, and the encodings the subject declares.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The destination.</returns>
let offerOf subject =
    let rates =
        match declares OffersRatesUpTo subject with
        | true -> RatesUpTo 48000
        | false -> OnlyRate 48000

    match subject.Encodings with
    | natural :: _ -> { offer with RatesOffered = rates; EncodingsOffered = subject.Encodings; NaturalEncoding = natural }
    | [] -> raise (Sdk.XunitException $"{subject.Name} declares no encoding it can offer")

/// <summary>
/// The blocking a shape declares, when it declares one.
/// </summary>
/// <param name="shape">The shape.</param>
/// <returns>The blocking, or nothing for a shape that says nothing of the blocks.</returns>
let private blockingOfShape shape =
    match shape with
    | OwnPeriod frames -> Some(OwnBlocks(frames, frames))
    | OwnBurst(least, most) -> Some(OwnBlocks(least, most))
    | RefusesWithStatus
    | CanBeAbsent
    | WaitsForGesture
    | ReportsLatencyInFrames
    | ReportsLatencyInSeconds
    | CanBeInterrupted
    | StopsFaultingSource
    | OffersRatesUpTo
    | OffersWhatItOpens
    | RefusesStartWith _
    | AbsentWithout _
    | MayReportNothing
    | ReportsLatencyOf _
    | LatencyOnceStarted -> None

/// <summary>
/// How the length of a subject's blocks is settled.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The blocking its shapes declare: dictated when it declares none.</returns>
/// <remarks>
/// A subject that declares two ways, or a bound that is not one to the other or below one, fails the test: its declaration is not one.
/// </remarks>
let blockingOf subject =
    match List.choose blockingOfShape subject.Shapes with
    | [] -> Dictated
    | [ OwnBlocks(least, most) as own ] when least >= 1 && least <= most -> own
    | _ -> raise (Sdk.XunitException $"{subject.Name} declares more than one way to size its blocks, or bounds that are not from one frame up")

/// <summary>
/// A plan of blocks asked in turn by a system that stays, takes the format and offers what the subject declares.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="blocks">The frames of each block.</param>
/// <returns>The plan.</returns>
let planFor subject blocks =
    {
        Offer = offerOf subject
        Blocks = blocks
        Presence = Stays
        Acceptance = AcceptsFormat
        Admission = Admitted
        Reports = None
    }

/// <summary>
/// A plan of the given number of blocks for a subject that sizes its own blocks, the system taking that many before it holds the stream back.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="count">The blocks the system takes.</param>
/// <returns>The plan, whose block lengths are the least the subject declares and are only indicative.</returns>
let planOfCount subject count =
    match blockingOf subject with
    | OwnBlocks(least, _) -> planFor subject (List.replicate count least)
    | Dictated -> planFor subject (List.replicate count subject.Period)

/// <summary>
/// A request for an encoding, a number of channels and a dither, with the seed 7.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="dither">The dither.</param>
/// <returns>The request.</returns>
let requestOf encoding channels dither =
    {
        Request.automatic 7UL with
            AskedEncoding = EncodingOf encoding
            AskedChannels = ChannelsOf channels
            AskedDither = dither
    }

/// <summary>
/// A device opened over the subject's fake, or a failed test when it is refused.
/// </summary>
/// <param name="subject">The subject.</param>
/// <param name="plan">What the system does.</param>
/// <param name="request">The request for the format.</param>
/// <returns>The rig.</returns>
let opened subject plan request =
    match subject.Open plan request with
    | Ok rig -> rig
    | Error fault -> raise (Sdk.XunitException $"refused with %A{fault}")

/// <summary>
/// A source of whole frames over an array of interleaved samples, and the lengths of the spans it was lent.
/// </summary>
[<NoEquality; NoComparison>]
type Listening =
    {
        /// The source: it gives the next whole frames of the array and then nothing.
        Source: IFrameSource
        /// The length of the span lent in each call, in order.
        Lengths: unit -> int list
        /// The samples given so far, in order, whole frames.
        Given: unit -> float32[]
    }

/// <summary>
/// A source over the interleaved samples of a number of channels that gives whole frames.
/// </summary>
/// <param name="channels">The channels of each frame.</param>
/// <param name="samples">The samples, interleaved.</param>
/// <returns>The source and what it saw.</returns>
let listeningToFrames channels samples =
    let position = ref 0
    let lengths = ref []

    let source =
        { new IFrameSource with
            /// <summary>Gives the next whole frames of the array and notes the call.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                let available = min target.Length (Array.length samples - position.Value)
                let given = available - available % channels
                Span<float32>(samples, position.Value, given).CopyTo target
                position.Value <- position.Value + given
                lengths.Value <- target.Length :: lengths.Value
                given / channels }

    {
        Source = source
        Lengths = fun () -> List.rev lengths.Value
        Given = fun () -> Array.sub samples 0 position.Value
    }

/// <summary>
/// The samples of a test stream: a sine of a made-up frequency, and the extremes at the start.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let samplesOf count =
    Array.init count (fun index ->
        match index with
        | 0 -> 1.0f
        | 1 -> -1.0f
        | 2 -> 0.0f
        | _ -> float32 (0.9 * sin (0.37 * float index)))

/// <summary>
/// The bytes the format function gives for the whole stream in one block at position zero.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="samples">The samples, interleaved, the granted channels per frame.</param>
/// <returns>The bytes.</returns>
let packedOnce grant samples =
    let target =
        Array.zeroCreate<byte> (int (Frames.byteCount grant (Array.length samples / grant.GrantedChannels)))

    match Frames.pack grant 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() -> target
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// Starts a rig's device on a source and stops it, or fails the test on a fault.
/// </summary>
/// <param name="rig">The rig whose device is started and stopped.</param>
/// <param name="source">The source.</param>
let runOnce rig source =
    match rig.Device.Start source with
    | Ok() ->
        match rig.Device.Stop() with
        | Ok() -> ()
        | Error fault -> failwithf "stop refused with %A" fault
    | Error fault -> failwithf "start refused with %A" fault

/// <summary>
/// The frames of every span lent so far that was not empty, in order.
/// </summary>
/// <param name="channels">The granted channels.</param>
/// <param name="listening">What the source saw.</param>
/// <returns>The frames of each span.</returns>
let lentFrames channels listening =
    listening.Lengths() |> List.filter (fun length -> length > 0) |> List.map (fun length -> length / channels)

/// <summary>
/// The whole frames of the granted format the system has been handed so far.
/// </summary>
/// <param name="rig">The rig.</param>
/// <returns>The frames.</returns>
let heardFrames rig =
    Array.length (rig.Heard()) / int (Frames.byteCount rig.Device.Granted 1)

/// <summary>
/// Waits until a condition holds, or until nothing that the progress reading shows has changed for half a second, or for twenty seconds at the most.
/// </summary>
/// <param name="arrived">The condition.</param>
/// <param name="progress">A reading that changes whenever the device does anything.</param>
let awaitOrStall arrived progress =
    let clock = Diagnostics.Stopwatch.StartNew()

    let rec look last changedAt =
        match arrived (), clock.ElapsedMilliseconds with
        | true, _ -> ()
        | false, now when now > 20000L || now - changedAt > 500L -> ()
        | false, now ->
            Thread.Sleep 1

            match progress () = last with
            | true -> look last changedAt
            | false -> look (progress ()) now

    look (progress ()) clock.ElapsedMilliseconds

/// <summary>
/// Starts a device that sizes its own blocks, waits until the system has been handed the first blocks the source was lent, and stops it.
/// </summary>
/// <param name="rig">The rig.</param>
/// <param name="listening">What the source saw: its lent spans are the device's own blocks.</param>
/// <param name="blocks">The blocks of this run whose bytes the run waits for; the device may have asked for one more that it never handed.</param>
/// <remarks>
/// The wait counts what this run lent and what it handed, so that a block left in flight by an earlier stop does not hold a later run back. It ends when the blocks have arrived, when the device has done nothing for half a second, or after twenty seconds, and a device that does not hand the blocks it asked for is judged by what the stop leaves.
/// </remarks>
let runOwn rig listening blocks =
    let channels = rig.Device.Granted.GrantedChannels
    let lentBefore = List.length (lentFrames channels listening)
    let heardBefore = heardFrames rig

    let arrived () =
        let lent = lentFrames channels listening |> List.skip lentBefore
        List.length lent >= blocks && heardFrames rig - heardBefore >= List.sum (List.truncate blocks lent)

    match rig.Device.Start listening.Source with
    | Ok() ->
        awaitOrStall arrived (fun () -> List.length (listening.Lengths()), heardFrames rig)

        match rig.Device.Stop() with
        | Ok() -> ()
        | Error fault -> failwithf "stop refused with %A" fault
    | Error fault -> failwithf "start refused with %A" fault

/// <summary>
/// The bytes the format function gives for the stream a source gave, followed by as much silence as the system was handed beyond it.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="given">The samples the source gave, interleaved.</param>
/// <param name="frames">The frames the system was handed.</param>
/// <returns>The bytes of the whole stream packed once at position zero.</returns>
let streamPacked grant given frames =
    let channels = grant.GrantedChannels
    let wanted = max (Array.length given / channels) frames * channels
    packedOnce grant (Array.append given (Array.zeroCreate<float32> (wanted - Array.length given)))

/// <summary>
/// Fails the test unless the bytes handed are the start of the bytes expected, naming the first byte where they differ.
/// </summary>
/// <param name="expected">The bytes the stream packs to.</param>
/// <param name="actual">The bytes handed.</param>
let startsWith expected actual =
    match Array.length actual <= Array.length expected with
    | false -> Assert.Fail $"{Array.length actual} bytes were handed but the stream has only {Array.length expected}"
    | true ->
        match Array.tryFindIndex id (Array.mapi (fun index byte -> byte <> expected[index]) actual) with
        | Some index -> Assert.Fail $"the bytes handed differ from the stream's at byte {index}"
        | None -> ()

/// <summary>
/// Fails the test unless what the system was handed in a run of a device that sizes its own blocks is the stream the source gave: none lost, none repeated, in order, and no more than the one block in flight at the stop missing.
/// </summary>
/// <param name="rig">The rig.</param>
/// <param name="listening">What the source saw.</param>
/// <param name="most">The most frames the device's blocks may have.</param>
/// <param name="blocks">The blocks the run waited for.</param>
let holdsStream rig listening most blocks =
    let grant = rig.Device.Granted
    let lent = lentFrames grant.GrantedChannels listening
    let handed = heardFrames rig
    startsWith (streamPacked grant (listening.Given()) handed) (rig.Heard())
    same true (List.length lent >= blocks && handed >= List.sum (List.truncate blocks lent))
    same true (List.sum lent - handed <= most)

/// <summary>
/// What a device offers when it knows its offer only for the stream it has open: exactly the grant, as one rate, its channels and its encoding.
/// </summary>
/// <param name="grant">The grant the stream was opened for.</param>
/// <returns>The destination.</returns>
let streamOffer grant =
    {
        RatesOffered = OnlyRate grant.GrantedRate
        NaturalRate = grant.GrantedRate
        ChannelsOffered = grant.GrantedChannels
        NaturalChannels = grant.GrantedChannels
        EncodingsOffered = [ grant.GrantedEncoding ]
        NaturalEncoding = grant.GrantedEncoding
    }

/// <summary>
/// The status a shape declares the system refuses the start with, when it declares one.
/// </summary>
/// <param name="shape">The shape.</param>
/// <returns>The status, or nothing for a shape that says nothing of a refusal.</returns>
let private statusOfShape shape =
    match shape with
    | RefusesWithStatus -> Some { Call = "AudioOutputUnitStart"; Code = -10851 }
    | RefusesStartWith status -> Some status
    | CanBeAbsent
    | WaitsForGesture
    | ReportsLatencyInFrames
    | ReportsLatencyInSeconds
    | CanBeInterrupted
    | StopsFaultingSource
    | OwnPeriod _
    | OwnBurst _
    | OffersRatesUpTo
    | OffersWhatItOpens
    | AbsentWithout _
    | MayReportNothing
    | ReportsLatencyOf _
    | LatencyOnceStarted -> None

/// <summary>
/// The name of what is looked for that a shape declares may be absent, when it declares one.
/// </summary>
/// <param name="shape">The shape.</param>
/// <returns>The name, or nothing for a shape that says nothing of an absence.</returns>
let private absenceOfShape shape =
    match shape with
    | CanBeAbsent -> Some "libpulse.so.0"
    | AbsentWithout name -> Some name
    | RefusesWithStatus
    | WaitsForGesture
    | ReportsLatencyInFrames
    | ReportsLatencyInSeconds
    | CanBeInterrupted
    | StopsFaultingSource
    | OwnPeriod _
    | OwnBurst _
    | OffersRatesUpTo
    | OffersWhatItOpens
    | RefusesStartWith _
    | MayReportNothing
    | ReportsLatencyOf _
    | LatencyOnceStarted -> None

/// <summary>
/// The statuses a subject declares its system refuses the start with.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The call and the code of each.</returns>
let statusesOf subject = List.choose statusOfShape subject.Shapes

/// <summary>
/// The names a subject declares may be absent when the device is opened.
/// </summary>
/// <param name="subject">The subject.</param>
/// <returns>The names.</returns>
let absencesOf subject = List.choose absenceOfShape subject.Shapes
