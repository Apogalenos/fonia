module Fonia.Device.Tests.BrokenSubjects

open System
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract

/// <summary>
/// A device that answers as the rig's device does, except where the three functions say otherwise.
/// </summary>
/// <param name="rig">The rig whose device is wrapped.</param>
/// <param name="start">What a start does, given the rig and the source.</param>
/// <param name="stop">What a stop does, given the rig.</param>
/// <param name="state">What the state is, given the rig.</param>
/// <returns>The wrapping device.</returns>
let private devised rig start stop state =
    { new IDevice with
        /// <summary>What the wrapped device offers.</summary>
        member _.Offered = rig.Device.Offered
        /// <summary>What the wrapped device was granted.</summary>
        member _.Granted = rig.Device.Granted
        /// <summary>The state, as the function says.</summary>
        /// <returns>The state.</returns>
        member _.State() = state rig
        /// <summary>The start, as the function says.</summary>
        /// <param name="source">Where the frames come from.</param>
        /// <returns>Unit, or the fault.</returns>
        member _.Start source = start rig source
        /// <summary>The stop, as the function says.</summary>
        /// <returns>Unit, or the fault.</returns>
        member _.Stop() = stop rig
        /// <summary>The wrapped device's events.</summary>
        /// <returns>The events.</returns>
        member _.TakeEvents() = rig.Device.TakeEvents()
        /// <summary>What the device holds of the sound it was handed.</summary>
        /// <returns>The reading.</returns>
        member _.Ahead() = rig.Device.Ahead()
        /// <summary>The platform's means to run a thread ahead of others.</summary>
        /// <param name="frames">The frames of a turn.</param>
        /// <returns>The means.</returns>
        member _.Urgency frames = rig.Device.Urgency frames
        /// <summary>The wrapped device's latency.</summary>
        /// <returns>The answer.</returns>
        member _.Latency() = rig.Device.Latency() }

/// <summary>
/// A subject whose device is wrapped by three functions over the good device.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="start">What a start does.</param>
/// <param name="stop">What a stop does.</param>
/// <param name="state">What the state is.</param>
/// <returns>The subject with the fault.</returns>
let private withDevice good start stop state =
    { good with Open = fun plan request -> good.Open plan request |> Result.map (fun rig -> { rig with Device = devised rig start stop state }) }

/// <summary>
/// The rig's own start.
/// </summary>
/// <param name="rig">The rig.</param>
/// <param name="source">Where the frames come from.</param>
/// <returns>Unit, or the fault.</returns>
let private starts rig source = rig.Device.Start source

/// <summary>
/// The rig's own stop.
/// </summary>
/// <param name="rig">The rig.</param>
/// <returns>Unit, or the fault.</returns>
let private stops rig = rig.Device.Stop()

/// <summary>
/// The rig's own state.
/// </summary>
/// <param name="rig">The rig.</param>
/// <returns>The state.</returns>
let private states rig = rig.Device.State()

/// <summary>
/// A subject whose bytes heard are changed by a function.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="change">What the bytes become.</param>
/// <returns>The subject with the fault.</returns>
let private hearing good change =
    { good with Open = fun plan request -> good.Open plan request |> Result.map (fun rig -> { rig with Heard = fun () -> change (rig.Heard()) }) }

/// <summary>
/// A device that lets a second start through.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let startsTwice good =
    withDevice good (fun rig source -> match starts rig source with Error AlreadyStarted -> Ok() | other -> other) stops states

/// <summary>
/// A device that lets a stop through before any start, and a second stop.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let stopsWithoutStart good =
    withDevice good starts (fun rig -> match stops rig with Error NotStarted -> Ok() | other -> other) states

/// <summary>
/// A device that never says it is gone.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let goneIsHidden good =
    withDevice good (fun rig source -> match starts rig source with Error DeviceGone -> Ok() | other -> other) stops (fun rig -> match states rig with Gone -> Stopped | other -> other)

/// <summary>
/// A device whose stop forgets that the device went away during the run.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let stopForgetsGone good =
    withDevice good starts (fun rig -> match stops rig with Error DeviceGone -> Ok() | other -> other) states

/// <summary>
/// A system that answers a refused format by saying the device is gone.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let refusalIsGone good =
    { good with Open = fun plan request -> match good.Open plan request with Error(FormatRefused _) -> Error DeviceGone | other -> other }

/// <summary>
/// A system that takes a block of negative length for one of none.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let negativeBlockAccepted good =
    { good with Open = fun plan request -> good.Open { plan with Blocks = List.map (max 0) plan.Blocks } request }

/// <summary>
/// A device that was granted another rate than the pure grant gives.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let grantIsAnother good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                member _.Offered = device.Offered
                                /// <summary>A grant with another rate.</summary>
                                member _.Granted = { device.Granted with GrantedRate = device.Granted.GrantedRate + 1 }
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = device.State()
                                /// <summary>The start.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = device.Start source
                                /// <summary>The stop.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = device.Stop()
                                /// <summary>The events.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() = device.TakeEvents()
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = device.Urgency frames
                                /// <summary>The latency.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = device.Latency() } }) }

/// <summary>
/// A backend whose callback is called once more after the stop and reaches the source.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let callsAfterStop good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let kept = ref None
                    let channels = rig.Device.Granted.GrantedChannels

                    { rig with
                        Device =
                            devised
                                rig
                                (fun inner source ->
                                    kept.Value <- Some source
                                    starts inner source)
                                stops
                                states
                        Late =
                            fun () ->
                                match kept.Value with
                                | Some source -> source.Fill(Span<float32>(Array.zeroCreate<float32> channels)) |> ignore
                                | None -> () }) }

/// <summary>
/// A system whose padding is not silence: every zero byte it handed becomes a one.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let paddingIsNoise good =
    hearing good (Array.map (fun byte -> if byte = 0uy then 1uy else byte))

/// <summary>
/// A system that swaps the first two bytes it handed.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let bytesAreSwapped good =
    hearing good (fun bytes ->
        match bytes with
        | [||] -> bytes
        | _ when bytes[0] = bytes[1] -> Array.append [| bytes[0] + 1uy |] bytes[1..]
        | _ -> Array.append [| bytes[1]; bytes[0] |] bytes[2..])

/// <summary>
/// A device that begins again at the start of the stream when it is started a second time: what it heard in its second run is a copy of its first.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let restartsTheStream good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let firstRun = ref None
                    let stopped = ref 0

                    { rig with
                        Device =
                            devised
                                rig
                                starts
                                (fun inner ->
                                    let result = stops inner
                                    stopped.Value <- stopped.Value + 1
                                    match stopped.Value with
                                    | 1 -> firstRun.Value <- Some(rig.Heard())
                                    | _ -> ()
                                    result)
                                states
                        Heard =
                            fun () ->
                                match firstRun.Value, stopped.Value with
                                | Some first, count when count > 1 -> Array.append first first
                                | _ -> rig.Heard() }) }

/// <summary>
/// A backend that calls the source twice for each block and keeps the second answer.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let callsSourceTwice good =
    withDevice
        good
        (fun rig source ->
            starts
                rig
                { new IFrameSource with
                    /// <summary>Asks the source twice.</summary>
                    /// <param name="target">The span lent.</param>
                    /// <returns>The second answer.</returns>
                    member _.Fill target =
                        source.Fill target |> ignore
                        source.Fill target })
        stops
        states

let private sink = ref [||]

/// <summary>
/// A backend whose callback does nothing, as a subject that has a callback to count.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with a callback that does nothing.</returns>
let hasQuietCallback good =
    { good with Open = fun plan request -> good.Open plan request |> Result.map (fun rig -> { rig with Callback = Some ignore }) }

/// <summary>
/// A backend whose callback allocates a small array at each call.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let callbackAllocates good =
    { good with Open = fun plan request -> good.Open plan request |> Result.map (fun rig -> { rig with Callback = Some(fun frames -> sink.Value <- Array.zeroCreate<byte> (64 + frames)) }) }

/// <summary>
/// A subject whose device answers as the good one does, except where the four functions say otherwise.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="start">What a start does, given the good device's answer.</param>
/// <param name="state">What the state is, given the good device's.</param>
/// <param name="events">What the events are, given the good device's.</param>
/// <param name="latency">What the latency is, given the good device's.</param>
/// <returns>The subject with the fault.</returns>
let private retold good start state events latency =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                member _.Offered = device.Offered
                                /// <summary>The grant.</summary>
                                member _.Granted = device.Granted
                                /// <summary>The state, retold.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = state (device.State())
                                /// <summary>The start, retold.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = start (device.Start source)
                                /// <summary>The stop.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = device.Stop()
                                /// <summary>The events, retold.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() = events (device.TakeEvents())
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = device.Urgency frames
                                /// <summary>The latency, retold.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = latency (device.Latency()) } }) }

/// <summary>
/// A system whose refusal is reported as a device gone.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let refusalLosesItsStatus good =
    retold good (function Error(SystemRefused _) -> Error DeviceGone | other -> other) id id id

/// <summary>
/// A system whose absent interface is reported as a refusal with a status.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let absenceIsRefusal good =
    { good with Open = fun plan request -> match good.Open plan request with Error(SystemAbsent _) -> Error(SystemRefused { Call = "dlopen"; Code = 0 }) | other -> other }

/// <summary>
/// A device that reports Started while it waits for the gesture.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let waitingIsStarted good =
    retold good id (function WaitingForGesture -> Started | other -> other) id id

/// <summary>
/// A device that says its latency is not reported when it should say it is not yet known.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let unknownIsNotReported good =
    retold good id id id (function LatencyNotYetKnown -> LatencyNotReported | other -> other)

/// <summary>
/// A device that never reports the latency of its system.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let latencyDropped good =
    retold good id id id (fun _ -> LatencyNotReported)

/// <summary>
/// A device whose events come newest first.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let eventsNewestFirst good =
    retold good id id List.rev id

/// <summary>
/// A device that delivers each event again at the next taking.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let eventsRepeat good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let kept = ref []
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                member _.Offered = device.Offered
                                /// <summary>The grant.</summary>
                                member _.Granted = device.Granted
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = device.State()
                                /// <summary>The start.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = device.Start source
                                /// <summary>The stop.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = device.Stop()
                                /// <summary>Every event taken so far, again.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() =
                                    kept.Value <- kept.Value @ device.TakeEvents()
                                    kept.Value
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = device.Urgency frames
                                /// <summary>The latency.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = device.Latency() } }) }

/// <summary>
/// A device that reports an interruption as Started.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let interruptionIsHidden good =
    retold good id (function Interrupted -> Started | other -> other) id id

/// <summary>
/// A device whose fault of the source is not an event and whose state forgets it.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let sourceFaultIsHidden good =
    retold good id (function Faulted _ -> Stopped | other -> other) (List.filter (function CallbackFaulted _ -> false | _ -> true)) id

/// <summary>
/// A subject whose device is a good one, except that what it was granted is told by a function of the request and the good grant.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="grant">What the grant becomes, given the request and the good grant.</param>
/// <returns>The subject with the fault.</returns>
let private granting good grant =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                member _.Offered = device.Offered
                                /// <summary>The grant, told again.</summary>
                                member _.Granted = grant request device.Granted
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = device.State()
                                /// <summary>The start.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = device.Start source
                                /// <summary>The stop.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = device.Stop()
                                /// <summary>The events.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() = device.TakeEvents()
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = device.Urgency frames
                                /// <summary>The latency.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = device.Latency() } }) }

/// <summary>
/// The encoding a request asked for, or the grant's own when it asked for none.
/// </summary>
/// <param name="request">The request.</param>
/// <param name="granted">The grant.</param>
/// <returns>The encoding.</returns>
let private askedOr request granted =
    match request.AskedEncoding with
    | EncodingOf encoding -> encoding
    | EncodingAutomatic -> granted.GrantedEncoding

/// <summary>
/// A subject that declares it can offer 16 bits and then refuses a request for 16 bits that the system accepts.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let claimsThenRefuses good =
    { good with
        Open =
            fun plan request ->
                let claimed =
                    plan.Acceptance = AcceptsFormat
                    && request.AskedEncoding = EncodingOf Integer16
                    && List.contains Integer16 plan.Offer.EncodingsOffered

                match claimed with
                | true -> Error(FormatRefused(Request.grant request plan.Offer))
                | false -> good.Open plan request }

/// <summary>
/// A subject that grants the encoding that was asked for although its offer does not hold it.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let grantsWhatItDidNotDeclare good =
    granting good (fun request granted -> { granted with GrantedEncoding = askedOr request granted })

/// <summary>
/// A subject whose refusal of a format tells a grant with an encoding its offer does not hold.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let refusesWithAnotherGrant good =
    { good with
        Open =
            fun plan request ->
                match good.Open plan request with
                | Error(FormatRefused refused) -> Error(FormatRefused { refused with GrantedEncoding = askedOr request refused })
                | other -> other }

/// <summary>
/// A device that tells a latency it was given in one unit in the other, with the same numbers' worth at 48 000 hertz.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="convert">What a figure's amount becomes.</param>
/// <returns>The subject with the fault.</returns>
let private latencyInAnotherUnit good convert =
    let changed answer =
        match answer with
        | LatencyReported latency ->
            Latency.figures latency
            |> List.map (fun figure -> { figure with Amount = convert figure.Amount })
            |> Latency.create
            |> function
                | Ok converted -> LatencyReported converted
                | Error _ -> LatencyNotReported
        | LatencyNotReported -> LatencyNotReported
        | LatencyNotYetKnown -> LatencyNotYetKnown

    retold good id id id changed

/// <summary>
/// A device that reports its figures in frames as seconds.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let framesToldAsSeconds good =
    latencyInAnotherUnit good (function
        | InFrames frames -> InSeconds(float frames / 48000.0)
        | InSeconds seconds -> InSeconds seconds)

/// <summary>
/// A device that reports its figures in seconds as frames.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let secondsToldAsFrames good =
    latencyInAnotherUnit good (function
        | InSeconds seconds -> InFrames(int (round (seconds * 48000.0)))
        | InFrames frames -> InFrames frames)

/// <summary>
/// A device that records the length of every block it asks of its source and whose system loses the second block.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let dropsAPeriod good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let recorded = ref []
                    let width = int (Frames.byteCount rig.Device.Granted 1)
                    let channels = rig.Device.Granted.GrantedChannels

                    let device =
                        devised
                            rig
                            (fun inner source ->
                                starts
                                    inner
                                    { new IFrameSource with
                                        /// <summary>Fills from the source and records the block's length in frames when the span is not empty.</summary>
                                        /// <param name="target">The span lent.</param>
                                        /// <returns>The frames given.</returns>
                                        member _.Fill target =
                                            let given = source.Fill target

                                            match target.Length with
                                            | 0 -> ()
                                            | _ -> recorded.Value <- recorded.Value @ [ target.Length / channels ]

                                            given })
                            stops
                            states

                    let heard () =
                        let bytes = rig.Heard()

                        match recorded.Value with
                        | first :: second :: _ ->
                            let from = first * width
                            let after = from + second * width

                            match Array.length bytes >= after with
                            | true -> Array.append (Array.sub bytes 0 from) (Array.sub bytes after (Array.length bytes - after))
                            | false -> bytes
                        | _ -> bytes

                    { rig with Device = device; Heard = heard }) }

/// <summary>
/// A device that hands the last block of its first run once more when it is started again.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let repeatsABurstOnRestart good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let recorded = ref []
                    let stopped = ref 0
                    let firstLength = ref None
                    let lastFrames = ref 0
                    let width = int (Frames.byteCount rig.Device.Granted 1)
                    let channels = rig.Device.Granted.GrantedChannels

                    let device =
                        devised
                            rig
                            (fun inner source ->
                                starts
                                    inner
                                    { new IFrameSource with
                                        /// <summary>Fills from the source and records the block's length in frames when the span is not empty.</summary>
                                        /// <param name="target">The span lent.</param>
                                        /// <returns>The frames given.</returns>
                                        member _.Fill target =
                                            let given = source.Fill target

                                            match target.Length with
                                            | 0 -> ()
                                            | _ -> recorded.Value <- recorded.Value @ [ target.Length / channels ]

                                            given })
                            (fun inner ->
                                let result = stops inner
                                stopped.Value <- stopped.Value + 1

                                match stopped.Value with
                                | 1 ->
                                    firstLength.Value <- Some(Array.length (rig.Heard()))
                                    lastFrames.Value <- recorded.Value |> List.tryLast |> Option.defaultValue 0
                                | _ -> ()

                                result)
                            states

                    let heard () =
                        let bytes = rig.Heard()

                        match stopped.Value, firstLength.Value with
                        | count, Some length when count > 1 && length >= lastFrames.Value * width ->
                            let block = lastFrames.Value * width
                            let burst = Array.sub bytes (length - block) block
                            let first = Array.sub bytes 0 length
                            let rest = Array.sub bytes length (Array.length bytes - length)
                            Array.append first (Array.append burst rest)
                        | _ -> bytes

                    { rig with Device = device; Heard = heard }) }

/// <summary>
/// A device that keeps a block lent to it and uses it again in place of lending a new one.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let keepsALentBlock good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let calls = ref 0
                    let kept = ref (Array.empty<float32>)
                    let channels = rig.Device.Granted.GrantedChannels

                    let device =
                        devised
                            rig
                            (fun inner source ->
                                starts
                                    inner
                                    { new IFrameSource with
                                        /// <summary>Fills from the source on odd calls and repeats the kept block on even ones.</summary>
                                        /// <param name="target">The span lent.</param>
                                        /// <returns>The frames given.</returns>
                                        member _.Fill target =
                                            calls.Value <- calls.Value + 1

                                            match calls.Value % 2 with
                                            | 1 ->
                                                let given = source.Fill target
                                                kept.Value <- target.Slice(0, given * channels).ToArray()
                                                given
                                            | _ ->
                                                let frames = min (Array.length kept.Value / channels) (target.Length / channels)
                                                Span<float32>(kept.Value, 0, frames * channels).CopyTo target
                                                frames })
                            stops
                            states

                    { rig with Device = device }) }

/// <summary>
/// A device whose writer hands one more block to the system after the stop without asking its source.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let writesAfterStop good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let late = ref false
                    let width = int (Frames.byteCount rig.Device.Granted 1)

                    { rig with
                        Late =
                            fun () ->
                                late.Value <- true
                                rig.Late()
                        Heard =
                            fun () ->
                                let bytes = rig.Heard()

                                match late.Value with
                                | true -> Array.append bytes (Array.create (4 * width) 85uy)
                                | false -> bytes }) }

/// <summary>
/// A device whose offer is every rate up to a bound but which grants only its own rate.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let grantsOnlyItsOwnRate good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    match request.AskedRate with
                    | RateOf asked when asked <> device.Offered.NaturalRate ->
                        { rig with
                            Device =
                                { new IDevice with
                                    /// <summary>What the device offers.</summary>
                                    member _.Offered = device.Offered
                                    /// <summary>The grant, at the device's own rate with the asked rate refused.</summary>
                                    member _.Granted =
                                        { device.Granted with
                                            GrantedRate = device.Offered.NaturalRate
                                            RateDifference = Some(RateNotOffered asked) }
                                    /// <summary>The state.</summary>
                                    /// <returns>The state.</returns>
                                    member _.State() = device.State()
                                    /// <summary>The start.</summary>
                                    /// <param name="source">Where the frames come from.</param>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Start source = device.Start source
                                    /// <summary>The stop.</summary>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Stop() = device.Stop()
                                    /// <summary>The events.</summary>
                                    /// <returns>The events.</returns>
                                    member _.TakeEvents() = device.TakeEvents()
                                    /// <summary>What the device holds of the sound it was handed.</summary>
                                    /// <returns>The reading.</returns>
                                    member _.Ahead() = device.Ahead()
                                    /// <summary>The platform's means to run a thread ahead of others.</summary>
                                    /// <param name="frames">The frames of a turn.</param>
                                    /// <returns>The means.</returns>
                                    member _.Urgency frames = device.Urgency frames
                                    /// <summary>The latency.</summary>
                                    /// <returns>The answer.</returns>
                                    member _.Latency() = device.Latency() } }
                    | RateAutomatic
                    | RateOf _ -> rig) }

/// <summary>
/// A device whose system offers every rate up to a bound but whose port says it offers one.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let reportsOneRateOfARange good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>The device's offer with only its natural rate.</summary>
                                member _.Offered = { device.Offered with RatesOffered = OnlyRate device.Offered.NaturalRate }
                                /// <summary>The grant.</summary>
                                member _.Granted = device.Granted
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = device.State()
                                /// <summary>The start.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = device.Start source
                                /// <summary>The stop.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = device.Stop()
                                /// <summary>The events.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() = device.TakeEvents()
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = device.Ahead()
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency frames = device.Urgency frames
                                /// <summary>The latency.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() = device.Latency() } }) }

/// <summary>
/// A subject whose latency is told with the figures a function makes of the good device's.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <param name="remake">What the figures become.</param>
/// <returns>The subject with the fault.</returns>
let private latencyWithFigures good remake =
    retold good id id id (fun answer ->
        match answer with
        | LatencyReported latency ->
            match Latency.create (remake (Latency.figures latency)) with
            | Ok made -> LatencyReported made
            | Error _ -> LatencyNotReported
        | LatencyNotReported -> LatencyNotReported
        | LatencyNotYetKnown -> LatencyNotYetKnown)

/// <summary>
/// A device that leaves out the safety offset the subject declares it reports.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let omitsADeclaredCover good =
    latencyWithFigures good (List.filter (fun figure -> figure.Covers <> SafetyOffset))

/// <summary>
/// A device that reports a stream figure the subject does not declare.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let reportsAnUndeclaredCover good =
    latencyWithFigures good (fun figures -> figures @ [ { Covers = Stream; Amount = InFrames 700 } ])

/// <summary>
/// A system whose absent interface is told by the name of another library than the one looked for.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let namesAnotherLibrary good =
    { good with Open = fun plan request -> match good.Open plan request with Error(SystemAbsent name) -> Error(SystemAbsent(name + ".other")) | other -> other }

/// <summary>
/// A system that tells a refusal with the right code and another call's name.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let refusalNamesAnotherCall good =
    retold good (function Error(SystemRefused status) -> Error(SystemRefused { status with Call = status.Call + "Ex" }) | other -> other) id id id

/// <summary>
/// A device that has no stream to ask before it is started: its latency is not yet known until a start has succeeded, and after the start it is the good device's, until the stop.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject, which is not faulty: it is right for a system whose stream exists only once started.</returns>
let latencyKnownOnceStarted good =
    { good with
        Open =
            fun plan request ->
                good.Open plan request
                |> Result.map (fun rig ->
                    let running = ref false

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>What the device offers.</summary>
                                member _.Offered = rig.Device.Offered
                                /// <summary>The grant.</summary>
                                member _.Granted = rig.Device.Granted
                                /// <summary>The state.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = rig.Device.State()
                                /// <summary>The start, noted when it succeeds.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source =
                                    let answer = rig.Device.Start source
                                    running.Value <- Result.isOk answer
                                    answer
                                /// <summary>The stop, which ends the knowledge.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() =
                                    running.Value <- false
                                    rig.Device.Stop()
                                /// <summary>The events.</summary>
                                /// <returns>The events.</returns>
                                member _.TakeEvents() = rig.Device.TakeEvents()
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() = PlaysAsAsked
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency _ = Urgency.none
                                /// <summary>The latency: not yet known before a start, the good device's after.</summary>
                                /// <returns>The answer.</returns>
                                member _.Latency() =
                                    match running.Value with
                                    | true -> rig.Device.Latency()
                                    | false -> LatencyNotYetKnown } })
    }

/// <summary>
/// A device whose latency is never known, whether or not it has been started.
/// </summary>
/// <param name="good">The subject that is right.</param>
/// <returns>The subject with the fault.</returns>
let latencyNeverKnown good =
    retold good id id id (fun _ -> LatencyNotYetKnown)
