module Fonia.Device.Tests.PushSubject

open Fonia.Device
open Fonia.Device.Contract

/// <summary>
/// The frames of the block of an index for a device that chooses its blocks between a least and a most: the least, the most and a length between them in turn.
/// </summary>
/// <param name="least">The fewest frames of a block.</param>
/// <param name="most">The most frames of a block.</param>
/// <param name="index">The block's place in the run, from zero.</param>
/// <returns>The frames.</returns>
let private lengthOf least most index =
    match index % 3 with
    | 0 -> least
    | 1 -> most
    | _ -> (least + most) / 2

/// <summary>
/// The blocks a device chooses for a plan: one for each block of the plan that is not empty, of its own length, and the plan's negative lengths as they are.
/// </summary>
/// <param name="least">The fewest frames of a block.</param>
/// <param name="most">The most frames of a block.</param>
/// <param name="blocks">The plan's blocks.</param>
/// <returns>The blocks.</returns>
let private chosen least most blocks =
    blocks
    |> List.filter (fun frames -> frames <> 0)
    |> List.mapi (fun index frames ->
        match frames < 0 with
        | true -> frames
        | false -> lengthOf least most index)

/// <summary>
/// A subject that is the simulated device driven on the caller's thread with blocks of its own choosing, and declares how it sizes them.
/// </summary>
/// <param name="name">The subject's name.</param>
/// <param name="shape">The shape that says how it sizes its blocks.</param>
/// <param name="least">The fewest frames of a block.</param>
/// <param name="most">The most frames of a block.</param>
/// <returns>The subject.</returns>
let private over name shape least most =
    { SimulatedSubject.subject with
        Name = name
        Period = most
        Shapes = [ shape ]
        Open = fun plan request -> SimulatedSubject.subject.Open { plan with Blocks = chosen least most plan.Blocks } request }

let period = over "a push device with a period of 480 frames" (OwnPeriod 480) 480 480

let burst = over "a push device with a burst of 200 to 480 frames" (OwnBurst(200, 480)) 200 480

let range =
    { SimulatedSubject.subject with
        Name = "a device whose system offers every rate up to a bound"
        Shapes = [ OffersRatesUpTo ] }

let opening =
    { SimulatedSubject.subject with
        Name = "a device that offers what its open stream was granted"
        Shapes = [ OffersWhatItOpens ]
        Open =
            fun plan request ->
                SimulatedSubject.subject.Open plan request
                |> Result.map (fun rig ->
                    let device = rig.Device

                    { rig with
                        Device =
                            { new IDevice with
                                /// <summary>The offer of the open stream: the grant.</summary>
                                member _.Offered = Streams.streamOffer device.Granted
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
