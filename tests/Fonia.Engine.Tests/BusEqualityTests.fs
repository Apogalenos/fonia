module Fonia.Engine.Tests.BusEqualityTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Synth
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport

let private total = 30000

/// <summary>
/// One voice started and routed at one sample to a bus whose effect is the first effect gives the bits of the same voice with that effect inside its patch, at every length of call.
/// </summary>
/// <remarks>
/// The sum into the bus is positive zero plus the voice's sample, which is the sample; the level of a bus and of an instance that was never released is one and is not applied; the effect's delay lines start as zeros in both. The reference is the engine's own render of the definition that holds the effect inside, whose own equality with the patch functions is the engine's older tests'. Neither instance is released, so the echo rings to the end of the render in both.
/// </remarks>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(81)>]
[<InlineData(82)>]
[<InlineData(83)>]
[<InlineData(127)>]
[<InlineData(1000)>]
[<InlineData(4096)>]
let ``one voice routed alone through a bus gives the bits of the voice with the echo inside its patch`` length =
    let inside =
        scheduled [ Score.at 100L<sample> (Score.start echoedVoiceId 1 []) ]

    let expected, _, _ = playedIn (busEngineOf MixedOnly 4 0) inside length total

    let through =
        scheduled (declared "verb" echoBusId :: startedInto 100L voiceId 1 "verb")

    let actual, entries, _ = playedIn (busEngineOf MixedOnly 4 1) through length total

    same true (entries |> List.forall (function | Applied _ -> true | _ -> false))
    same true (Array.exists (fun sample -> abs sample > 0.01f) expected)
    sameBits "echo through a bus against echo inside" expected actual

/// <summary>
/// The same with the effect of the frozen oracle's workload: an echo and a reverberation with six delay lines, whose inner block is 82 samples.
/// </summary>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(83)>]
[<InlineData(4096)>]
let ``one voice routed alone through a bus gives the bits of the voice with the echo and the reverberation inside`` length =
    let inside =
        scheduled [ Score.at 100L<sample> (Score.start echoverbedVoiceId 1 []) ]

    let expected, _, _ = playedIn (busEngineOf MixedOnly 4 0) inside length total

    let through =
        scheduled (declared "hall" echoverbBusId :: startedInto 100L voiceId 1 "hall")

    let actual, _, _ = playedIn (busEngineOf MixedOnly 4 1) through length total
    sameBits "echo and reverberation through a bus against inside" expected actual

/// <summary>
/// Two voices through one bus give the effect applied to the sum of the two, rendered offline by the patch functions.
/// </summary>
/// <remarks>
/// Both start at sample zero, so that their clocks are the offline patch's; the offline sum is the patch operator for addition, in float32, which is the engine's sum from positive zero in the order of mixing (zero plus the first, plus the second).
/// </remarks>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(82)>]
[<InlineData(1000)>]
[<InlineData(4096)>]
let ``two voices routed through one bus give the effect of their sum rendered offline`` length =
    let expected = offline total (voiceOf 220.0 |> Synth.mix (voiceOf 330.0) |> echoverbEffect)

    let events =
        scheduled (declared "hall" echoverbBusId :: startedInto 0L voiceId 1 "hall" @ startedInto 0L secondVoiceId 2 "hall")

    let actual, _, _ = playedIn (busEngineOf MixedOnly 4 1) events length total
    sameBits "two voices through a bus against the effect of their sum" expected actual

/// <summary>
/// A bus that delivers to a bus gives the bits of the two effects one after the other inside the voice: the later declared is evaluated first and its output is the sum of the other.
/// </summary>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(83)>]
[<InlineData(4096)>]
let ``a bus feeding a bus gives the bits of the effects one after the other`` length =
    let expected = offline total (voiceOf 220.0 |> echoEffect |> reverbEffect)

    let events =
        [ declared "outer" reverbBusId
          Score.at 0L<sample> (Score.declareBus "inner" echoBusId (Bus(BusName "outer"))) ]
        @ startedInto 0L voiceId 1 "inner"
        |> scheduled

    let actual, _, _ = playedIn (busEngineOf MixedOnly 4 2) events length total
    sameBits "bus into bus against the effects one after the other" expected actual

/// <summary>
/// A voice that is not routed and a voice that is sound together: the bed is the dry voice, then the bus's output added to it.
/// </summary>
/// <remarks>
/// The reference adds, in float32 and in that order, the engine's render of the dry voice alone to the engine's render of the routed voice alone through its bus: the bed's sum is positive zero, the dry voice, then the bus.
/// </remarks>
[<Fact>]
let ``a dry voice and a routed voice sum in the bed in the order of the instances then the buses`` () =
    let dry, _, _ = playedIn (busEngineOf MixedOnly 4 0) (scheduled [ Score.at 0L<sample> (Score.start secondVoiceId 2 []) ]) 4096 total

    let routed, _, _ =
        playedIn (busEngineOf MixedOnly 4 1) (scheduled (declared "verb" echoBusId :: startedInto 0L voiceId 1 "verb")) 4096 total

    let both, _, _ =
        playedIn
            (busEngineOf MixedOnly 4 1)
            (scheduled (declared "verb" echoBusId :: Score.at 0L<sample> (Score.start secondVoiceId 2 []) :: startedInto 0L voiceId 1 "verb"))
            4096
            total

    let expected = Array.map2 (fun first second -> 0.0f + first + second) dry routed
    sameBits "the bed of a dry voice and a routed one" expected both

/// <summary>
/// A voice that outputs minus zero and plus zero gives plus zero in the bus's sum and in the voice with the effect inside: the two renders are the same bits and neither holds a minus zero.
/// </summary>
/// <remarks>
/// Pinned as a fixed case: the sum into a bus starts at positive zero, so minus zero becomes plus zero there, while the effect inside the patch sees minus zero; the bed's own sum from positive zero erases the difference at the output, which is what the equality of the other tests rests on.
/// </remarks>
[<Fact>]
let ``a voice of signed zeros gives plus zeros through a bus and inside, bit for bit`` () =
    let minusZero = Score.definition 20 1 0.02 (Synth.sine (Synth.hertz 220.0) |> Synth.gain (-0.0))
    let minusZeroEchoed = Score.definition 21 1 0.02 (Synth.sine (Synth.hertz 220.0) |> Synth.gain (-0.0) |> echoEffect)
    let busEffect = Score.definition 22 1 0.02 (Synth.busInput |> echoEffect)

    let engineWith buses =
        let made = Score.definitions 48000 [ minusZero; minusZeroEchoed; busEffect ] |> Result.defaultWith (fun faults -> failwith $"%A{faults}")

        Engine.createDelivering MixedOnly 48000 4 0.01 made
        |> Result.defaultWith (fun refused -> failwith $"%A{refused}")
        |> Engine.withBusCapacity buses
        |> Result.defaultWith (fun refused -> failwith $"%A{refused}")

    let inside, _, _ = playedIn (engineWith 0) (scheduled [ Score.at 0L<sample> (Score.start 21 1 []) ]) 1000 4000

    let through, _, _ =
        playedIn
            (engineWith 1)
            (scheduled [ Score.at 0L<sample> (Score.declareBus "b" 22 Main); Score.at 0L<sample> (Score.start 20 1 []); Score.at 0L<sample> (Score.routeTo 1 (Bus(BusName "b"))) ])
            1000
            4000

    sameBits "minus zero through a bus and inside" inside through
    same false (Array.exists (fun sample -> BitConverter.SingleToUInt32Bits sample = 0x80000000u) inside)
    same false (Array.exists (fun sample -> BitConverter.SingleToUInt32Bits sample = 0x80000000u) through)

/// <summary>
/// The tail of a bus rings on after the last voice that fed it is released and removed, and ends exactly when the bus is removed and its fade is over.
/// </summary>
/// <remarks>
/// The voice is released at 4000 and removed at 4000 plus the release of its definition, 960 samples; the bus is removed at 20000 and fades over 960 samples. Before the removal the output after the voice's own removal is not zero; after the bus's removal sample every sample is positive zero.
/// </remarks>
[<Fact>]
let ``a bus rings on after its last voice is gone and ends at its own removal`` () =
    let events =
        scheduled (
            declared "verb" echoverbBusId
            :: startedInto 0L voiceId 1 "verb"
            @ [ Score.at 4000L<sample> (Score.release 1); Score.at 20000L<sample> (Score.removeBus "verb") ]
        )

    let heard, entries, ended = playedIn (busEngineOf MixedOnly 4 1) events 1000 40000

    same true (entries |> List.forall (function | Applied _ -> true | _ -> false))
    same true (heard[5000..19999] |> Array.exists (fun sample -> sample <> 0.0f))
    same true (heard[20000..20959] |> Array.exists (fun sample -> sample <> 0.0f))
    same true (heard[20960..] |> Array.forall (fun sample -> BitConverter.SingleToUInt32Bits sample = 0u))
    same 0 (List.length (Engine.buses ended))
