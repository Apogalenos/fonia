module Fonia.Engine.Tests.ModalBodyBusTests

open Xunit
open Fonia.Engine
open Fonia.Kernels
open Fonia.Patch
open Fonia.Primitives
open Fonia.Synth
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport

let private total = 30000
let private bodyBus = 20
let private bareVoice = 21
let private secondBareVoice = 22
let private voiceWithBody = 23

let private resonances =
    [ { ModeSpecification.ResonanceFrequency = 180.0f; ResonanceDecaySeconds = 0.3f; ResonanceGain = 1.0f }
      { ModeSpecification.ResonanceFrequency = 290.0f; ResonanceDecaySeconds = 0.2f; ResonanceGain = 0.6f }
      { ModeSpecification.ResonanceFrequency = 610.0f; ResonanceDecaySeconds = 0.12f; ResonanceGain = -0.4f }
      { ModeSpecification.ResonanceFrequency = 1470.0f; ResonanceDecaySeconds = 0.05f; ResonanceGain = 0.2f } ]

/// <summary>
/// A patch passed through the body.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The patch with the bank of resonances after it.</returns>
let private body patch =
    Operators.sequence patch (Patch.modalBank (NodeKey.named "body") resonances)

/// <summary>
/// An engine that knows the voices, the voice with the body inside and the body as an effect.
/// </summary>
/// <param name="voices">The number of voices.</param>
/// <param name="buses">The number of buses.</param>
/// <returns>The engine.</returns>
let private engineOf voices buses =
    let made =
        Score.definitions
            48000
            [ Score.definition bareVoice 1 0.02 (voiceOf 220.0)
              Score.definition secondBareVoice 1 0.02 (voiceOf 330.0)
              Score.definition voiceWithBody 1 0.02 (voiceOf 220.0 |> body)
              Score.definition bodyBus 1 0.02 (Synth.busInput |> body) ]
        |> Result.defaultWith (fun faults -> failwith $"the definitions of the body tests did not compile: %A{faults}")

    Engine.createDelivering MixedOnly 48000 voices 0.01 made
    |> Result.defaultWith (fun refused -> failwith $"the engine of the body tests was refused: %A{refused}")
    |> Engine.withBusCapacity buses
    |> Result.defaultWith (fun refused -> failwith $"the buses of the body tests were refused: %A{refused}")

/// <summary>
/// One voice routed alone through a bus whose effect is a body gives the bits of the same voice with the body inside its patch.
/// </summary>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(83)>]
[<InlineData(127)>]
[<InlineData(4096)>]
let ``one voice through a body on a bus gives the bits of the voice with the body inside`` length =
    let inside = scheduled [ Score.at 100L<sample> (Score.start voiceWithBody 1 []) ]
    let expected, _, _ = playedIn (engineOf 4 0) inside length total
    let through = scheduled (declared "body" bodyBus :: startedInto 100L bareVoice 1 "body")
    let actual, _, _ = playedIn (engineOf 4 1) through length total
    same true (Array.exists (fun sample -> abs sample > 0.01f) expected)
    sameBits "a voice through a body on a bus against the body inside" expected actual

/// <summary>
/// Two voices through one body on a bus give the body applied to the sum of the two, rendered offline by the patch functions.
/// </summary>
/// <param name="length">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(82)>]
[<InlineData(1000)>]
[<InlineData(4096)>]
let ``two voices through one body on a bus give the body of their sum rendered offline`` length =
    let expected = offline total (voiceOf 220.0 |> Synth.mix (voiceOf 330.0) |> body)

    let events =
        scheduled (declared "body" bodyBus :: startedInto 0L bareVoice 1 "body" @ startedInto 0L secondBareVoice 2 "body")

    let actual, _, _ = playedIn (engineOf 4 1) events length total
    sameBits "two voices through a body on a bus against the body of their sum" expected actual
