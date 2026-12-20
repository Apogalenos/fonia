module Fonia.Phrase.Tests.SteeringTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

module Old = Fonia.Engine.Score

let private vibrato = Layer.named "vibrato"

let private wobble = Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>

let private swell =
    Flow.towards 4000.0<Hz>
    |> Flow.lastingBeats 2.0<beat>
    |> Flow.ease Ease.smooth

let private key = { Fonia.Engine.DefinitionKey.Id = Fonia.Engine.DefinitionId 1L; Fonia.Engine.DefinitionKey.Version = 1 }

/// <summary>
/// The typed port of the engine for a name in hertz, declared for the first definition, as a score written by hand declares it.
/// </summary>
/// <param name="name">The name of the port.</param>
/// <returns>The port.</returns>
let private hertzPort name = Fonia.Engine.Port.hertz key name

/// <summary>
/// An event written by hand at a sample.
/// </summary>
/// <param name="sample">The sample.</param>
/// <param name="event">The event.</param>
/// <returns>The timed event.</returns>
let private handAt sample event = Old.at (sample * 1L<Fonia.Primitives.sample>) event

/// <summary>
/// The cut-off swell as the older vocabulary writes it for an instance: a move from now to 4000 hertz over one second, smooth.
/// </summary>
/// <param name="instance">The instance.</param>
/// <returns>The event.</returns>
let private swellOf instance =
    Old.sendFlow (hertzPort "cutoff") instance Fonia.Engine.Layer.Base (Fonia.Flow.Flow.fromNow 4000.0<Hz> 1.0<s> Fonia.Flow.Ease.smooth)

/// <summary>
/// The vibrato as the older vocabulary writes it for an instance: the ratio of twelve cents of a sine of five hertz, named vibrato.
/// </summary>
/// <param name="instance">The instance.</param>
/// <returns>The event.</returns>
let private bendOf instance =
    let cents = Fonia.Flow.Flow.scale 12.0<cent> (Fonia.Flow.Flow.sine 5.0<Hz>)

    match Fonia.Flow.Flow.ratioIn 1200.0<cent> cents with
    | Ok ratio -> Old.sendRatio (hertzPort "pitch") instance (Fonia.Engine.LayerName "vibrato") ratio
    | Error fault -> failwithf "the octave of twelve hundred cents was refused: %A" fault

/// <summary>
/// The removal of the vibrato as the older vocabulary writes it for an instance.
/// </summary>
/// <param name="instance">The instance.</param>
/// <returns>The event.</returns>
let private removalOf instance =
    Old.removeModulation (hertzPort "pitch") instance (Fonia.Engine.LayerName "vibrato")

/// <summary>
/// The arguments of a note at its pitch, written by hand with the older vocabulary.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The one setting, pitch in hertz.</returns>
let private pitched note =
    [ "pitch", Note.frequency Tuning.standard note / 1.0<Hz> ]

/// <summary>
/// The faults of a phrase compiled at the tests' rate.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The faults, none when the phrase compiles.</returns>
let private faultsOf phrase =
    match Score.compile rate phrase with
    | Ok _ -> []
    | Error faults -> faults

let private steering =
    [ 0.0<beat>, Steer.towards Port.cutoff swell
      1.0<beat>, Steer.bend Port.pitch vibrato wobble
      3.0<beat>, Steer.unmodulate Port.pitch vibrato ]

let private held =
    [ [ A3; C4; E4 ], 4.0<beat> ]
    |> Phrase.chords organ
    |> Phrase.steer steering
    |> Phrase.tempo 120.0<bpm>

/// <summary>
/// The three approved acts on a chord held for four beats at 120 a minute lower to the events written by hand with the older vocabulary: at each act's sample, one event for every instance sounding, after the starts and before the releases.
/// </summary>
[<Fact>]
let ``the three approved acts on a held chord lower to the events written by hand`` () =
    let compiled = compiledOf held
    same [ writtenBy 1 1.0 120.0<bpm> organ ] compiled.Sounds

    let instances = [ 1; 2; 3 ]
    let notes = [ A3; C4; E4 ]

    let expected =
        [ for instance, note in List.zip instances notes -> startedAt 0 1 instance (pitched note) ]
        @ [ for instance in instances -> handAt 0 (swellOf instance) ]
        @ [ for instance in instances -> handAt 24000 (bendOf instance) ]
        @ [ for instance in instances -> handAt 72000 (removalOf instance) ]
        @ [ for instance in instances -> releasedAt 96000 instance ]

    same expected compiled.Events

/// <summary>
/// The events the lowering writes are the three the engine states: a ratio layer with the exponent of two over twelve hundred, a removal by name, and a move of the base.
/// </summary>
[<Fact>]
let ``the bend is a ratio layer of two to the power of the cents over twelve hundred and the removal is by name`` () =
    let events = (compiledOf held).Events |> List.map _.What

    let layers =
        events
        |> List.choose (fun what ->
            match what with
            | Fonia.Engine.Direct(Fonia.Engine.SendFlow(_, _, layer, Fonia.Flow.Expression.TwoToThe(_, octave), unit, _)) -> Some(layer, octave, unit)
            | Fonia.Engine.Direct _
            | Fonia.Engine.RampOver _
            | Fonia.Engine.PlacedStart _
            | Fonia.Engine.PlaceMove _
            | Fonia.Engine.PlaceGlide _ -> None)

    same
        (List.replicate 3 (Fonia.Engine.Layer.Ratio(Fonia.Engine.LayerName "vibrato"), Fonia.Flow.Number.ofFloat 1200.0, Fonia.Flow.NoUnit))
        layers

    let removals = [ for instance in [ 1; 2; 3 ] -> Fonia.Engine.Direct(removalOf instance) ]
    same 3 (events |> List.filter (fun what -> List.contains what removals) |> List.length)

/// <summary>
/// An act goes only to the instances sounding at its sample: a note that has ended, and one that has not begun, get nothing; one that begins at the sample gets it after its start.
/// </summary>
[<Fact>]
let ``an act reaches only the instances sounding at its moment`` () =
    let phrase =
        [ A4, 1.0<beat>; C5, 1.0<beat>; E5, 1.0<beat> ]
        |> Phrase.notes organ
        |> Phrase.steer [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 24000 1
          startedAt 24000 1 2 (pitched C5)
          handAt 24000 (Old.sendFlow (hertzPort "cutoff") 2 Fonia.Engine.Layer.Base (Fonia.Flow.Flow.constant 800.0<Hz>))
          releasedAt 48000 2
          startedAt 48000 1 3 (pitched E5)
          handAt 48000 (Old.sendFlow (hertzPort "cutoff") 3 Fonia.Engine.Layer.Base (Fonia.Flow.Flow.constant 800.0<Hz>))
          releasedAt 72000 3 ]
        (eventsOf phrase)

/// <summary>
/// An act at the very end of the phrase is not outside it; no instance sounds then, so it writes nothing; an act at the start of a hit reaches the hit and an act after the hit has been released does not.
/// </summary>
[<Fact>]
let ``an act at the end of the phrase is allowed and writes nothing, and a hit is reached while it sounds`` () =
    let atTheEnd =
        Phrase.note organ A4 1.0<beat>
        |> Phrase.steer [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same [ startedAt 0 1 1 (pitched A4); releasedAt 24000 1 ] (eventsOf atTheEnd)

    let kick = Synth.sine Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8) |> Synth.envelope { Envelope.pluck with Decay = 0.22<s> }

    let hits =
        Phrase.together [ Phrase.hit kick C1; Phrase.rest 1.0<beat> ]
        |> Phrase.steer
            [ 0.25<beat>, Steer.set Port.cutoff 800.0<Hz>
              0.5<beat>, Steer.set Port.cutoff 900.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    let reached =
        eventsOf hits
        |> List.choose (fun { When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.SendFlow _) -> Some(at / 1L<Fonia.Primitives.sample>)
            | _ -> None)

    same [ 6000L ] reached

/// <summary>
/// Two acts at one beat are written in the order they are listed, and an act at beat zero follows the start.
/// </summary>
[<Fact>]
let ``two acts at one beat keep their order and follow the start`` () =
    let phrase =
        Phrase.note organ A4 1.0<beat>
        |> Phrase.steer
            [ 0.0<beat>, Steer.set Port.cutoff 800.0<Hz>
              0.0<beat>, Steer.set Port.cutoff 900.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same
        [ startedAt 0 1 1 (pitched A4)
          handAt 0 (Old.sendFlow (hertzPort "cutoff") 1 Fonia.Engine.Layer.Base (Fonia.Flow.Flow.constant 800.0<Hz>))
          handAt 0 (Old.sendFlow (hertzPort "cutoff") 1 Fonia.Engine.Layer.Base (Fonia.Flow.Flow.constant 900.0<Hz>))
          releasedAt 24000 1 ]
        (eventsOf phrase)

/// <summary>
/// Steering reads the instances of every part of the phrase together, with exact starts: an act on notes that start at a sample off the beat grid lands on the sample of its own beat.
/// </summary>
[<Fact>]
let ``an act lands on the sample its beat falls on at a tempo that is not a whole number of samples to the beat`` () =
    let phrase =
        Phrase.note organ A4 2.0<beat>
        |> Phrase.steer [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
        |> Phrase.tempo 124.0<bpm>

    let at =
        eventsOf phrase
        |> List.choose (fun { When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.SendFlow _) -> Some(at / 1L<Fonia.Primitives.sample>)
            | _ -> None)

    same [ 23226L ] at

/// <summary>
/// An act whose beat is below nothing, not a number, or beyond the end of the phrase is refused, each once, with every other fault found together.
/// </summary>
[<Fact>]
let ``an act outside the phrase is refused with the beat and the length`` () =
    let part =
        Phrase.note organ A4 4.0<beat>

    let steered acts = part |> Phrase.steer acts |> Phrase.tempo 120.0<bpm>

    let length =
        match Beats.length 4.0<beat> with
        | Ok found -> found
        | Error fault -> failwithf "%A" fault

    same [ PhraseFault.StepOutside(5.0<beat>, length) ] (faultsOf (steered [ 5.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))

    same
        [ PhraseFault.StepRefused(-1.0<beat>, (match Beats.position -1.0<beat> with Error fault -> fault | Ok _ -> failwith "refused")) ]
        (faultsOf (steered [ -1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))

    match faultsOf (steered [ nan * 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]) with
    | [ PhraseFault.StepRefused(_, _) ] -> ()
    | other -> Assert.Fail $"unexpected: %A{other}"

    same [] (faultsOf (steered [ 4.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))
    same [] (faultsOf (steered [ 0.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))

    same
        [ PhraseFault.StepOutside(4.5<beat>, length); PhraseFault.StepOutside(9.0<beat>, length) ]
        (faultsOf (steered [ 4.5<beat>, Steer.set Port.cutoff 800.0<Hz>; 9.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))

/// <summary>
/// A bend and a modulation of one name on one port are two kinds of one layer and are refused; so is taking away a name that was never sent.
/// </summary>
[<Fact>]
let ``taking away a name never sent and sending a name as the other kind are refused`` () =
    let part = Phrase.note organ A4 4.0<beat>
    let steered acts = part |> Phrase.steer acts |> Phrase.tempo 120.0<bpm>

    same
        [ PhraseFault.UnmodulateOfNothing(1.0<beat>, "pitch", vibrato) ]
        (faultsOf (steered [ 1.0<beat>, Steer.unmodulate Port.pitch vibrato ]))

    same
        [ PhraseFault.LayerKindDiffers(2.0<beat>, "pitch", vibrato) ]
        (faultsOf (
            steered
                [ 1.0<beat>, Steer.bend Port.pitch vibrato wobble
                  2.0<beat>, Steer.modulate Port.pitch vibrato (Flow.sine 5.0<Hz> |> Flow.scale 3.0<Hz>) ]
        ))

    same
        [ PhraseFault.UnmodulateOfNothing(3.0<beat>, "pitch", vibrato) ]
        (faultsOf (
            steered
                [ 1.0<beat>, Steer.bend Port.pitch vibrato wobble
                  2.0<beat>, Steer.unmodulate Port.pitch vibrato
                  3.0<beat>, Steer.unmodulate Port.pitch vibrato ]
        ))

    same
        []
        (faultsOf (
            steered
                [ 1.0<beat>, Steer.bend Port.pitch vibrato wobble
                  2.0<beat>, Steer.unmodulate Port.pitch vibrato
                  3.0<beat>, Steer.modulate Port.pitch vibrato (Flow.sine 5.0<Hz> |> Flow.scale 3.0<Hz>) ]
        ))

/// <summary>
/// A move with no length, a port the sound does not have and a port of another role are each refused with what the act says, and all together.
/// </summary>
[<Fact>]
let ``a move with no length and a port the sound lacks are refused together`` () =
    let part = Phrase.note plain A4 4.0<beat>
    let steered acts = part |> Phrase.steer acts |> Phrase.tempo 120.0<bpm>

    same
        [ PhraseFault.StepMoveRefused(0.0<beat>, [ FlowFault.DurationMissing ]) ]
        (faultsOf (steered [ 0.0<beat>, Steer.towards Port.pitch (Flow.towards 880.0<Hz>) ]))

    same
        [ PhraseFault.PortMissing(plain, "cutoff", [ "pitch" ]) ]
        (faultsOf (steered [ 0.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]))

    let grit = Port.dimensionless "pitch"

    same
        [ PhraseFault.PortOfAnotherRole(plain, "pitch", Fonia.Patch.Role.Factor, Fonia.Patch.Role.Frequency) ]
        (faultsOf (steered [ 0.0<beat>, Steer.set grit 0.5 ]))

    same
        [ PhraseFault.StepMoveRefused(0.0<beat>, [ FlowFault.DurationMissing ])
          PhraseFault.PortMissing(plain, "cutoff", [ "pitch" ]) ]
        (faultsOf (
            steered
                [ 0.0<beat>, Steer.towards Port.pitch (Flow.towards 880.0<Hz>)
                  0.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
        ))

/// <summary>
/// With no acts a phrase is the phrase; with acts the length of the phrase does not change.
/// </summary>
[<Fact>]
let ``steering with no acts is the phrase and steering never changes the length`` () =
    let part = Phrase.note organ A4 4.0<beat>
    same part (Phrase.steer [] part)
    same (Phrase.length part) (Phrase.length (Phrase.steer steering part))

/// <summary>
/// Steering twice is steering once with the outer acts first: the events are the same.
/// </summary>
[<Fact>]
let ``steering a steered phrase is steering once with the acts of the outer steering first`` () =
    let part = Phrase.note organ A4 4.0<beat>

    let outer = [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
    let inner = [ 1.0<beat>, Steer.set Port.cutoff 900.0<Hz> ]

    same
        (eventsOf (part |> Phrase.steer inner |> Phrase.steer outer |> Phrase.tempo 120.0<bpm>))
        (eventsOf (part |> Phrase.steer (outer @ inner) |> Phrase.tempo 120.0<bpm>))

let private lawGen = Gen.zip (Gen.choose (0, 5)) (Gen.choose (0, 8) |> Gen.map (fun eighths -> float eighths / 8.0 * 1.0<beat>))

/// <summary>
/// Repeating a steered phrase steers every copy: it is the copies one after another, each steered, and it is not steering the repeated phrase once.
/// </summary>
[<Property(MaxTest = 60)>]
let ``repeating a steered phrase is its copies one after another each steered`` () =
    Prop.forAll (Arb.fromGen lawGen) (fun (times, beat) ->
        let steered = Phrase.note organ A4 1.0<beat> |> Phrase.steer [ beat, Steer.set Port.cutoff 800.0<Hz> ]
        let repeated = steered |> Phrase.repeat times |> Phrase.tempo 120.0<bpm>
        let expanded = List.replicate times steered |> Phrase.after |> Phrase.tempo 120.0<bpm>
        faultsOf repeated = faultsOf expanded && (faultsOf repeated <> [] || eventsOf repeated = eventsOf expanded))

/// <summary>
/// Steering the repeated phrase acts once over the whole, the later copies inheriting it at their starts, and so differs from repeating a steered phrase, which acts in each copy at its own beat: pinned as a fixed case by the samples of the acts.
/// </summary>
[<Fact>]
let ``steering a repeated phrase acts once and differs from repeating a steered phrase`` () =
    let note = Phrase.note organ A4 1.0<beat>
    let act = [ 0.5<beat>, Steer.set Port.cutoff 800.0<Hz> ]
    let once = note |> Phrase.repeat 3 |> Phrase.steer act |> Phrase.tempo 120.0<bpm>
    let each = note |> Phrase.steer act |> Phrase.repeat 3 |> Phrase.tempo 120.0<bpm>

    let samples phrase =
        eventsOf phrase
        |> List.choose (fun { When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.SendFlow _) -> Some(at / 1L<Fonia.Primitives.sample>)
            | _ -> None)

    same [ 12000L; 24000L; 48000L ] (samples once)
    same [ 12000L; 36000L; 60000L ] (samples each)

/// <summary>
/// Shifting a steered phrase moves its acts with it: it is steering the shifted phrase with every beat of the acts later by the shift; the shift is the same exact beats on both sides.
/// </summary>
[<Property(MaxTest = 60)>]
let ``shifting a steered phrase moves its acts with it`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (Gen.choose (0, 16)) (Gen.choose (0, 8)))) (fun (shiftEighths, actEighths) ->
        let by = float shiftEighths / 8.0 * 1.0<beat>
        let at = float actEighths / 8.0 * 1.0<beat>
        let note = Phrase.note organ A4 1.0<beat>

        let outside =
            note
            |> Phrase.steer [ at, Steer.set Port.cutoff 800.0<Hz> ]
            |> Phrase.shift by
            |> Phrase.tempo 120.0<bpm>

        let inside =
            note
            |> Phrase.shift by
            |> Phrase.steer [ by + at, Steer.set Port.cutoff 800.0<Hz> ]
            |> Phrase.tempo 120.0<bpm>

        faultsOf outside = faultsOf inside && eventsOf outside = eventsOf inside)

/// <summary>
/// The sine bend of a note at A3 rendered with a constant of twelve hundred cents is, bit for bit, the note A4 unbent: two to the power of one is exactly two.
/// </summary>
[<Fact>]
let ``a bend of twelve hundred cents renders as the note an octave above, bit for bit`` () =
    let tone = Synth.sine Port.pitch

    let bent =
        Phrase.note tone A3 1.0<beat>
        |> Phrase.steer [ 0.0<beat>, Steer.bend Port.pitch vibrato (Fonia.Flow.Flow.constant 1200.0<cent>) ]
        |> Phrase.tempo 120.0<bpm>

    let plainOctave = Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm>
    let lowered = Phrase.note tone A4 1.0<beat> |> Phrase.tempo 120.0<bpm>

    let down =
        Phrase.note tone A5 1.0<beat>
        |> Phrase.steer [ 0.0<beat>, Steer.bend Port.pitch vibrato (Fonia.Flow.Flow.constant (-1200.0<cent>)) ]
        |> Phrase.tempo 120.0<bpm>

    let two =
        Phrase.note tone A3 1.0<beat>
        |> Phrase.steer [ 0.0<beat>, Steer.bend Port.pitch vibrato (Fonia.Flow.Flow.constant 2400.0<cent>) ]
        |> Phrase.tempo 120.0<bpm>

    let rendered phrase =
        match Score.compile 8000<Hz> phrase |> Result.mapError (sprintf "%A") |> Result.bind (fun compiled -> Score.render 0.01<s> compiled |> Result.mapError (sprintf "%A")) with
        | Ok samples -> samples
        | Error text -> failwith text

    let bits samples = samples |> Array.map BitConverter.SingleToInt32Bits
    same true (rendered plainOctave |> Array.exists (fun sample -> abs sample > 0.1f))
    same (bits (rendered plainOctave)) (bits (rendered bent))
    same (bits (rendered lowered)) (bits (rendered down))
    same (bits (rendered (Phrase.note tone A5 1.0<beat> |> Phrase.tempo 120.0<bpm>))) (bits (rendered two))
    same true (bits (rendered plainOctave) <> bits (rendered (Phrase.note tone A3 1.0<beat> |> Phrase.tempo 120.0<bpm>)))

/// <summary>
/// A glide of the base with a bend of twelve hundred cents beside it is the glide of the doubled values, bit for bit: the ratio follows the base as it moves, which a sum in hertz at a fixed base would not.
/// </summary>
[<Fact>]
let ``a glide with a bend renders as the glide of the doubled values`` () =
    let tone = Synth.sine Port.pitch
    let glide aim = Steer.towards Port.pitch (Flow.towards aim |> Flow.lastingBeats 1.0<beat>)

    let bent =
        Phrase.note tone A3 1.5<beat>
        |> Phrase.steer
            [ 0.0<beat>, glide 440.0<Hz>
              0.0<beat>, Steer.bend Port.pitch vibrato (Fonia.Flow.Flow.constant 1200.0<cent>) ]
        |> Phrase.tempo 120.0<bpm>

    let doubled =
        Phrase.note tone A4 1.5<beat>
        |> Phrase.steer [ 0.0<beat>, glide 880.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    let rendered phrase =
        match Score.compile 8000<Hz> phrase |> Result.mapError (sprintf "%A") |> Result.bind (fun compiled -> Score.render 0.01<s> compiled |> Result.mapError (sprintf "%A")) with
        | Ok samples -> samples
        | Error text -> failwith text

    let bits samples = samples |> Array.map BitConverter.SingleToInt32Bits
    same (bits (rendered doubled)) (bits (rendered bent))

    let stayed =
        Phrase.note tone A3 1.5<beat>
        |> Phrase.steer [ 0.0<beat>, glide 440.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same true (bits (rendered stayed) <> bits (rendered bent))

/// <summary>
/// A bend of a hundred cents multiplies the base by the engine's power-of-two kernel of a hundred over twelve hundred, one division and then the kernel, which is within the kernel's stated error of the closed form two to the power of one twelfth; the note rendered with the pitch set to that product by hand is the same bits.
/// </summary>
[<Fact>]
let ``a bend of a hundred cents is the base times two to the one twelfth within the kernel's error`` () =
    let ratio = Fonia.Kernels.PowerOfTwo.number (100.0f / 1200.0f)
    let exact = Math.Pow(2.0, 1.0 / 12.0)
    let ulp = float (MathF.BitIncrement ratio - ratio)
    same true (abs (float ratio - exact) <= 1.11 * ulp)

    let tone = Synth.sine Port.pitch

    let bent =
        Phrase.note tone A3 1.0<beat>
        |> Phrase.steer [ 0.0<beat>, Steer.bend Port.pitch vibrato (Fonia.Flow.Flow.constant 100.0<cent>) ]
        |> Phrase.tempo 120.0<bpm>

    let product = float (float32 (Note.frequency Tuning.standard A3 / 1.0<Hz>) * ratio)

    let set =
        Phrase.note tone A3 1.0<beat>
        |> Phrase.setting Port.pitch (product * 1.0<Hz>)
        |> Phrase.tempo 120.0<bpm>

    let rendered phrase =
        match Score.compile 8000<Hz> phrase |> Result.mapError (sprintf "%A") |> Result.bind (fun compiled -> Score.render 0.01<s> compiled |> Result.mapError (sprintf "%A")) with
        | Ok samples -> samples
        | Error text -> failwith text

    let bits samples = samples |> Array.map BitConverter.SingleToInt32Bits
    same (bits (rendered set)) (bits (rendered bent))
