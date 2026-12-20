module Fonia.Phrase.Tests.ThroughTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

module Old = Fonia.Engine.Score

let private hall = Reverb.hall { Reverb.small with Wet = 0.35 }

let private echo = Delay.echo { Delay.quarter with Feedback = 0.5 }

/// <summary>
/// The sound a bus carries through an effect: what the effect makes of the input of the bus, as the phrase applies it at once.
/// </summary>
/// <param name="effect">The effect, a function of a sound.</param>
/// <returns>The sound of the effect.</returns>
let private effectOf effect =
    effect (Sound.ofPatch Fonia.Synth.Synth.busInput)

/// <summary>
/// The destination of a bus by its name.
/// </summary>
/// <param name="name">The name of the bus.</param>
/// <returns>The destination.</returns>
let private bus name =
    Fonia.Engine.Destination.Bus(Fonia.Engine.BusName name)

/// <summary>
/// An event written by hand at a sample.
/// </summary>
/// <param name="sample">The sample.</param>
/// <param name="event">The event.</param>
/// <returns>The timed event.</returns>
let private handAt sample event = Old.at (sample * 1L<Fonia.Primitives.sample>) event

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

/// <summary>
/// The bits of the samples of a phrase rendered offline at the tests' rate with a tail.
/// </summary>
/// <param name="tail">The seconds rendered after the last removal.</param>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The samples as bits.</returns>
let private bitsOf tail phrase =
    match Score.compile rate phrase with
    | Error faults -> failwithf "a valid phrase was refused: %A" faults
    | Ok compiled ->
        match Score.render tail compiled with
        | Error fault -> failwithf "a valid score was not rendered: %A" fault
        | Ok samples -> samples |> Array.map BitConverter.SingleToInt32Bits

/// <summary>
/// The bits of the samples of a definition written by hand, started at sample zero and rendered offline by the engine.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="sound">The sound, which holds all it does inside its patch.</param>
/// <returns>The samples as bits.</returns>
let private insideBits length sound =
    let patch =
        match Sound.toPatchAt 120.0<bpm> sound with
        | Ok found -> found
        | Error faults -> failwithf "a valid sound was refused: %A" faults

    match Old.render 48000 1 0.005 512 [ Old.definition 1 1 0.02 patch ] [ startedAt 0 1 1 [] ] length with
    | Ok(samples, _) -> samples |> Array.map BitConverter.SingleToInt32Bits
    | Error fault -> failwithf "a definition written by hand was refused: %A" fault

/// <summary>
/// One note through a hall lowers to the definitions and events written by hand with the older vocabulary: the hall's own definition numbered after the sounds, a bus declared at the first start, the instance routed right after its start, and the bus removed when the last note has been removed and the hall's tail has decayed.
/// </summary>
/// <remarks>
/// The numbers are worked by hand. The note is released at one beat, 24000 samples, and removed after the pluck's fade of 0.05 seconds, 2400 samples. The small hall decays over 0.8 seconds; each comb repeats at its own delay (1426, 1781, 1973 and 2098 samples at 48000) until a repeat has fallen to a thousandth: 27, 22, 20 and 19 repeats, 38502, 39182, 39460 and 39862 samples, the longest being 39862; the two all-passes of gain 0.7 repeat 20 times each, 20 times 240 and 20 times 82, 6440 samples; the tail is 39862 plus 6440, 46302 samples; 24000 plus 2400 plus 46302 is 72702.
/// </remarks>
[<Fact>]
let ``one note through a hall lowers to the events written by hand`` () =
    let phrase =
        Phrase.note bell A4 1.0<beat>
        |> Phrase.through hall
        |> Phrase.tempo 120.0<bpm>

    let compiled = compiledOf phrase

    same [ writtenBy 1 0.05 120.0<bpm> bell; writtenBy 2 0.005 120.0<bpm> (effectOf hall) ] compiled.Sounds

    same
        [ handAt 0 (Old.declareBus "through-1" 2 Fonia.Engine.Destination.Main)
          startedAt 0 1 1 (pitched A4)
          handAt 0 (Old.routeTo 1 (bus "through-1"))
          releasedAt 24000 1
          handAt 72702 (Old.removeBus "through-1") ]
        compiled.Events

/// <summary>
/// A group through an echo inside a group through a hall lowers to two buses, the inner delivering to the outer, the outer declared first, each removed after its last source has gone and its own tail has decayed.
/// </summary>
/// <remarks>
/// By hand: the first note is released at 24000 and removed at 26400, the second at 48000 and 50400. The echo of a beat at 120 a minute is 24000 samples, its feedback one half falls to a thousandth at the tenth repeat: 240000 samples, so the inner bus is removed at 266400 and, with the 240 samples of the fade of its effect's default release of 0.005 seconds, has gone at 266640; the outer bus has its last source then, and the small hall's 46302 samples after it: 312942.
/// </remarks>
[<Fact>]
let ``a group through an echo inside a group through a hall lowers to two buses one into the other`` () =
    let phrase =
        Phrase.together [ Phrase.note bell A4 1.0<beat> |> Phrase.through echo; Phrase.note bell C5 2.0<beat> ]
        |> Phrase.through hall
        |> Phrase.tempo 120.0<bpm>

    let compiled = compiledOf phrase

    same
        [ writtenBy 1 0.05 120.0<bpm> bell
          writtenBy 2 0.005 120.0<bpm> (effectOf hall)
          writtenBy 3 0.005 120.0<bpm> (effectOf echo) ]
        compiled.Sounds

    same
        [ handAt 0 (Old.declareBus "through-1" 2 Fonia.Engine.Destination.Main)
          handAt 0 (Old.declareBus "through-2" 3 (bus "through-1"))
          startedAt 0 1 1 (pitched A4)
          startedAt 0 1 2 (pitched C5)
          handAt 0 (Old.routeTo 1 (bus "through-2"))
          handAt 0 (Old.routeTo 2 (bus "through-1"))
          releasedAt 24000 1
          releasedAt 48000 2
          handAt 266400 (Old.removeBus "through-2")
          handAt 312942 (Old.removeBus "through-1") ]
        compiled.Events

    let voices = 2
    let buses = 2
    let length = 312942 + 240 + 4800

    let expected =
        match Old.renderWithBuses 48000 voices buses 0.005 512 compiled.Sounds compiled.Events length with
        | Ok(samples, journal) ->
            same [] (Old.refusals journal)
            samples |> Array.map BitConverter.SingleToInt32Bits
        | Error fault -> failwithf "the score written by hand was refused: %A" fault

    same expected (bitsOf 0.1<s> phrase)

/// <summary>
/// The medium hall's tail is derived the same way from its own delays: longer combs repeat more, the longest being 96968 samples, and 6440 for the all-passes.
/// </summary>
/// <remarks>
/// By hand at 48000: 2 seconds over each comb's delay rounded up, 68, 54, 49 and 46 repeats, 96968, 96174, 96677 and 96508 samples; 96968 plus 6440 is 103408; 24000 plus 2400 plus 103408 is 129808. At 44100 the tail is 103408 over 48000 of a second, 95006.1 samples, which rounds to 95006; a pluck released at one beat, 22050 samples at 120 a minute, is removed 2205 samples later, so the bus is removed at 22050 plus 2205 plus 95006, 119261.
/// </remarks>
[<Fact>]
let ``the tail of the medium hall is derived from its own delays at two rates`` () =
    let phrase =
        Phrase.note bell A4 1.0<beat>
        |> Phrase.through (Reverb.hall Reverb.medium)
        |> Phrase.tempo 120.0<bpm>

    let removals compiled =
        compiled.Events
        |> List.choose (fun { When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.RemoveBus _) -> Some(at / 1L<Fonia.Primitives.sample>)
            | _ -> None)

    same [ 129808L ] (removals (compiledOf phrase))

    match Score.compile 44100<Hz> phrase with
    | Ok compiled -> same [ 119261L ] (removals compiled)
    | Error faults -> Assert.Fail $"refused: %A{faults}"

/// <summary>
/// The group through the hall, in the stretch before any note is released, is the same notes mixed by hand and sent through the same hall rendered directly, bit for bit.
/// </summary>
/// <remarks>
/// Exact where the engine's own equality is: the sum into the bus is positive zero plus the first note plus the second, which is the patch operator's addition in single precision; the level of an unreleased instance and of an open bus is one and is not applied; the delay lines start as zeros at the sample the bus is declared, which is the first start. It is not exact once a note is released: its release fade is applied before the bus there and after the effect inside a patch, so the stretch compared ends at the release, 48000 samples.
/// </remarks>
[<Fact>]
let ``the group through the hall is the same notes mixed by hand and sent through the hall, bit for bit, before the notes are released`` () =
    let voice name hertz =
        Fonia.Synth.Synth.sawAt (Fonia.Synth.Synth.parameter name Fonia.Patch.Role.Frequency hertz)

    let mixed = voice "low" 220.0 |> Fonia.Synth.Synth.mix (voice "high" (Note.frequency Tuning.standard E4 / 1.0<Hz>))
    let inside = Sound.ofPatch mixed |> hall

    let phrase =
        Phrase.together [ Phrase.note plain A3 2.0<beat>; Phrase.note plain E4 2.0<beat> ]
        |> Phrase.through hall
        |> Phrase.tempo 120.0<bpm>

    let expected = insideBits 48000 inside
    let actual = bitsOf 0.1<s> phrase |> Array.truncate 48000
    same true (expected |> Array.exists (fun bits -> bits <> 0))
    same expected actual

/// <summary>
/// An echo inside a hall, each on its own group, is the effects one after the other inside a patch, bit for bit, before the notes are released.
/// </summary>
[<Fact>]
let ``a group through an echo inside a group through a hall is the two effects one after the other`` () =
    let voice =
        Fonia.Synth.Synth.sawAt (Fonia.Synth.Synth.parameter "pitch" Fonia.Patch.Role.Frequency 220.0)

    let inside = Sound.ofPatch voice |> echo |> hall

    let phrase =
        Phrase.note plain A3 2.0<beat>
        |> Phrase.through echo
        |> Phrase.through hall
        |> Phrase.tempo 120.0<bpm>

    same (insideBits 48000 inside) (bitsOf 0.1<s> phrase |> Array.truncate 48000)

/// <summary>
/// A dry phrase beside a group through a hall is untouched: the render of the two together is the dry phrase rendered alone plus the group rendered alone, sample by sample, bit for bit.
/// </summary>
/// <remarks>
/// The bed's sum starts at positive zero, adds the instances that are not routed in the order of their numbers, then the output of the bus, so each sample is the dry sample plus the bus sample in single precision; where one render is shorter than the other its missing samples are zeros.
/// </remarks>
[<Fact>]
let ``a dry phrase beside a group through a hall is the dry phrase plus the group, bit for bit`` () =
    let dry =
        [ A3, 1.0<beat>; C4, 1.0<beat>; E4, 2.0<beat> ]
        |> Phrase.notes organ

    let wet =
        [ [ A4; C5 ], 1.5<beat>; [ E5 ], 2.5<beat> ]
        |> Phrase.chords bell
        |> Phrase.through hall

    let alone phrase = bitsOf 0.1<s> (phrase |> Phrase.tempo 120.0<bpm>)
    let together = alone (Phrase.together [ dry; wet ])
    let first = alone dry
    let second = alone wet

    let padded bits =
        Array.init (Array.length together) (fun index ->
            if index < Array.length bits then BitConverter.Int32BitsToSingle(Array.item index bits) else 0.0f)

    let expected =
        Array.map2 (fun left right -> 0.0f + left + right) (padded first) (padded second)
        |> Array.map BitConverter.SingleToInt32Bits

    same true (Array.length together >= Array.length first && Array.length together >= Array.length second)
    same true (first |> Array.exists (fun bits -> bits <> 0))
    same true (second |> Array.exists (fun bits -> bits <> 0))
    same expected together

/// <summary>
/// Each occurrence of a through is a group of its own: a repeated group is a bus for each copy, the group of a repeat is one bus, and two groups through the same effect share its definition.
/// </summary>
[<Fact>]
let ``a through in a repeat is a bus for each copy and a through round a repeat is one bus`` () =
    let note = Phrase.note bell A4 1.0<beat>

    let declarations phrase =
        (compiledOf (phrase |> Phrase.tempo 120.0<bpm>)).Events
        |> List.choose (fun { When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.DeclareBus(Fonia.Engine.BusName name, Fonia.Engine.DefinitionId effect, _)) ->
                Some(at / 1L<Fonia.Primitives.sample>, name, effect)
            | _ -> None)

    same [ 0L, "through-1", 2L; 24000L, "through-2", 2L ] (declarations (note |> Phrase.through hall |> Phrase.repeat 2))
    same [ 0L, "through-1", 2L ] (declarations (note |> Phrase.repeat 2 |> Phrase.through hall))

    same
        [ 0L, "through-1", 2L; 0L, "through-2", 2L ]
        (declarations (Phrase.together [ note |> Phrase.through hall; Phrase.note bell C5 1.0<beat> |> Phrase.through hall ]))

    same
        [ 0L, "through-1", 2L; 0L, "through-2", 3L ]
        (declarations (Phrase.together [ note |> Phrase.through hall; Phrase.note bell C5 1.0<beat> |> Phrase.through echo ]))

    same 2 (compiledOf (Phrase.together [ note |> Phrase.through hall; Phrase.note bell C5 1.0<beat> |> Phrase.through hall ] |> Phrase.tempo 120.0<bpm>)).Sounds.Length

/// <summary>
/// A group of nothing has no bus and no definition of its effect: an empty phrase, a rest, or a repeat nought times, through a hall.
/// </summary>
[<Fact>]
let ``a through of nothing declares no bus and no definition`` () =
    for phrase in [ Phrase.empty; Phrase.rest 2.0<beat>; Phrase.note bell A4 1.0<beat> |> Phrase.repeat 0 ] do
        let compiled = compiledOf (phrase |> Phrase.through hall |> Phrase.tempo 120.0<bpm>)
        same [] compiled.Events
        same [] compiled.Sounds

/// <summary>
/// An effect that is not a bus effect, one that never dies away, and one whose own sound is refused are each a fault, with every other fault found with them.
/// </summary>
[<Fact>]
let ``an effect that is not a bus effect or never decays or is refused is a fault`` () =
    let note = Phrase.note bell A4 1.0<beat>
    let through effect = note |> Phrase.through effect |> Phrase.tempo 120.0<bpm>

    let ignoring _ = Synth.saw Port.pitch
    same [ PhraseFault.EffectNotABus(ignoring (Sound.ofPatch Fonia.Synth.Synth.busInput)) ] (faultsOf (through ignoring))

    let held = Delay.echo { Delay.quarter with Feedback = 1.0 }
    same [ PhraseFault.EffectNeverDecays(effectOf held) ] (faultsOf (through held))

    let wet = Delay.echo { Delay.quarter with Wet = 2.0 }
    same [ PhraseFault.SoundRefused(effectOf wet, [ SoundFault.WetOutsideZeroToOne 2.0 ]) ] (faultsOf (through wet))

    same
        [ PhraseFault.EffectNeverDecays(effectOf held); PhraseFault.PortMissing(bell, "cutoff", [ "pitch" ]) ]
        (faultsOf (Phrase.note bell A4 1.0<beat> |> Phrase.setting Port.cutoff 800.0<Hz> |> Phrase.through held |> Phrase.tempo 120.0<bpm>))

/// <summary>
/// A feedback of nothing leaves no repeat: an echo that does not feed back adds no tail, and the bus is removed one sample after its last note has been, so that the removal follows the note's.
/// </summary>
[<Fact>]
let ``an echo with no feedback adds no tail`` () =
    let phrase =
        Phrase.note bell A4 1.0<beat>
        |> Phrase.through (Delay.echo { Delay.quarter with Feedback = 0.0 })
        |> Phrase.tempo 120.0<bpm>

    same (Old.removeBus "through-1" |> handAt 26401) (List.last (eventsOf phrase))

let private shiftGen = Gen.zip (Gen.choose (0, 16)) (Gen.choose (0, 8))

/// <summary>
/// Shifting commutes with through: the group of a shifted phrase and the shifted group are the same events, because a bus is declared at the first start of its notes whatever the shift.
/// </summary>
[<Property(MaxTest = 40)>]
let ``shifting a group is the group of the shifted phrase`` () =
    Prop.forAll (Arb.fromGen shiftGen) (fun (shiftEighths, lengthEighths) ->
        let by = float shiftEighths / 8.0 * 1.0<beat>
        let length = float (lengthEighths + 1) / 8.0 * 1.0<beat>
        let phrase = Phrase.note bell A4 length
        let outside = phrase |> Phrase.through hall |> Phrase.shift by |> Phrase.tempo 120.0<bpm>
        let inside = phrase |> Phrase.shift by |> Phrase.through hall |> Phrase.tempo 120.0<bpm>
        eventsOf outside = eventsOf inside)

/// <summary>
/// Steering commutes with through: the same acts reach the same instances whichever wraps the other.
/// </summary>
[<Fact>]
let ``steering a group is the group of the steered phrase`` () =
    let acts = [ 0.5<beat>, Steer.set Port.cutoff 800.0<Hz> ]
    let phrase = Phrase.note organ A4 2.0<beat>
    let outside = phrase |> Phrase.through hall |> Phrase.steer acts |> Phrase.tempo 120.0<bpm>
    let inside = phrase |> Phrase.steer acts |> Phrase.through hall |> Phrase.tempo 120.0<bpm>
    same (eventsOf outside) (eventsOf inside)
    same 1 (eventsOf outside |> List.filter (fun { What = what } -> match what with Fonia.Engine.Direct(Fonia.Engine.SendFlow _) -> true | _ -> false) |> List.length)

/// <summary>
/// A through in a repeat is each copy through the effect: repeating a group is its copies after one another; and a group of a repeat is not that.
/// </summary>
[<Property(MaxTest = 20)>]
let ``repeating a group is its copies one after another each through the effect`` () =
    Prop.forAll (Arb.fromGen (Gen.choose (0, 4))) (fun times ->
        let group = Phrase.note bell A4 1.0<beat> |> Phrase.through hall
        let repeated = group |> Phrase.repeat times |> Phrase.tempo 120.0<bpm>
        let expanded = List.replicate times group |> Phrase.after |> Phrase.tempo 120.0<bpm>
        eventsOf repeated = eventsOf expanded)
