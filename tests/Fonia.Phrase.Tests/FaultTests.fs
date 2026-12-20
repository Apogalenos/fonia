module Fonia.Phrase.Tests.FaultTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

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
/// A phrase with no tempo is a fault, the empty phrase too; with a tempo the empty phrase compiles to nothing.
/// </summary>
[<Fact>]
let ``a phrase with no tempo is a fault and an empty phrase with a tempo is nothing`` () =
    same [ PhraseFault.TempoMissing ] (faultsOf (Phrase.note bell A4 1.0<beat>))
    same [ PhraseFault.TempoMissing ] (faultsOf Phrase.empty)

    match Score.compile rate (Phrase.empty |> Phrase.tempo 120.0<bpm>) with
    | Ok compiled ->
        same 0 (List.length compiled.Sounds)
        same 0 (List.length compiled.Events)
    | Error faults -> Assert.Fail $"refused: %A{faults}"

    same true (Score.compile rate (Phrase.repeat 0 (Phrase.note bell A4 1.0<beat>) |> Phrase.tempo 120.0<bpm>) |> Result.isOk)

/// <summary>
/// Two different tempos are a conflict that lists them; the same tempo twice is one tempo.
/// </summary>
[<Fact>]
let ``two different tempos are a conflict and the same tempo twice is not`` () =
    let one tempo = Phrase.note bell A4 1.0<beat> |> Phrase.tempo tempo

    same [ PhraseFault.TempoConflict [ 120.0<bpm>; 90.0<bpm> ] ] (faultsOf (Phrase.after [ one 120.0<bpm>; one 90.0<bpm> ]))
    same [] (faultsOf (Phrase.after [ one 120.0<bpm>; one 120.0<bpm> ]))

/// <summary>
/// A tempo that is not positive and finite is refused with the reason.
/// </summary>
[<Fact>]
let ``a tempo that is not above zero is refused`` () =
    same [ PhraseFault.TempoRefused(NotPositive BeatsPerMinute) ] (faultsOf (Phrase.note bell A4 1.0<beat> |> Phrase.tempo 0.0<bpm>))
    same [ PhraseFault.TempoRefused(NotANumber BeatsPerMinute) ] (faultsOf (Phrase.note bell A4 1.0<beat> |> Phrase.tempo (nan * 1.0<bpm>)))

/// <summary>
/// A port a sound does not have is refused with the ports it has, and a port of another role with both roles.
/// </summary>
[<Fact>]
let ``a port a sound does not have is refused with the ports it has`` () =
    let phrase = Phrase.note plain A4 1.0<beat> |> Phrase.setting Port.cutoff 800.0<Hz> |> Phrase.tempo 120.0<bpm>
    same [ PhraseFault.PortMissing(plain, "cutoff", [ "pitch" ]) ] (faultsOf phrase)

    let held = Synth.sawAt 440.0<Hz>
    same [ PhraseFault.PortMissing(held, "pitch", []) ] (faultsOf (Phrase.note held A4 1.0<beat> |> Phrase.tempo 120.0<bpm>))

    let grit = Port.dimensionless "cutoff"
    let other = Phrase.note organ A4 1.0<beat> |> Phrase.setting grit 0.5 |> Phrase.tempo 120.0<bpm>
    same [ PhraseFault.PortOfAnotherRole(organ, "cutoff", Fonia.Patch.Role.Factor, Fonia.Patch.Role.Frequency) ] (faultsOf other)

    same [ "cutoff"; "pitch" ] (match faultsOf (Phrase.note organ A4 1.0<beat> |> Phrase.setting Port.level 0.5 |> Phrase.tempo 120.0<bpm>) with
                                  | [ PhraseFault.PortMissing(_, _, has) ] -> has
                                  | other -> failwithf "%A" other)

/// <summary>
/// A note above half the rate and a setting beyond its role's range are refused with the bound they break.
/// </summary>
[<Fact>]
let ``a note or a setting out of the range of its port is refused with the bound`` () =
    let high = Phrase.note plain C8 1.0<beat> |> Phrase.tempo 120.0<bpm>

    match Score.compile 8000<Hz> high with
    | Error [ PhraseFault.ValueRefused(sound, "pitch", value, Fonia.Patch.AboveHighest 4000.0) ] ->
        same plain sound
        same true (value > 4186.0 && value < 4187.0)
    | other -> Assert.Fail $"unexpected: %A{other}"

    same [] (match Score.compile 8000<Hz> (Phrase.note plain A7 1.0<beat> |> Phrase.tempo 120.0<bpm>) with Ok _ -> [] | Error faults -> faults)

    let bright = Phrase.note organ A4 1.0<beat> |> Phrase.setting Port.cutoff 30000.0<Hz> |> Phrase.tempo 120.0<bpm>

    match faultsOf bright with
    | [ PhraseFault.ValueRefused(_, "cutoff", 30000.0, Fonia.Patch.AboveHighest 24000.0) ] -> ()
    | other -> Assert.Fail $"unexpected: %A{other}"

    match faultsOf (Phrase.note organ A4 1.0<beat> |> Phrase.setting Port.cutoff (nan * 1.0<Hz>) |> Phrase.tempo 120.0<bpm>) with
    | [ PhraseFault.ValueRefused(_, "cutoff", _, Fonia.Patch.NotANumber) ] -> ()
    | other -> Assert.Fail $"unexpected: %A{other}"

/// <summary>
/// Lengths, shifts and repeat counts that cannot be are refused with their reasons; a position beyond the sample range is refused once.
/// </summary>
[<Fact>]
let ``a length, a shift, a count and a position that cannot be are refused`` () =
    let paced phrase = Phrase.tempo 120.0<bpm> phrase
    same [ PhraseFault.LengthRefused(Negative Length) ] (faultsOf (Phrase.note bell A4 -1.0<beat> |> paced))
    same [ PhraseFault.LengthRefused(NotANumber Length) ] (faultsOf (Phrase.note bell A4 (nan * 1.0<beat>) |> paced))
    same [ PhraseFault.LengthRefused(Infinite Length) ] (faultsOf (Phrase.note bell A4 (infinity * 1.0<beat>) |> paced))
    same [ PhraseFault.PositionRefused(Negative Position) ] (faultsOf (Phrase.shift -1.0<beat> (Phrase.note bell A4 1.0<beat>) |> paced))
    same [ PhraseFault.RepeatBelowZero -1 ] (faultsOf (Phrase.repeat -1 (Phrase.note bell A4 1.0<beat>) |> paced))
    same [ PhraseFault.SampleRefused BeyondRange ] (faultsOf (Phrase.shift 1.0e30<beat> (Phrase.note bell A4 1.0<beat>) |> paced))
    same [ PhraseFault.RateRefused(RateNotPositive 0) ] (match Score.compile 0<Hz> (Phrase.note bell A4 1.0<beat> |> paced) with Error faults -> faults | Ok _ -> [])

/// <summary>
/// A hit on a sound with no envelope is a fault, because nothing says how long it lasts.
/// </summary>
[<Fact>]
let ``a hit on a sound with no envelope is a fault`` () =
    same [ PhraseFault.HitWithoutEnvelope plain ] (faultsOf (Phrase.hit plain C1 |> Phrase.tempo 120.0<bpm>))
    same [] (faultsOf (Phrase.hit bell C1 |> Phrase.tempo 120.0<bpm>))

/// <summary>
/// A sound the older functions refuse is a fault of the phrase with the sound's own faults.
/// </summary>
[<Fact>]
let ``a sound that does not compile is a fault with its own faults`` () =
    let weak = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.0)

    same
        [ PhraseFault.SoundRefused(weak, [ SoundFault.QualityNotPositive 0.0 ]) ]
        (faultsOf (Phrase.note weak A4 1.0<beat> |> Phrase.tempo 120.0<bpm>))

/// <summary>
/// A sound whose beats need a tempo compiles at the phrase's tempo, to the patch the sound gives at that tempo.
/// </summary>
[<Fact>]
let ``a sound with an echo in beats compiles at the tempo of the phrase`` () =
    let echoing = Synth.saw Port.pitch |> Delay.echo Delay.dotted
    let phrase = Phrase.note echoing A4 1.0<beat> |> Phrase.tempo 100.0<bpm>
    let expected = Sound.toPatchAt 100.0<bpm> echoing |> Result.defaultWith (fun faults -> failwithf "%A" faults)
    same (Fonia.Patch.PatchHash.encode expected) (Fonia.Patch.PatchHash.encode (compiledOf phrase).Sounds[0].WrittenPatch)
    same [ PhraseFault.TempoMissing ] (faultsOf (Phrase.note echoing A4 1.0<beat>))

/// <summary>
/// Every fault of a phrase is reported together, the kinds in a stated order, each fault once.
/// </summary>
[<Fact>]
let ``every fault is reported together in the order of the kinds, each once`` () =
    let held = Synth.sawAt 440.0<Hz>

    let phrase =
        Phrase.after
            [ Phrase.note bell A4 -1.0<beat>
              Phrase.repeat -2 (Phrase.note held A4 1.0<beat>)
              Phrase.note held A4 1.0<beat>
              Phrase.hit plain C1
              Phrase.note plain A4 1.0<beat> |> Phrase.setting Port.cutoff 800.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same
        [ PhraseFault.LengthRefused(Negative Length)
          PhraseFault.RepeatBelowZero -2
          PhraseFault.PortMissing(held, "pitch", [])
          PhraseFault.HitWithoutEnvelope plain
          PhraseFault.PortMissing(plain, "cutoff", [ "pitch" ]) ]
        (faultsOf phrase)
