module Fonia.Surface.Tests.ApprovedLinesTests

open Xunit
open Fonia
open Fonia.Surface.Tests.Support

let lead =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.8)
    |> Synth.level 0.2
    |> Delay.echo { Delay.dotted with Feedback = 0.45 }

let pad =
    Synth.saw Port.pitch
    |> Synth.detune [ -8.0<cent>; 0.0<cent>; 8.0<cent> ]
    |> Synth.envelope { Envelope.pad with Attack = 1.4<s> }
    |> Filter.lowPassAt 1600.0<Hz> (Q 0.7)

let kick =
    Synth.sine Port.pitch
    |> Synth.envelope { Envelope.pluck with Decay = 0.22<s> }

let padWithHall = pad |> Reverb.hall { Reverb.medium with Wet = 0.35 }

/// <summary>
/// Checks that the approved lines of the three sounds, the ports and the settings compile as written and compile to patches, the first at a tempo.
/// </summary>
[<Fact>]
let ``the approved lines of lead, pad and kick compile and run against the real library`` () =
    same true (Sound.toPatchAt 124.0<bpm> lead |> Result.isOk)
    same true (Sound.toPatch pad |> Result.isOk)
    same true (Sound.toPatch kick |> Result.isOk)
    same true (Sound.toPatch padWithHall |> Result.isOk)
    same (Error [ SoundFault.TempoMissing ]) (Sound.toPatch lead |> Result.map ignore)
