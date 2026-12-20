using System.Runtime.CompilerServices;
using Fonia;
using Fonia.Music;
using Microsoft.FSharp.Collections;

namespace ConsumerChecks;

public static class Support
{
    [ModuleInitializer]
    public static void UseTheSimulatedDevice() =>
        Environment.SetEnvironmentVariable("FONIA_DEVICE", "simulated:48000");

    public static Sound Lead() =>
        Synth.envelope(
            Envelopes.pluck,
            Filter.lowPass(Ports.cutoff, Q.NewQ(0.8), Synth.saw(Ports.pitch)));

    public static Sound Pad() => Synth.envelope(Envelopes.pad, Synth.saw(Ports.pitch));

    public static FSharpList<Tuple<Note, double>> Riff() =>
        ListModule.OfSeq(new[]
        {
            Tuple.Create(NoteNames.A4, 0.5),
            Tuple.Create(NoteNames.C5, 0.5),
            Tuple.Create(NoteNames.E5, 1.0),
            Tuple.Create(NoteNames.D5, 2.0),
        });

    public static Phrase Piece() =>
        Phrases.tempo(124.0, Phrases.repeat(4, Phrases.notes(Lead(), Riff())));

    public static Phrase Song()
    {
        var melody = Phrases.repeat(4, Phrases.notes(Lead(), Riff()));
        var chords = Phrases.chords(
            Pad(),
            ListModule.OfSeq(new[]
            {
                Tuple.Create(ListModule.OfSeq(new[] { NoteNames.A2, NoteNames.C3, NoteNames.E3 }), 8.0),
                Tuple.Create(ListModule.OfSeq(new[] { NoteNames.F2, NoteNames.A2, NoteNames.C3 }), 8.0),
            }));
        return Phrases.tempo(124.0, Phrases.together(ListModule.OfSeq(new[] { melody, chords })));
    }
}
