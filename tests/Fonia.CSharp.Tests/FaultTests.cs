using Fonia;
using Fonia.Music;
using Fonia.Wav;
using Microsoft.FSharp.Collections;

namespace ConsumerChecks;

public class FaultTests
{
    [Fact]
    public void A_phrase_with_two_mistakes_comes_back_as_an_error_holding_both_faults()
    {
        var lead = Support.Lead();
        var mistaken = Phrases.tempo(
            124.0,
            Phrases.together(ListModule.OfSeq(new[]
            {
                Phrases.setting(Ports.level, 0.5, Phrases.note(lead, NoteNames.A4, 1.0)),
                Phrases.setting(Ports.cutoff, 40000.0, Phrases.note(lead, NoteNames.C5, 1.0)),
            })));

        var compiled = Scoring.compile(48000, mistaken);

        Assert.True(compiled.IsError);
        Assert.Equal(2, compiled.ErrorValue.Length);
        Assert.True(compiled.ErrorValue[0].IsPortMissing);
        Assert.True(compiled.ErrorValue[1].IsValueRefused);
    }

    [Fact]
    public void A_phrase_with_no_tempo_is_refused_with_the_missing_tempo()
    {
        var compiled = Scoring.compile(48000, Phrases.notes(Support.Lead(), Support.Riff()));

        Assert.True(compiled.IsError);
        Assert.True(compiled.ErrorValue.Head.IsTempoMissing);
    }

    [Fact]
    public void A_damaged_wav_file_gives_a_typed_error_and_throws_nothing()
    {
        var read = WavReader.read(new byte[] { 1, 2, 3 });

        Assert.True(read.IsError);
    }

    [Fact]
    public void A_good_result_is_read_by_its_ok_flag_and_its_value()
    {
        var compiled = Scoring.compile(48000, Support.Song());

        Assert.True(compiled.IsOk);
        Assert.False(compiled.IsError);
        Assert.True(compiled.ResultValue.Events.Length > 0);
    }

    [Fact]
    public void Reading_the_ok_value_of_an_error_gives_null_because_C_sharp_has_no_match_to_stop_it()
    {
        var compiled = Scoring.compile(48000, Phrases.notes(Support.Lead(), Support.Riff()));

        Assert.True(compiled.IsError);
        Assert.Null(compiled.ResultValue);
    }
}
