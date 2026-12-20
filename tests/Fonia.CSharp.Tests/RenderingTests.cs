using System.Text;
using Fonia;
using Fonia.Music;
using Fonia.Wav;
using Microsoft.FSharp.Collections;

namespace ConsumerChecks;

public class RenderingTests
{
    private static float[] SamplesOf(Phrase song)
    {
        var compiled = Scoring.compile(48000, song);
        Assert.True(compiled.IsOk);
        var samples = Scoring.render(2.0, compiled.ResultValue);
        Assert.True(samples.IsOk);
        return samples.ResultValue;
    }

    [Fact]
    public void A_compiled_song_renders_to_samples_that_hold_the_song_and_the_two_seconds_of_tail()
    {
        var samples = SamplesOf(Support.Song());

        var seconds = 16.0 * 60.0 / 124.0;
        Assert.True(samples.Length >= (int)(seconds * 48000.0) + 2 * 48000);
        Assert.Contains(samples, sample => sample != 0.0f);
    }

    [Fact]
    public void Rendering_twice_gives_the_same_samples_bit_for_bit()
    {
        var first = SamplesOf(Support.Song());
        var second = SamplesOf(Support.Song());

        Assert.Equal(first.Length, second.Length);
        Assert.True(first.AsSpan().SequenceEqual(second));
    }

    [Fact]
    public void The_samples_become_the_bytes_of_a_float_wav_file_of_one_channel()
    {
        var samples = SamplesOf(Support.Song());

        var recording = Recordings.create(48000, new[] { samples });
        Assert.True(recording.IsOk);
        var bytes = WavWriter.write(recording.ResultValue, WavFormat.Float32);
        Assert.True(bytes.IsOk);

        var file = bytes.ResultValue.ToArray();
        Assert.Equal("RIFF", Encoding.ASCII.GetString(file, 0, 4));
        Assert.Equal("WAVE", Encoding.ASCII.GetString(file, 8, 4));
        Assert.Equal(44 + 4 * samples.Length, file.Length);
    }

    [Fact]
    public void A_control_moved_by_a_phrase_changes_the_samples_and_leaves_the_phrase_as_it_was()
    {
        var swell = Flow.ease(Ease.smooth, Flow.lastingBeats(8.0, Flow.towards(4000.0)));
        var steering = ListModule.OfSeq(new[] { Tuple.Create(0.0, Steer.towards(Ports.cutoff, swell)) });
        var plain = Phrases.tempo(124.0, Phrases.notes(Support.Lead(), Support.Riff()));
        var steered = Phrases.tempo(124.0, Phrases.steer(steering, Phrases.notes(Support.Lead(), Support.Riff())));

        var before = SamplesOf(plain);
        var moved = SamplesOf(steered);
        var after = SamplesOf(plain);

        Assert.False(before.AsSpan().SequenceEqual(moved));
        Assert.True(before.AsSpan().SequenceEqual(after));
    }
}
