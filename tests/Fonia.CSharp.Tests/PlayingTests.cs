using Fonia;
using Fonia.Music;

namespace ConsumerChecks;

public class PlayingTests
{
    [Fact]
    public void The_first_sound_plays_over_the_simulated_device_and_returns_ok()
    {
        var played = Audio.play(Synth.sawNote(NoteNames.A4));

        Assert.True(played.IsOk);
    }

    [Fact]
    public void The_short_piece_plays_through_the_player_over_the_simulated_device()
    {
        var played = Score.play(Support.Piece());

        Assert.True(played.IsOk);
    }

    [Fact]
    public void A_sound_with_a_filter_and_an_echo_and_a_hall_plays()
    {
        var echoed = Delay.echo(Delay.slapback, Support.Lead());
        var hall = Reverb.hall(new HallSettings(Reverb.medium.Decay, 0.35), echoed);

        var played = Audio.play(hall);

        Assert.True(played.IsOk);
    }

    [Fact]
    public void Two_sounds_written_the_same_way_are_equal_and_a_stage_gives_a_new_sound()
    {
        var first = Support.Lead();
        var second = Support.Lead();
        var louder = Synth.level(0.5, first);

        Assert.Equal(first, second);
        Assert.True(first.Equals(second));
        Assert.NotEqual(first, louder);
    }
}
