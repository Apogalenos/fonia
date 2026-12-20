using Fonia;

namespace ConsumerChecks;

public class ApplicationOutputTests
{
    [Fact]
    public void The_application_output_lines_of_the_README_open_fire_and_close_over_a_simulated_device()
    {
        Environment.SetEnvironmentVariable("FONIA_DEVICE", "simulated:48000");

        var output = Audio.openOutput().ResultValue;

        var tapped = Audio.fire(output, SystemSound.tap);
        var saved = Audio.fire(output, Strength.soft(SystemSound.save));
        var closed = Audio.closeOutput(output);

        Assert.True(tapped.IsOk);
        Assert.True(saved.IsOk);
        Assert.True(closed.IsOk);
    }
}
