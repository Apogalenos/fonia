using Fonia;

namespace ConsumerChecks;

public class OutputTests
{
    [Fact]
    public void The_output_is_described_and_its_levels_read_from_C_sharp_over_a_simulated_device()
    {
        Environment.SetEnvironmentVariable("FONIA_DEVICE", "simulated:48000");

        var details = OutputModule.describe().ResultValue;
        var output = Audio.openOutput().ResultValue;
        var levels = OutputModule.levels(output);
        var closed = Audio.closeOutput(output);
        var after = OutputModule.levels(output);

        Assert.Equal("Simulated output", details.DeviceName.Value);
        Assert.Single(levels.ChannelLevels);
        Assert.True(closed.IsOk);
        Assert.Equal(OutputModule.floorLevel, after.ChannelLevels.Head.PeakLevel);
    }
}
