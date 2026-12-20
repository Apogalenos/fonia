using Avalonia;
using Avalonia.Headless;
using Fonia.Ui;

namespace Sample;

public class App : Application
{
}

public static class Platform
{
    public static AppBuilder UsePlatformDetect(this AppBuilder builder) =>
        builder.UseHeadless(new AvaloniaHeadlessPlatformOptions { UseHeadlessDrawing = true });

    public static AppBuilder Build() =>
        AppBuilder.Configure<App>().UsePlatformDetect().UseFonia();
}
