module Fonia.Ui.Tests.SampleTests

open System
open System.Diagnostics
open System.IO
open System.Linq
open global.Avalonia
open global.Avalonia.Controls
open global.Avalonia.Headless.XUnit
open global.Avalonia.Interactivity
open global.Avalonia.VisualTree
open Xunit
open Fonia
open Fonia.Ui
open Fonia.Ui.Tests.HeadlessTests
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PlacedOutputSupport

/// <summary>
/// The root folder of the repository, found upwards from the test's own folder.
/// </summary>
/// <returns>The folder that holds README.md.</returns>
let private repositoryRoot () =
    let rec upwards (folder: string) =
        match File.Exists(Path.Combine(folder, "README.md")) with
        | true -> folder
        | false -> upwards (Path.GetDirectoryName folder)

    upwards AppContext.BaseDirectory

/// <summary>
/// The text of the fenced blocks of the README that carry a tag.
/// </summary>
/// <param name="tag">The info string of the fence.</param>
/// <returns>The text of each block, in the order of the page.</returns>
let private blocksTagged tag =
    let lines = File.ReadAllLines(Path.Combine(repositoryRoot (), "README.md")) |> List.ofArray
    let opening = "```" + tag

    let rec collect rest found =
        match rest with
        | [] -> List.rev found
        | line :: after when line = opening ->
            let body = after |> List.takeWhile (fun each -> each <> "```")
            collect (List.skipWhile (fun each -> each <> "```") after |> List.tail) (String.concat "\n" body :: found)
        | _ :: after -> collect after found

    collect lines []

/// <summary>
/// The XAML block of the README is the window of the sample, character for character, and the application line is in the sample's code.
/// </summary>
[<Fact>]
let ``the XAML and the application line of the README are the sample's`` () =
    let xaml = File.ReadAllText(Path.Combine(repositoryRoot (), "samples", "Fonia.Ui.Sample", "MainWindow.axaml"))
    Assert.Equal<string list>([ xaml.TrimEnd('\n') ], blocksTagged "xml app")
    let code = File.ReadAllText(Path.Combine(repositoryRoot (), "samples", "Fonia.Ui.Sample", "App.cs"))
    let printed = blocksTagged "csharp app" |> List.filter (fun block -> block.Contains "AppBuilder")
    Assert.Equal<string list>([ "AppBuilder.Configure<App>().UsePlatformDetect().UseFonia();" ], printed)
    Assert.Contains("AppBuilder.Configure<App>().UsePlatformDetect().UseFonia();", code)
    Assert.NotNull(Sample.Platform.Build())

/// <summary>
/// The window the README shows has the properties its XAML names, and a click on each button fires a sound onto the application's output.
/// </summary>
[<AvaloniaFact>]
let ``the window of the README has the sounds it names and each button plays`` () =
    let output, source = applicationOutput ()
    let window = Sample.MainWindow()
    window.Show()
    window.UpdateLayout()
    let buttons = window.GetVisualDescendants().OfType<Button>() |> List.ofSeq
    Assert.Equal(3, List.length buttons)
    let named content = buttons |> List.find (fun button -> string button.Content = content)
    Assert.Equal(SystemSoundName.Save, Fonia.Ui.Sound.GetOnClick(named "Save"))
    Assert.Equal(SystemSoundName.Remove, Fonia.Ui.Sound.GetOnClick(named "Delete"))
    Assert.Equal(SoundStrength.Soft, Fonia.Ui.Sound.GetStrength(named "Delete"))
    Assert.True((Fonia.Ui.Sound.GetOnClickOf(named "Mine") = Sample.Sounds.Mine))

    for button in buttons do
        button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))

    let heard = pulledChannels source 2 [ 128 ] frames
    Firing.close output |> ignore
    window.Close()
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) heard, "the clicks were silent")

/// <summary>
/// In the placed window of the sample, a click on the button at the right gives more level on the right loudspeaker than on the left, one at the left the reverse, and the large button sounds at the stated lower pitch than the small one in the centre.
/// </summary>
[<AvaloniaFact>]
let ``in the placed window a button at the right sounds to the right and a large one sounds lower`` () =
    let heardFrom name =
        let output, source = applicationOutput ()
        let window = Sample.PlacedWindow()
        window.Show()
        window.UpdateLayout()
        let button = window.GetVisualDescendants().OfType<Button>() |> Seq.find (fun each -> each.Name = name)
        button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))
        let heard = pulledChannels source 2 [ 128 ] frames
        Firing.close output |> ignore
        window.Close()
        heard

    let atRight, atLeft = heardFrom "Right", heardFrom "Left"
    Assert.True(energyOf 2 1 atRight > 2.0 * energyOf 2 0 atRight, "the button at the right was not louder on the right")
    Assert.True(energyOf 2 0 atLeft > 2.0 * energyOf 2 1 atLeft, "the button at the left was not louder on the left")
    let crossings samples = crossingsOf (samples |> Array.indexed |> Array.filter (fun (index, _) -> index % 2 = 0) |> Array.map snd)
    let ratio = float (crossings (heardFrom "Large")) / float (crossings (heardFrom "Small"))
    Assert.True(ratio < 0.95 && ratio > 0.0, $"the large button was not lower: {ratio}")

/// <summary>
/// Builds a small project of the XAML compiler beside the built library, with a name given to the sound of one button.
/// </summary>
/// <param name="name">The folder of the project.</param>
/// <param name="soundName">The name written in the XAML.</param>
/// <returns>The exit code of the build and what it printed.</returns>
let private buildWithName name soundName =
    let folder = Path.Combine(AppContext.BaseDirectory, "xaml-builds", name)

    match Directory.Exists folder with
    | true -> Directory.Delete(folder, true)
    | false -> ()

    Directory.CreateDirectory folder |> ignore
    let root = repositoryRoot ()

    File.WriteAllText(
        Path.Combine(folder, "Check.csproj"),
        $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><TargetFramework>net10.0</TargetFramework><NoWarn>NU1603</NoWarn></PropertyGroup>
  <ItemGroup>
    <ProjectReference Include="{root}/src/Fonia.Ui/Fonia.Ui.fsproj" />
    <PackageReference Include="Avalonia" />
  </ItemGroup>
</Project>"""
    )

    File.WriteAllText(
        Path.Combine(folder, "nuget.config"),
        """<configuration><packageSources><clear /><add key="cache" value="{0}" /></packageSources><packageSourceMapping><clear /></packageSourceMapping></configuration>"""
            .Replace("{0}", Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.UserProfile, ".nuget", "packages"))
    )

    File.WriteAllText(
        Path.Combine(folder, "Window.axaml"),
        $"""<Window xmlns="https://github.com/avaloniaui" xmlns:x="http://schemas.microsoft.com/winfx/2006/xaml" xmlns:fonia="clr-namespace:Fonia.Ui;assembly=Fonia.Ui" x:Class="Check.Window">
  <Button Content="Save" fonia:Sound.OnClick="{soundName}" />
</Window>"""
    )

    File.WriteAllText(Path.Combine(folder, "Window.axaml.cs"), "namespace Check; public partial class Window : Avalonia.Controls.Window { public Window() { InitializeComponent(); } }")

    let project = Path.Combine(folder, "Check.csproj")
    let info = ProcessStartInfo("dotnet", $"build -c Release \"{project}\"", WorkingDirectory = folder, RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false)
    info.Environment["AVALONIA_TELEMETRY_OPTOUT"] <- "1"
    info.Environment["DOTNET_NOLOGO"] <- "1"
    use started = Process.Start info
    let output = started.StandardOutput.ReadToEndAsync()
    let errors = started.StandardError.ReadToEndAsync()
    started.WaitForExit()
    started.ExitCode, output.Result + errors.Result

/// <summary>
/// A XAML file that names a system sound builds, and the same file with a misspelt name is refused by the XAML compiler.
/// </summary>
[<Fact>]
let ``a misspelt sound name fails the XAML compilation`` () =
    let goodCode, goodOutput = buildWithName "good" "Save"
    Assert.True((goodCode = 0), $"the correct name did not build: {goodOutput}")
    let badCode, badOutput = buildWithName "misspelt" "Sav"
    Assert.True((badCode <> 0), "the misspelt name built")
    Assert.Contains("AVLN3000", badOutput)
