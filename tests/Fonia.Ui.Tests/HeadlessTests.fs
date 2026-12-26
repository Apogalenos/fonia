module Fonia.Ui.Tests.HeadlessTests

open global.Avalonia
open global.Avalonia.Controls
open global.Avalonia.Headless
open global.Avalonia.Headless.XUnit
open global.Avalonia.Interactivity
open Xunit
open Fonia
open Fonia.Music
open Fonia.Device
open Fonia.Place
open Fonia.Ui
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PlacedOutputSupport

/// <summary>
/// The application the headless tests run in: no drawing, no platform.
/// </summary>
type TestApplication =
    /// <summary>
    /// Builds the application of the tests.
    /// </summary>
    /// <returns>The builder.</returns>
    static member BuildAvaloniaApp() =
        AppBuilder.Configure<Application>().UseHeadless(AvaloniaHeadlessPlatformOptions(UseHeadlessDrawing = true))

[<assembly: AvaloniaTestApplication(typeof<TestApplication>)>]
do ()

let frames = 12000

/// <summary>
/// An output of two loudspeakers over a device the test drives, kept as the application's output.
/// </summary>
/// <returns>The source the device pulls from.</returns>
let applicationOutput () =
    let layout = Fonia.Device.Tests.PlayerSupport.layoutOf StandardLayout.stereo
    let device, source = drivenDeviceOf 2

    match Firing.overPlaced settings layout ignore device with
    | Ok output ->
        AppBuilderExtensions.Keep output
        output, (source ()).Value
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// A window of 800 by 600 that holds one button of a size at a place.
/// </summary>
/// <param name="left">The left edge of the button.</param>
/// <param name="top">The top edge of the button.</param>
/// <param name="width">The width of the button.</param>
/// <param name="height">The height of the button.</param>
/// <param name="decorate">Sets the sound properties of the button.</param>
/// <returns>The window and the button.</returns>
let private windowWith left top width height decorate =
    let button = Button(Width = width, Height = height)
    decorate button
    Canvas.SetLeft(button, left)
    Canvas.SetTop(button, top)
    let canvas = Canvas()
    canvas.Children.Add button
    let window = Window(Width = 800.0, Height = 600.0, Content = canvas)
    window.Show()
    window.UpdateLayout()
    window, button

/// <summary>
/// Clicks a button and gives what the device heard of it.
/// </summary>
/// <param name="button">The button.</param>
/// <param name="source">The source the device pulls from.</param>
/// <returns>The interleaved samples of two loudspeakers.</returns>
let private clicked (button: Button) source =
    button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))
    pulledChannels source 2 [ 128 ] frames

/// <summary>
/// A click on a button at the right of a window gives more level on the right loudspeaker, one at the left more on the left, and one at the centre the same on both.
/// </summary>
[<AvaloniaFact>]
let ``a click on a button at the right of the window sounds louder on the right loudspeaker`` () =
    let heardAt left =
        let output, source = applicationOutput ()
        let window, button = windowWith left 268.0 64.0 64.0 (fun each -> Fonia.Ui.Sound.SetOnClick(each, SystemSoundName.Tap))
        let heard = clicked button source
        Firing.close output |> ignore
        window.Close()
        heard

    let atRight, atLeft, atCentre = heardAt 700.0, heardAt 36.0, heardAt 368.0
    Assert.True(energyOf 2 1 atRight > 2.0 * energyOf 2 0 atRight, "the right button was not louder on the right")
    Assert.True(energyOf 2 0 atLeft > 2.0 * energyOf 2 1 atLeft, "the left button was not louder on the left")
    same (energyOf 2 0 atCentre) (energyOf 2 1 atCentre)

/// <summary>
/// A button twice as wide and as tall gives the stated lower pitch: the ratio of the crossings of zero is two to the minus a quarter.
/// </summary>
[<AvaloniaFact>]
let ``a larger button gives the stated lower pitch`` () =
    let crossingsAt size =
        let output, source = applicationOutput ()
        let window, button = windowWith (400.0 - size / 2.0) (300.0 - size / 2.0) size size (fun each -> Fonia.Ui.Sound.SetOnClickOf(each, Synth.sineNote A4))
        let heard = clicked button source
        Firing.close output |> ignore
        window.Close()
        crossingsOf (heard |> Array.indexed |> Array.filter (fun (index, _) -> index % 2 = 0) |> Array.map snd)

    let ratio = float (crossingsAt 128.0) / float (crossingsAt 64.0)
    Assert.True(abs (ratio - System.Math.Pow(2.0, -0.25)) < 0.03, $"the ratio of the crossings was {ratio}")

/// <summary>
/// The soft strength makes the click quieter than the normal one.
/// </summary>
[<AvaloniaFact>]
let ``the soft strength is quieter`` () =
    let energyWith strength =
        let output, source = applicationOutput ()

        let window, button =
            windowWith 368.0 268.0 64.0 64.0 (fun each ->
                Fonia.Ui.Sound.SetOnClick(each, SystemSoundName.Remove)
                Fonia.Ui.Sound.SetStrength(each, strength))

        let heard = clicked button source
        Firing.close output |> ignore
        window.Close()
        energyOf 2 0 heard

    Assert.True(energyWith SoundStrength.Soft < energyWith SoundStrength.Normal)

/// <summary>
/// A click on a button of the size applications use, which is not the reference size, is heard for every system sound.
/// </summary>
[<AvaloniaFact>]
let ``every system sound is heard from a wide button`` () =
    let isSilent name =
        let output, source = applicationOutput ()
        let window, button = windowWith 300.0 281.0 200.0 38.0 (fun each -> Fonia.Ui.Sound.SetOnClick(each, name))
        let heard = clicked button source
        Firing.close output |> ignore
        window.Close()
        energyOf 2 0 heard = 0.0

    same [] (System.Enum.GetValues<SystemSoundName>() |> List.ofArray |> List.filter isSilent)

/// <summary>
/// An output that opens after the window was made, as in a browser, sounds at the click, and the sound of the control was made ready without a click.
/// </summary>
[<AvaloniaFact>]
let ``a control made before the output was opened sounds once there is one`` () =
    Application.Current.Resources.Remove Sound.OutputKey |> ignore
    let window, button = windowWith 368.0 268.0 64.0 64.0 (fun each -> Fonia.Ui.Sound.SetOnClick(each, SystemSoundName.Tap))
    button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))
    let output, source = applicationOutput ()
    global.Avalonia.Threading.Dispatcher.UIThread.RunJobs()
    let silent = pulledChannels source 2 [ 128 ] frames
    same true (silent |> Array.forall (fun sample -> sample = 0.0f))
    same true (clicked button source |> Array.exists (fun sample -> sample <> 0.0f))

    match Firing.close output with
    | Ok journal -> same true (Fonia.Engine.Journal.admissions journal |> List.isEmpty |> not)
    | Error fault -> failwith $"%A{fault}"

    window.Close()
