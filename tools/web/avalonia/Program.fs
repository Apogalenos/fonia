module Fonia.WebAvalonia.Program

open System
open global.Avalonia
open global.Avalonia.Browser
open global.Avalonia.Controls
open global.Avalonia.Controls.ApplicationLifetimes
open global.Avalonia.Themes.Simple
open Fonia
open Fonia.Ui

/// <summary>
/// The button of the page, in the middle of its window, which plays a system sound by its name.
/// </summary>
/// <returns>The button.</returns>
let private button () =
    let made = Button(Width = 200.0, Height = 80.0, Content = "Tap")
    Sound.SetOnClick(made, SystemSoundName.Tap)
    made.Click.Add(fun _ -> Console.WriteLine "PAGE-CLICKED")
    made

/// <summary>
/// The application: Avalonia asks for a class.
/// </summary>
type Page() =
    inherit Application()

    /// <summary>
    /// Adds the theme.
    /// </summary>
    override this.Initialize() = this.Styles.Add(SimpleTheme())

    /// <summary>
    /// Shows the button.
    /// </summary>
    override this.OnFrameworkInitializationCompleted() =
        match this.ApplicationLifetime with
        | :? ISingleViewApplicationLifetime as single -> single.MainView <- button ()
        | _ -> ()

        base.OnFrameworkInitializationCompleted()

/// <summary>
/// Starts the application with the one line a program writes.
/// </summary>
/// <returns>Zero.</returns>
[<EntryPoint>]
let main _ =
    AppBuilder.Configure<Page>().UseFonia().StartBrowserAppAsync("out") |> ignore
    0
