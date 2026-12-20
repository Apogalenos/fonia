module Fonia.Ui.Tests.FuncUITests

open Fonia
open global.Avalonia
open global.Avalonia.Controls
open global.Avalonia.Headless.XUnit
open global.Avalonia.Interactivity
open global.Avalonia.VisualTree
open global.Avalonia.FuncUI
open global.Avalonia.FuncUI.DSL
open Fonia.Ui.FuncUI
open System.Linq
open Xunit
open Fonia.Ui.Tests.HeadlessTests
open Fonia.Play.Tests.PlacedOutputSupport

/// <summary>
/// A click on a FuncUI button that carries the attribute fires its sound from the button's place in its window: more level on the right loudspeaker for a button at the right.
/// </summary>
[<AvaloniaFact>]
let ``a click on a FuncUI button with the attribute sounds louder on the right loudspeaker`` () =
    let output, source = applicationOutput ()

    let view =
        Canvas.create
            [ Canvas.children
                  [ Button.create
                        [ Button.width 64.0
                          Button.height 64.0
                          Canvas.left 700.0
                          Canvas.top 268.0
                          Button.content "Save"
                          Button.onClickSound SystemSound.save ] ] ]

    let window = Window(Width = 800.0, Height = 600.0, Content = Component(fun _ -> view))
    window.Show()
    window.UpdateLayout()
    let button = window.GetVisualDescendants().OfType<Button>() |> Seq.head
    button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))
    let heard = pulledChannels source 2 [ 128 ] frames
    Firing.close output |> ignore
    window.Close()
    Assert.True(energyOf 2 1 heard > 2.0 * energyOf 2 0 heard, "the right button was not louder on the right")

/// <summary>
/// The line the README shows for FuncUI compiles as printed and makes a button view, and the README shows that very line.
/// </summary>
[<Fact>]
let ``the FuncUI line of the README compiles as printed`` () =
    let printed = Button.create [ Button.content "Save"; Button.onClickSound SystemSound.save ]
    Assert.NotNull(box printed)

    let rec upwards (folder: string) =
        match System.IO.File.Exists(System.IO.Path.Combine(folder, "README.md")) with
        | true -> folder
        | false -> upwards (System.IO.Path.GetDirectoryName folder)

    let readme = System.IO.File.ReadAllText(System.IO.Path.Combine(upwards System.AppContext.BaseDirectory, "README.md"))
    Assert.Contains("```fsharp funcui\nButton.create [ Button.content \"Save\"; Button.onClickSound SystemSound.save ]\n```", readme)
