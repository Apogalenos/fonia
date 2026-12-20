namespace Fonia.Ui

open System
open System.Runtime.CompilerServices
open Fonia
open global.Avalonia
open global.Avalonia.Controls
open global.Avalonia.Interactivity

/// <summary>
/// The attached properties by which a control of a window plays a sound when it is clicked.
/// </summary>
/// <remarks>
/// A class because Avalonia's XAML compiler reads attached properties from one. It holds no state of its own: what it registers is Avalonia's, and what it reads is the application's output.
/// </remarks>
[<AbstractClass; Sealed>]
type Sound private () =
    static let outputKey = "Fonia.Output"

    static let handled = AvaloniaProperty.RegisterAttached<Sound, AvaloniaObject, bool>("Handled", false)

    static let onClick =
        AvaloniaProperty.RegisterAttached<Sound, AvaloniaObject, SystemSoundName>("OnClick", enum<SystemSoundName> -1)

    static let onClickOf =
        AvaloniaProperty.RegisterAttached<Sound, AvaloniaObject, Fonia.Sound>("OnClickOf", Unchecked.defaultof<Fonia.Sound>)

    static let strength =
        AvaloniaProperty.RegisterAttached<Sound, AvaloniaObject, SoundStrength>("Strength", SoundStrength.Normal)

    static do
        let attach (arguments: AvaloniaPropertyChangedEventArgs) =
            match arguments.Sender with
            | :? Control as control -> Sound.Attach control
            | _ -> ()

        onClick.Changed.Subscribe attach |> ignore
        onClickOf.Changed.Subscribe attach |> ignore
        strength.Changed.Subscribe attach |> ignore

    /// <summary>
    /// The key under which the application's resources hold its one output.
    /// </summary>
    /// <returns>The key.</returns>
    static member OutputKey = outputKey

    /// <summary>
    /// The sound a control plays, by the name of a system sound; no name is the value minus one.
    /// </summary>
    /// <returns>The property.</returns>
    static member OnClickProperty = onClick

    /// <summary>
    /// The sound a control plays, a sound of the program's own.
    /// </summary>
    /// <returns>The property.</returns>
    static member OnClickOfProperty = onClickOf

    /// <summary>
    /// How strongly the control's sound is played.
    /// </summary>
    /// <returns>The property.</returns>
    static member StrengthProperty = strength

    /// <summary>
    /// The system sound a control plays when it is clicked.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <returns>The name.</returns>
    static member GetOnClick(element: AvaloniaObject) = element.GetValue onClick

    /// <summary>
    /// Sets the system sound a control plays when it is clicked.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <param name="value">The name.</param>
    static member SetOnClick(element: AvaloniaObject, value: SystemSoundName) = element.SetValue(onClick, value) |> ignore

    /// <summary>
    /// The sound of the program's own that a control plays when it is clicked.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <returns>The sound.</returns>
    static member GetOnClickOf(element: AvaloniaObject) = element.GetValue onClickOf

    /// <summary>
    /// Sets the sound of the program's own that a control plays when it is clicked.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <param name="value">The sound.</param>
    static member SetOnClickOf(element: AvaloniaObject, value: Fonia.Sound) = element.SetValue(onClickOf, value) |> ignore

    /// <summary>
    /// How strongly a control's sound is played.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <returns>The strength.</returns>
    static member GetStrength(element: AvaloniaObject) = element.GetValue strength

    /// <summary>
    /// Sets how strongly a control's sound is played.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <param name="value">The strength.</param>
    static member SetStrength(element: AvaloniaObject, value: SoundStrength) = element.SetValue(strength, value) |> ignore

    /// <summary>
    /// The sound a control plays, as its properties say.
    /// </summary>
    /// <param name="element">The control.</param>
    /// <returns>The sound at its strength, or nothing when the control names none.</returns>
    static member SoundOf(element: AvaloniaObject) =
        let own = element.GetValue onClickOf

        match isNull (box own), Placement.soundOf (element.GetValue onClick) with
        | false, _ -> Some own
        | true, found -> found
        |> Option.map (Placement.strengthened (element.GetValue strength))

    /// <summary>
    /// The place of a control in its top-level window, from the toolkit's numbers.
    /// </summary>
    /// <param name="control">The control.</param>
    /// <returns>The control in its window, or nothing while it is not in one or has no position.</returns>
    static member ControlOf(control: Control) =
        match TopLevel.GetTopLevel control with
        | null -> None
        | window ->
            control.TranslatePoint(Point(0.0, 0.0), window)
            |> Option.ofNullable
            |> Option.map (fun origin ->
                Placement.controlOf window.ClientSize.Width window.ClientSize.Height origin.X origin.Y control.Bounds.Width control.Bounds.Height)

    /// <summary>
    /// The application's one output.
    /// </summary>
    /// <returns>The output, or nothing when the application has none (no `UseFonia`, or no device).</returns>
    static member OutputOf() =
        match Application.Current with
        | null -> None
        | application ->
            match application.Resources.TryGetValue outputKey with
            | true, (:? AudioOutput as output) -> Some output
            | _ -> None

    /// <summary>
    /// Fires the sound of a control onto the application's output, placed where the control is and pitched by its size.
    /// </summary>
    /// <param name="control">The control that was clicked.</param>
    static member Play(control: Control) =
        match Sound.OutputOf(), Sound.SoundOf control, Sound.ControlOf control with
        | None, _, _ -> ()
        | Some output, Some sound, Some placed -> Audio.fireFrom placed output sound |> ignore
        | _ -> ()

    /// <summary>
    /// Makes the sound of a control ready on the application's output and listens for its click, once.
    /// </summary>
    /// <param name="control">The control.</param>
    static member Attach(control: Control) =
        match Sound.OutputOf(), Sound.SoundOf control with
        | None, _ -> ()
        | Some ready, Some sound ->
            Audio.prepare ready sound |> ignore

            match Fonia.Pitching.steerable sound with
            | Ok steerable -> Audio.prepare ready steerable.SteeredSound |> ignore
            | Error _ -> ()
        | _ -> ()

        match control.GetValue handled with
        | true -> ()
        | false ->
            control.SetValue(handled, true) |> ignore
            control.AddHandler(Button.ClickEvent, EventHandler<RoutedEventArgs>(fun sender _ -> Sound.Play(sender :?> Control)))

/// <summary>
/// What a program writes where its application is built.
/// </summary>
[<Extension>]
type AppBuilderExtensions =

    /// <summary>
    /// Opens the default output device once for the application and closes it when the process ends.
    /// </summary>
    /// <param name="builder">The application builder.</param>
    /// <returns>The builder.</returns>
    /// <remarks>
    /// With no device the application goes on without sound: nothing is thrown at its start.
    /// </remarks>
    [<Extension>]
    static member UseFonia(builder: AppBuilder) =
        builder.AfterSetup(fun _ ->
            match Audio.openOutput () with
            | Ok output -> AppBuilderExtensions.Keep output
            | Error _ -> ())

    /// <summary>
    /// Uses an output the program has opened itself for the application, and closes it when the process ends.
    /// </summary>
    /// <param name="builder">The application builder.</param>
    /// <param name="output">The output.</param>
    /// <returns>The builder.</returns>
    [<Extension>]
    static member UseFonia(builder: AppBuilder, output: AudioOutput) =
        builder.AfterSetup(fun _ -> AppBuilderExtensions.Keep output)

    /// <summary>
    /// Keeps an output as the application's one output, to be closed when the process ends.
    /// </summary>
    /// <param name="output">The output.</param>
    static member Keep(output: AudioOutput) =
        Application.Current.Resources[Sound.OutputKey] <- output
        AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> Audio.closeOutput output |> ignore)
