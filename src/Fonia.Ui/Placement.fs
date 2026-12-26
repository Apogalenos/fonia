namespace Fonia.Ui

open Fonia

module Placement =

    /// <summary>
    /// The sound of a system sound name, taken from the list of system sounds by the name with a small first letter.
    /// </summary>
    /// <param name="name">The name a XAML file gives.</param>
    /// <returns>The sound, or nothing for a name the list does not hold (a test keeps the two lists the same).</returns>
    let soundOf name =
        let text = string name
        let wanted = string (System.Char.ToLowerInvariant text[0]) + text.Substring 1

        SystemSound.all |> List.tryFind (fun (known, _) -> known = wanted) |> Option.map snd

    /// <summary>
    /// A sound at a strength.
    /// </summary>
    /// <param name="strength">The strength a XAML file gives.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound, softer or stronger or as it is.</returns>
    let strengthened strength sound =
        match strength with
        | SoundStrength.Soft -> sound |> Strength.soft
        | SoundStrength.Strong -> sound |> Strength.strong
        | SoundStrength.Normal -> sound
        | _ -> sound

    /// <summary>
    /// A control in its window, from the numbers a toolkit gives.
    /// </summary>
    /// <param name="windowWidth">The width of the window.</param>
    /// <param name="windowHeight">The height of the window.</param>
    /// <param name="left">The distance of the control's left edge from the window's.</param>
    /// <param name="top">The distance of the control's top edge from the window's.</param>
    /// <param name="width">The width of the control.</param>
    /// <param name="height">The height of the control.</param>
    /// <returns>The control, whose window starts at zero.</returns>
    let controlOf windowWidth windowHeight left top width height =
        { Window = Region.ofSize windowWidth windowHeight
          Bounds =
            { Left = left
              Top = top
              Width = width
              Height = height } }

    /// <summary>
    /// Why no output was opened, in words.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The reason.</returns>
    let reasonOf fault =
        match fault with
        | NoDevice(NoBackendForThisSystem system) -> $"no output for this system ({system})"
        | NoDevice(PlatformRefused(platform, reason)) -> $"{platform}: {reason}"
        | NoDevice(CoreAudioRefused _)
        | NoDevice(LinuxRefused _)
        | NoDevice(WindowsRefused _) -> "the system's default output could not be opened"
        | NoStandardLayout channels -> $"the output has {channels} channels, which is no standard layout"
        | DeviceRefused refused -> "the device refused: " + Fonia.Device.DeviceFault.describe refused
        | SongRefused _
        | SoundRefused _
        | NotPrepared _
        | PlayerRefused _
        | PlaybackStalled _
        | DeviceEndedPlaying _
        | PlayerNotStopped _
        | RecordingRefused _ -> "the player did not start"
