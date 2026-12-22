namespace Fonia

open Fonia.Device

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Output =

    let floorLevel = OutputLevels.floorLevel

    /// <summary>
    /// The details of the default output device: its name, chip, connection, frequency, format, buffer and delay, as far as the system states them.
    /// </summary>
    /// <returns>The details, or why there are none. It opens and starts nothing and makes no sound.</returns>
    /// <remarks>Set the environment variable FONIA_DEVICE to simulated: and a rate to read a simulated device.</remarks>
    /// <example>
    /// <code lang="fsharp">
    /// let details = Output.describe ()
    /// </code>
    /// </example>
    let describe () = (Describers.forThisSystem ()).Describe()

    /// <summary>
    /// The level of every channel of an open output over the last fifty milliseconds: peak and root mean square, in decibels of full scale.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>A level for each channel of the device; every channel reads the floor, -120 dB, when nothing plays and once the output is closed.</returns>
    /// <remarks>Call it from any thread, as often as wanted; reading never disturbs playing.</remarks>
    /// <example>
    /// <code lang="fsharp">
    /// let output = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    /// let levels = output |> Output.levels
    /// </code>
    /// </example>
    let levels output = Firing.levels output

    /// <summary>
    /// Tells the details of the default output again each time they change.
    /// </summary>
    /// <param name="notify">What is given the new details, or why there are none.</param>
    /// <returns>What stops the telling, or why changes cannot be followed.</returns>
    /// <remarks>The program is told on a thread that is not its own, once for each change that alters the details, never after the stop has returned.</remarks>
    /// <example>
    /// <code lang="fsharp">
    /// let stopped = Output.follow (fun now -> printfn $"%A{now}") |> Result.map (fun stop -> stop ())
    /// </code>
    /// </example>
    let follow notify = (Describers.forThisSystem ()).Follow notify
