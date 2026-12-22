namespace Fonia

open System
open System.Runtime.InteropServices
open Fonia.Device
open Fonia.Device.CoreAudio

/// <summary>
/// How the default output of a system is described and followed: the port through which `Output` asks.
/// </summary>
[<NoEquality; NoComparison>]
type Describing =
    {
        /// Reads the details of the default output device, opening and starting nothing.
        Describe: unit -> Result<OutputDescription, DescriptionFault>
        /// Tells the details again when they change, and returns what stops the telling.
        Follow: (Result<OutputDescription, DescriptionFault> -> unit) -> Result<unit -> unit, DescriptionFault>
    }

module Describers =

    /// <summary>
    /// The describer of macOS: Core Audio's properties, followed by its listeners.
    /// </summary>
    /// <returns>The describer.</returns>
    let coreAudio () =
        { Describe = CoreAudioDescription.describeWith System.description
          Follow = CoreAudioDescription.followWith System.description }

    /// <summary>
    /// A describer of a system that tells no change itself: following it reads the details once a second.
    /// </summary>
    /// <param name="describe">What reads the details.</param>
    /// <returns>The describer.</returns>
    let private polled describe =
        { Describe = describe
          Follow = Following.every 1000 describe }

    /// <summary>
    /// The describer of Linux: the sound server's account of its default sink, and ALSA's when no server answers.
    /// </summary>
    /// <returns>The describer.</returns>
    let linux () =
        polled (Fonia.Device.Linux.LinuxDescription.describeWith Fonia.Device.Linux.DescriptionSystem.calls)

    /// <summary>
    /// The describer of Windows: the default render endpoint's properties.
    /// </summary>
    /// <returns>The describer.</returns>
    let windows () =
        polled (Fonia.Device.Windows.WindowsDescription.describeWith Fonia.Device.Windows.System.description)

    /// <summary>
    /// The describer of a simulated device that makes no sound.
    /// </summary>
    /// <param name="rate">The rate it states, in hertz.</param>
    /// <param name="channels">The channels it states.</param>
    /// <returns>The describer, whose following never finds a change.</returns>
    let simulated rate channels =
        let describe () =
            Ok
                { OutputDescription.unstated () with
                    DeviceName = Some "Simulated output"
                    Connection = Virtual
                    Frequency = Some(rate * 1<Hz>)
                    HardwareSamples = FloatingSamples 32
                    HardwareChannels = Some channels
                    Program =
                        Some
                            { ProgramFrequency = rate * 1<Hz>
                              ProgramChannels = channels
                              ProgramSamples = FloatingSamples 32 } }

        { Describe = describe
          Follow = fun _ -> Ok ignore }

    /// <summary>
    /// The describer of the running system.
    /// </summary>
    /// <returns>The simulated one when FONIA_DEVICE names one, the system's otherwise; a system with none answers that there is no description for it.</returns>
    let forThisSystem () =
        match Environment.GetEnvironmentVariable "FONIA_DEVICE" with
        | Backends.SimulatedWith(rate, channels) -> simulated rate channels
        | _ ->
            match OperatingSystem.IsMacOS(), OperatingSystem.IsLinux(), OperatingSystem.IsWindows() with
            | true, _, _ -> coreAudio ()
            | _, true, _ -> linux ()
            | _, _, true -> windows ()
            | false, false, false ->
                let absent () =
                    Error(NoDescriptionForThisSystem RuntimeInformation.OSDescription)

                { Describe = absent
                  Follow = fun _ -> absent () }
