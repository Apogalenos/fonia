module Fonia.WindowsKit.Facts

open Fonia.Device.Windows

/// <summary>
/// The name of a Windows by the version number the system reports.
/// </summary>
/// <param name="major">The major number of the version: 10 for Windows 10 and 11.</param>
/// <param name="build">The build number.</param>
/// <returns>Windows 11 from build 22000 of version 10, Windows 10 for the rest of version 10, and the plain version otherwise.</returns>
/// <remarks>Windows 11 reports major version 10, and its first build is 22000.</remarks>
let windowsName major build =
    match major, build with
    | 10, number when number >= 22000 -> "Windows 11"
    | 10, _ -> "Windows 10"
    | _ -> $"a Windows of version {major}"

/// <summary>
/// What the program could read of the default output device, in words.
/// </summary>
/// <param name="reading">What the backend's own read of the default endpoint answered.</param>
/// <returns>The lines that say the device's identifier, its mix format and its default period, or why none could be read.</returns>
let endpointLines reading =
    match reading with
    | Ok found ->
        [ $"default output device: {found.EndpointId}"
          $"default format: {found.Mix.Channels} channels at {found.Mix.Rate} Hz, {found.Mix.ContainerBits} bit container, {found.Mix.ValidBits} valid bits, {SampleKind.name found.Mix.Samples}"
          $"default period: {float found.DefaultPeriod / 10000.0:F2} ms, minimum {float found.MinimumPeriod / 10000.0:F2} ms" ]
    | Error { FailedCall = call; Outcome = LibraryAbsent } -> [ $"default output device: not read, the library {Call.library call} is not on this computer (library absent)" ]
    | Error failure -> [ $"default output device: not read, %A{failure.Outcome} in {Call.name failure.FailedCall}" ]

/// <summary>
/// The facts of the machine as lines of text.
/// </summary>
/// <param name="operatingSystem">The operating system's own description.</param>
/// <param name="architecture">The architecture of this program, as text.</param>
/// <param name="runtime">The runtime's description.</param>
/// <param name="isWindows">Whether the system is Windows.</param>
/// <param name="major">The major number of the system's version.</param>
/// <param name="build">The build number of the system's version.</param>
/// <param name="reading">What the backend's own read of the default endpoint answered.</param>
/// <returns>The lines, first the system and the program, then the device.</returns>
let lines operatingSystem architecture runtime isWindows major build reading =
    [ $"computer: {operatingSystem}"
      (match isWindows with
       | true -> $"Windows: {windowsName major build}, build {build}"
       | false -> "Windows: this computer is not running Windows")
      $"this program: {architecture}, {runtime}" ]
    @ endpointLines reading
