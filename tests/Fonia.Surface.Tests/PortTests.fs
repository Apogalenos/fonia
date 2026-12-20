module Fonia.Surface.Tests.PortTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Primitives
open Fonia.Surface.Tests.Support

/// <summary>
/// The patch the older surface makes of a parameter.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="role">The role.</param>
/// <param name="defaultValue">The default.</param>
/// <returns>The patch.</returns>
let private parameter name role defaultValue =
    Fonia.Synth.Synth.parameter name role defaultValue

/// <summary>
/// Whether the default of a port lies in the range of its role at a rate.
/// </summary>
/// <param name="rateHertz">The sample rate in hertz.</param>
/// <param name="role">The role of the port.</param>
/// <param name="value">The default of the port as a plain number.</param>
/// <returns>True when the default is within the lowest and the highest value of the role.</returns>
let private inRange rateHertz role value =
    match SampleRate.create rateHertz with
    | Error fault -> failwith $"rate refused: %A{fault}"
    | Ok rate ->
        let range = (Parameter.specification rate role).Range
        value >= range.Lowest && value <= range.Highest

/// <summary>
/// Checks that each standard port is the older parameter of its name, role and default.
/// </summary>
[<Fact>]
let ``each standard port makes the patch of the older parameter of its name, role and default`` () =
    samePatch (parameter "pitch" Frequency 440.0) (Port.patch Port.pitch)
    samePatch (parameter "level" Level 1.0) (Port.patch Port.level)
    samePatch (parameter "cutoff" Frequency 1000.0) (Port.patch Port.cutoff)

/// <summary>
/// Checks that a custom port is the older parameter of its name and its role.
/// </summary>
[<Fact>]
let ``a custom port makes the patch of the older parameter of its name`` () =
    samePatch (parameter "grit" Frequency 440.0) (Port.patch (Port.hertz "grit"))
    samePatch (parameter "grit" Factor 1.0) (Port.patch (Port.dimensionless "grit"))

/// <summary>
/// Checks that the default of a port is changed by record copy and reaches the patch.
/// </summary>
[<Fact>]
let ``the default of a port changed by record copy reaches the patch`` () =
    samePatch (parameter "cutoff" Frequency 800.0) (Port.patch { Port.cutoff with Default = 800.0<Hz> })
    samePatch (parameter "grit" Factor 0.25) (Port.patch { Port.dimensionless "grit" with Default = 0.25 })

/// <summary>
/// Checks that the default of each standard port is inside the range of its role at the usual rates.
/// </summary>
[<Fact>]
let ``the default of each standard port is inside the range of its role at every usual rate`` () =
    for rate in [ 22050; 44100; 48000; 96000 ] do
        same true (inRange rate Port.pitch.Role (float Port.pitch.Default))
        same true (inRange rate Port.level.Role (float Port.level.Default))
        same true (inRange rate Port.cutoff.Role (float Port.cutoff.Default))

/// <summary>
/// Checks that the range check bites: a default beyond the range of its role is outside it.
/// </summary>
[<Fact>]
let ``a default beyond the range of its role is outside it`` () =
    same false (inRange 48000 Port.pitch.Role (float ({ Port.pitch with Default = 1.0e9<Hz> }).Default))
    same false (inRange 48000 Port.level.Role (float ({ Port.level with Default = infinity }).Default))

/// <summary>
/// Checks that two standard ports of one unit are different values and of different unit are different types.
/// </summary>
[<Fact>]
let ``the standard ports are distinct values`` () =
    same false (Port.pitch = Port.cutoff)
    same "pitch" Port.pitch.Name
    same "level" Port.level.Name
    same "cutoff" Port.cutoff.Name

/// <summary>
/// Checks the example of Port.hertz.
/// </summary>
[<Fact>]
let ``the example of Port.hertz runs`` () =
    let grit = Port.hertz "grit"
    same "grit" grit.Name

/// <summary>
/// Checks the example of Port.dimensionless.
/// </summary>
[<Fact>]
let ``the example of Port.dimensionless runs`` () =
    let grit = Port.dimensionless "grit"
    same "grit" grit.Name

/// <summary>
/// Checks the example of Port.patch.
/// </summary>
[<Fact>]
let ``the example of Port.patch runs`` () =
    let patch = Port.pitch |> Port.patch
    samePatch (parameter "pitch" Frequency 440.0) patch
