module Fonia.Ui.Tests.NamesTests

open System
open Xunit
open Fonia
open Fonia.Ui

/// <summary>
/// The names a XAML file may use are exactly the names of the system sounds, in the same order, so that the two lists cannot drift apart.
/// </summary>
[<Fact>]
let ``the XAML names are the system sounds`` () =
    let named =
        Enum.GetNames<SystemSoundName>()
        |> Array.map (fun name -> string (Char.ToLowerInvariant name[0]) + name.Substring 1)
        |> List.ofArray

    Assert.Equal<string list>(SystemSound.all |> List.map fst, named)

/// <summary>
/// Every name of the enumeration gives the sound of the list under that name.
/// </summary>
[<Fact>]
let ``every XAML name gives its system sound`` () =
    let values = Enum.GetValues<SystemSoundName>() |> List.ofArray

    for value, (_, sound) in List.zip values SystemSound.all do
        Assert.True((Placement.soundOf value = Some sound), $"{value} did not give its sound")

/// <summary>
/// A value outside the list gives no sound.
/// </summary>
[<Fact>]
let ``a value outside the list gives no sound`` () =
    Assert.True((Placement.soundOf (enum<SystemSoundName> -1) |> Option.isNone))
    Assert.True((Placement.soundOf (enum<SystemSoundName> 56) |> Option.isNone))
