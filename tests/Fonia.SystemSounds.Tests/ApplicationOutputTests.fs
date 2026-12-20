module Fonia.SystemSounds.Tests.ApplicationOutputTests

open System
open Xunit
open Fonia

/// <summary>
/// The lines the README shows for an application output, written as the README writes them and run over the simulated device: open once, fire two system sounds that overlap, one of them soft, and close.
/// </summary>
[<Fact>]
let ``the application output lines of the README open fire and close over a simulated device`` () =
    Environment.SetEnvironmentVariable("FONIA_DEVICE", "simulated:48000")

    let output = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

    let tapped = SystemSound.tap |> Audio.fire output
    let saved = SystemSound.save |> Strength.soft |> Audio.fire output
    let closed = output |> Audio.closeOutput

    if tapped <> Ok() || saved <> Ok() || closed <> Ok() then
        Assert.Fail $"%A{tapped} %A{saved} %A{closed}"
