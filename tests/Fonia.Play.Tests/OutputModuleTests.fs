module Fonia.Play.Tests.OutputModuleTests

open Xunit
open Fonia
open Fonia.Device
open Fonia.Play.Tests.OutputSupport

/// <summary>
/// A simulated device is described with its name, its rate and its channels, and following it never finds a change.
/// </summary>
[<Fact>]
let ``a simulated device is described by its rate and channels`` () =
    let describer = Describers.simulated 48000 2

    match describer.Describe() with
    | Error fault -> failwith $"%A{fault}"
    | Ok details ->
        same (Some "Simulated output") details.DeviceName
        same Virtual details.Connection
        same (Some 48000<Hz>) details.Frequency
        same (Some 2) details.HardwareChannels
        same (Some 3072000L) (OutputDescription.bitRate details)

    let told = ref 0
    let stopping = describer.Follow(fun _ -> told.Value <- told.Value + 1)
    same true stopping.IsOk
    stopping |> Result.iter (fun stop -> stop ())
    same 0 told.Value

/// <summary>
/// The levels a program reads are those of the output's own device.
/// </summary>
[<Fact>]
let ``the levels read by the surface are those of the output`` () =
    let device, _ = drivenDevice ()

    match Firing.over settings ignore device with
    | Error fault -> failwith $"%A{fault}"
    | Ok output ->
        same (Firing.levels output) (output |> Output.levels)
        same -120.0<dB> Output.floorLevel
        Firing.close output |> ignore
