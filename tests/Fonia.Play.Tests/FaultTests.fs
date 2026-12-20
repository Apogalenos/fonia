module Fonia.Play.Tests.FaultTests

open Xunit
open Fonia
open Fonia.Device
open Fonia.Music
open Fonia.Play.Tests.PacedDevice
open Fonia.Play.Tests.PlayTests

/// <summary>
/// A system with no backend is a typed fault carrying the system's name, and nothing is thrown.
/// </summary>
[<Fact>]
let ``no backend is a typed fault`` () =
    let none = { Open = fun _ -> Error(NoBackendForThisSystem "a system of the test") }
    same (Error(NoDevice(NoBackendForThisSystem "a system of the test"))) (Playing.score none settings song)
    same (Error(NoDevice(NoBackendForThisSystem "a system of the test"))) (Playing.sound none settings (Synth.sawAt 440.0<Hz>))

/// <summary>
/// A device the system refuses is the backend's own fault, carried.
/// </summary>
[<Fact>]
let ``a device the platform refuses is its fault carried`` () =
    let refusing = { Open = fun _ -> Error(PlatformRefused("test", "no sound card")) }
    same (Error(NoDevice(PlatformRefused("test", "no sound card")))) (Playing.score refusing settings song)

/// <summary>
/// A phrase that does not compile is refused with every fault, the device is opened and released, and nothing is played.
/// </summary>
[<Fact>]
let ``a phrase with no tempo is refused and the device is released`` () =
    let device = paced 48000 true
    let untimed = Phrase.note (Synth.saw Port.pitch) A4 1.0<beat>

    match Playing.score device.Backend settings untimed with
    | Error(SongRefused faults) -> same true (not (List.isEmpty faults))
    | other -> Assert.Fail $"expected the song refused but got %A{other}"

    same 1 (device.Opened())
    same 1 (device.Released())
    same 0 (device.Heard().Length)

/// <summary>
/// A sound with a length in beats and no tempo is refused as a sound.
/// </summary>
[<Fact>]
let ``a sound that does not compile is refused as a sound`` () =
    let device = paced 48000 true
    let echoed = Synth.sawAt 440.0<Hz> |> Delay.echo Delay.dotted

    match Playing.sound device.Backend settings echoed with
    | Error(SoundRefused faults) -> same true (not (List.isEmpty faults))
    | other -> Assert.Fail $"expected the sound refused but got %A{other}"

    same 1 (device.Released())

/// <summary>
/// A device that never takes a frame stalls the playing, which is a typed fault after the patience is spent, and the device is released.
/// </summary>
[<Fact>]
let ``a device that never asks is a stall and is released`` () =
    let device = paced 48000 false
    let impatient = { settings with PatienceSeconds = 0.3 }

    match Playing.score device.Backend impatient song with
    | Error(PlaybackStalled(played, wanted)) ->
        same 0L played
        same true (wanted > 0)
    | other -> Assert.Fail $"expected a stall but got %A{other}"

    same 1 (device.Released())

/// <summary>
/// A device that is gone or faulted while it is asked to play ends the playing at once, with its state carried, and is released.
/// </summary>
[<Fact>]
let ``a device that ends while playing is a typed fault carrying its state`` () =
    let patient = { settings with PatienceSeconds = 30.0 }

    for state in [ Gone; Faulted("InvalidOperationException", "the source broke") ] do
        let clock = System.Diagnostics.Stopwatch.StartNew()

        match Playing.score { Open = (endingAs 48000 state).Open } patient song with
        | Error(DeviceEndedPlaying(ended, played)) ->
            same state ended
            same 0L played
        | other -> Assert.Fail $"expected the device ended but got %A{other}"

        same true (clock.Elapsed.TotalSeconds < 5.0)

/// <summary>
/// A device that waits for a gesture or is interrupted is not ended: it stalls, as a device that never asks does.
/// </summary>
[<Fact>]
let ``a device that waits or is interrupted is a stall and not an end`` () =
    let impatient = { settings with PatienceSeconds = 0.3 }

    for state in [ WaitingForGesture; Interrupted ] do
        match Playing.score (endingAs 48000 state) impatient song with
        | Error(PlaybackStalled(played, _)) -> same 0L played
        | other -> Assert.Fail $"expected a stall but got %A{other}"

/// <summary>
/// The environment variable names a simulated device only as the word, a colon and a positive rate of at most seven digits.
/// </summary>
[<Fact>]
let ``the simulated device is named by a word, a colon and a rate`` () =
    let rateOf text =
        match text with
        | Backends.Simulated rate -> Some rate
        | _ -> None

    same (Some 48000) (rateOf "simulated:48000")
    same (Some 1) (rateOf "simulated:1")
    same (Some 9999999) (rateOf "simulated:9999999")
    same None (rateOf "simulated")
    same None (rateOf "simulated:")
    same None (rateOf "simulated:0")
    same None (rateOf "simulated:48000x")
    same None (rateOf "simulated:99999999")
    same None (rateOf "")
    same None (rateOf null)
