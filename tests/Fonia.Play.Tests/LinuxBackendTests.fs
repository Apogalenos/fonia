module Fonia.Play.Tests.LinuxBackendTests

open System
open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// A source of one channel that gives the numbers one, two, three and so on, one for each frame, up to a limit.
/// </summary>
/// <param name="limit">The frames it can give in all.</param>
/// <returns>The source.</returns>
let oneChannel limit =
    let given = ref 0

    { new IFrameSource with
        /// <summary>Gives the next numbers, one for each frame.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The whole frames given.</returns>
        member _.Fill target =
            let frames = min target.Length (limit - given.Value)

            for index in 0 .. frames - 1 do
                target[index] <- float32 (given.Value + index + 1)

            given.Value <- given.Value + frames
            frames }

/// <summary>
/// The stereo samples of a one-channel sequence copied to both channels, starting at a frame index.
/// </summary>
/// <param name="frames">The frames.</param>
/// <param name="first">The index of the first frame.</param>
/// <returns>The interleaved stereo samples.</returns>
let spreadOf frames first =
    Array.init (frames * 2) (fun index -> float32 (first + index / 2 + 1))

/// <summary>
/// Opening through the Linux backend over a working server gives a one-channel device with the server's calls made and no ALSA call, and releasing it disconnects.
/// </summary>
[<Fact>]
let ``opening through the Linux backend spreads one channel and release disconnects`` () =
    let pulse = make working
    let alsa = makeAlsa alsaWorking
    let backend = Backends.linuxOver pulse.Calls alsa.AlsaCalls 48000 1.0f

    match backend.Open automatic with
    | Ok opened ->
        try
            same 1 opened.Playing.Granted.GrantedChannels
            same 1 opened.Playing.Offered.ChannelsOffered
            same [ "connect"; "server"; "sink:fonia" ] (pulse.Log ())
            same [] (alsa.Log ())
        finally
            opened.Release ()

        same [ "connect"; "server"; "sink:fonia"; "disconnect" ] (pulse.Log ())
        same [] (alsa.Log ())
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// Playing through the Linux backend copies every frame of the one-channel source to both channels of the server's span, answers the frames asked, and counts the frames given over two blocks.
/// </summary>
[<Fact>]
let ``playing through the Linux backend spreads the one channel to both and counts the frames`` () =
    let pulse = make working
    let alsa = makeAlsa alsaWorking
    let backend = Backends.linuxOver pulse.Calls alsa.AlsaCalls 48000 1.0f

    match backend.Open automatic with
    | Ok opened ->
        try
            let source = oneChannel 100000
            same (Ok()) (opened.Playing.Start source)
            let first = 7
            let firstBuffer = Array.create (first * 2) 9.0f
            let firstAnswered = pulse.Serve.Fill(Span<float32>(firstBuffer))
            same first firstAnswered
            same (spreadOf first 0) firstBuffer
            same (int64 first) (opened.FramesPlayed ())
            let second = 13
            let secondBuffer = Array.create (second * 2) 9.0f
            let secondAnswered = pulse.Serve.Fill(Span<float32>(secondBuffer))
            same second secondAnswered
            same (spreadOf second first) secondBuffer
            same (int64 (first + second)) (opened.FramesPlayed ())
        finally
            opened.Playing.Stop () |> ignore
            opened.Release ()
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// When the server cannot connect the Linux backend opens on ALSA and the ALSA log names the probe, and when neither answers the refusal carries both faults.
/// </summary>
[<Fact>]
let ``when the server does not answer ALSA opens, and when neither answers the refusal carries both faults`` () =
    let pulseFailure = failing Connect ConnectionRefused
    let pulse = make { working with Connecting = Error pulseFailure }
    let alsa = makeAlsa alsaWorking
    let backend = Backends.linuxOver pulse.Calls alsa.AlsaCalls 48000 1.0f

    match backend.Open automatic with
    | Ok opened ->
        try
            same [ "probe:default" ] (alsa.Log ())
        finally
            opened.Release ()
    | other -> Assert.Fail $"%A{other}"

    let alsaFailure = alsaFailing ProbeDevice NoSuchFile
    let pulse = make { working with Connecting = Error pulseFailure }
    let alsa = makeAlsa { alsaWorking with ProbeAnswer = Error alsaFailure }
    let backend = Backends.linuxOver pulse.Calls alsa.AlsaCalls 48000 1.0f

    match backend.Open automatic with
    | Error(LinuxRefused nothing) ->
        same (CouldNotOpen pulseFailure) nothing.PulseFault
        same (AlsaCouldNotOpen alsaFailure) nothing.AlsaFault
    | other -> Assert.Fail $"%A{other}"
