module Fonia.Play.Tests.WindowsBackendTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia
open Fonia.Device
open Fonia.Music
open Fonia.Play.Tests.PlayTests
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// The stereo samples of a one-channel sequence copied to both channels, starting at the first frame.
/// </summary>
/// <param name="frames">The frames.</param>
/// <returns>The interleaved stereo samples.</returns>
let spreadOf frames =
    Array.init (frames * 2) (fun index -> float32 (index / 2 + 1))

/// <summary>
/// Opening through the Windows backend gives a one-channel device that has played no frame, and releasing it closes the endpoint.
/// </summary>
[<Fact>]
let ``opening through the Windows backend spreads one channel and release closes the endpoint`` () =
    let fake = make [] 480 builtIn
    let backend = Backends.windowsOver fake.Calls 1.0f

    try
        match backend.Open automatic with
        | Ok opened ->
            try
                same 1 opened.Playing.Granted.GrantedChannels
                same 1 opened.Playing.Offered.ChannelsOffered
                same 0L (opened.FramesPlayed ())
            finally
                opened.Release ()

            same (openingLog @ [ "ReleaseStream"; "ReleaseClient"; "CloseEvent" ]) (fake.Log ())
        | other -> Assert.Fail $"%A{other}"
    finally
        fake.Free ()

/// <summary>
/// Playing through the Windows backend copies every frame of the one-channel source to both channels of the stereo endpoint, and counts the frames given.
/// </summary>
[<Fact>]
let ``playing through the Windows backend spreads the one channel to both and counts the frames`` () =
    let fake = make [] 480 builtIn
    let backend = Backends.windowsOver fake.Calls 1.0f
    let source, _, _ = counting 100000 1

    try
        match backend.Open automatic with
        | Ok opened ->
            try
                same (Ok()) (opened.Playing.Start source)
                fake.Tick ()
                Assert.True(fake.AwaitGiven 1, "the loop gave no buffer back")
                let first = List.head (fake.Given ())
                same 480 first.Frames
                same 0 first.Flags
                same (spreadOf 480) first.Samples
                same 480L (opened.FramesPlayed ())
            finally
                opened.Playing.Stop () |> ignore
                opened.Release ()
        | other -> Assert.Fail $"%A{other}"
    finally
        fake.Free ()

/// <summary>
/// A read that fails makes opening through the Windows backend a refusal carrying the call and the outcome.
/// </summary>
[<Fact>]
let ``a failing read makes opening through the Windows backend a refusal carrying the failure`` () =
    let fake = make [ "Read", Win32Error 5 ] 480 builtIn
    let backend = Backends.windowsOver fake.Calls 1.0f

    try
        match backend.Open automatic with
        | Error(WindowsRefused refused) ->
            match refused with
            | SystemFailed failure -> same { FailedCall = ReadEndpoint; Outcome = Win32Error 5 } failure
            | MixFormatRefused _ -> Assert.Fail "the mix format was refused"
            | ClientFormatRefused _ -> Assert.Fail "the client format was refused"
            | BufferUnusable _ -> Assert.Fail "the buffer was unusable"
        | other -> Assert.Fail $"%A{other}"
    finally
        fake.Free ()

let private longSong =
    let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

    List.replicate 40 (Phrase.note tone A4 0.5<beat>)
    |> Phrase.after
    |> Phrase.tempo 240.0<bpm>

/// <summary>
/// Makes a fake whose loop is paced like a real stream: a buffer of 480 frames that is empty at every turn, signalled every ten milliseconds.
/// </summary>
/// <returns>The fake.</returns>
let private pacedFake () =
    let fake = make [] 480 builtIn

    fake.OnWait(fun _ ->
        Thread.Sleep 10
        0)

    fake

/// <summary>
/// Changes the default endpoint of the fake once it has been given fifteen blocks in which the song sounds on a thread of its own.
/// </summary>
/// <param name="fake">The fake.</param>
/// <returns>The task that makes the change.</returns>
/// <remarks>The blocks are counted, not the time: on a busy machine the song may still be in preparation after a stated time.</remarks>
let private changeEndpointSoon fake =
    Task.Run(fun () ->
        let given () = fake.Given() |> List.filter (_.Samples >> Array.exists (fun sample -> sample <> 0.0f)) |> List.length
        SpinWait.SpinUntil((fun () -> given () >= 15), TimeSpan.FromSeconds 30.0) |> ignore
        fake.Report(Ok { builtIn with EndpointId = "{0.0.0.00000000}.{other}" }))

/// <summary>
/// A default endpoint that changes while a song plays ends the playing with the device's state, gone, as soon as the host's poll has found the change, long before the song would have ended, and the endpoint is released.
/// </summary>
[<Fact>]
let ``a change of the default endpoint while a song plays ends the playing with the device gone`` () =
    let fake = pacedFake ()
    let backend = Backends.windowsOver fake.Calls 1.0f
    let polling = { settings with PollMilliseconds = 50; PatienceSeconds = 30.0 }
    let clock = Diagnostics.Stopwatch.StartNew()
    let change = changeEndpointSoon fake

    try
        match Playing.score backend polling longSong with
        | Error(DeviceEndedPlaying(state, played)) ->
            same Gone state
            same true (played > 0L && played < 48000L * 5L)
        | other -> Assert.Fail $"expected the device ended but got %A{other}"

        same true (clock.Elapsed.TotalSeconds < 5.0)
        same true (List.contains "CloseEvent" (fake.Log()))
    finally
        change.Wait()
        fake.Free()

/// <summary>
/// With the host's poll never called the same change goes unseen: the short song plays to its end, so that it is the poll that finds the change.
/// </summary>
[<Fact>]
let ``without the host's poll a change of the endpoint goes unseen and the song plays out`` () =
    let fake = pacedFake ()
    let backend = Backends.windowsOver fake.Calls 1.0f
    let never = { settings with PollMilliseconds = Int32.MaxValue; PatienceSeconds = 30.0 }
    let change = changeEndpointSoon fake

    try
        same (Ok()) (Playing.score backend never song)
    finally
        change.Wait()
        fake.Free()

/// <summary>
/// The poll is called about as often as the settings say while the host waits: a read of the endpoint at every interval, and none in between.
/// </summary>
[<Fact>]
let ``the host calls the poll at the interval the settings give`` () =
    let fake = pacedFake ()
    let backend = Backends.windowsOver fake.Calls 1.0f
    let polling = { settings with PollMilliseconds = 100; PatienceSeconds = 30.0 }

    try
        same (Ok()) (Playing.score backend polling song)
        let reads = fake.Log() |> List.filter ((=) "Read") |> List.length
        same true (reads >= 4 && reads <= 20)
    finally
        fake.Free()
