module Fonia.Device.CoreAudio.Tests.SpreadTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// The grant of the spread device says one channel and the rest is the inner device's.
/// </summary>
[<Fact>]
let ``a spread device is granted one channel and offers one`` () =
    let fake = make [] builtIn
    let inner = opened fake automatic
    let spread = Spread.oneChannel 1.0f inner
    same 1 spread.Port.Granted.GrantedChannels
    same 44100 spread.Port.Granted.GrantedRate
    same 1 spread.Port.Offered.ChannelsOffered
    same Stopped (spread.Port.State())

/// <summary>
/// Every frame the source gives is copied to both channels of the device, whatever the block size, including blocks larger than the chunk the spread asks the source for; what the source did not give is silence.
/// </summary>
[<Fact>]
let ``each frame of the source is copied to every channel on every block size`` () =
    for channels in [ 2; 6 ] do
        let fake = make [] { builtIn with OutputChannels = 6 }
        let spread = Spread.oneChannel 1.0f (opened fake { automatic with AskedChannels = Fonia.Output.ChannelsOf channels })
        let source, calls = counting 40000 1
        same (Ok()) (spread.Port.Start source)

        let heard =
            [ 1; 2; 7; 511; 512; 8191; 8192; 8193; 20000; 4096 ]
            |> List.collect (fun frames ->
                let status, samples, _ = ask fake channels frames
                same 0 status
                List.ofArray samples)

        let given = 40000
        let expected = [ for index in 1..given do for _ in 1..channels -> float32 index ]
        same expected (heard |> List.truncate (given * channels))
        same (List.replicate (List.length heard - given * channels) 0.0f) (heard |> List.skip (given * channels))
        same true (calls () > 0)
        same (int64 given) (spread.Counts()).FramesGiven

/// <summary>
/// A level multiplies each sample once, and the level one leaves the samples as they are, bit for bit.
/// </summary>
[<Fact>]
let ``the level multiplies each sample and one leaves them untouched`` () =
    for level in [ 1.0f; 0.1f; 0.5f ] do
        let fake = make [] builtIn
        let spread = Spread.oneChannel level (opened fake automatic)
        let source, _ = counting 100 1
        same (Ok()) (spread.Port.Start source)
        let _, samples, _ = ask fake 2 100

        let expected =
            [ for index in 1..100 do
                  let sample = float32 index * level
                  yield sample
                  yield sample ]

        same (List.map System.BitConverter.SingleToUInt32Bits expected) (samples |> List.ofArray |> List.map System.BitConverter.SingleToUInt32Bits)

/// <summary>
/// A chunk that comes back short ends the block: the frames it gave are spread and everything after them is silence, even when the block is longer than a chunk and the source would give more if asked again.
/// </summary>
[<Fact>]
let ``a short chunk ends the block and the rest is silence`` () =
    let fake = make [] builtIn
    let spread = Spread.oneChannel 1.0f (opened fake automatic)
    let calls = ref 0

    let stingy =
        { new IFrameSource with
            /// <summary>Gives five frames each call.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Five.</returns>
            member _.Fill target =
                calls.Value <- calls.Value + 1

                for index in 0..4 do
                    target[index] <- float32 (calls.Value * 10 + index)

                5 }

    same (Ok()) (spread.Port.Start stingy)
    let _, samples, _ = ask fake 2 20000
    same ([ for index in 0..4 do yield! [ float32 (10 + index); float32 (10 + index) ] ] @ List.replicate (40000 - 10) 0.0f) (List.ofArray samples)
    same 1 calls.Value
    same 5L (spread.Counts()).FramesGiven

/// <summary>
/// A spread that counts what the source gave counts the frames of the source and not the silence that pads a short block, and spreads as the other does.
/// </summary>
[<Fact>]
let ``a counting spread counts the frames the source gave and not the silence after them`` () =
    let fake = make [] builtIn
    let port, given = Spread.oneChannelCounted 1.0f (opened fake automatic).Port
    same 1 port.Granted.GrantedChannels
    same 0L (given ())
    let source, _ = counting 10 1
    same (Ok()) (port.Start source)
    let _, first, _ = ask fake 2 6
    same [ 1.0f; 1.0f; 2.0f; 2.0f; 3.0f; 3.0f; 4.0f; 4.0f; 5.0f; 5.0f; 6.0f; 6.0f ] (List.ofArray first)
    same 6L (given ())
    let _, second, _ = ask fake 2 6
    same [ 7.0f; 7.0f; 8.0f; 8.0f; 9.0f; 9.0f; 10.0f; 10.0f; 0.0f; 0.0f; 0.0f; 0.0f ] (List.ofArray second)
    same 10L (given ())
