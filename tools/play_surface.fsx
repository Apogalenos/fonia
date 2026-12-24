#r "../src/Fonia.Kernels/bin/Release/net10.0/Fonia.Kernels.dll"
#r "../src/Fonia.Primitives/bin/Release/net10.0/Fonia.Primitives.dll"
#r "../src/Fonia.Patch/bin/Release/net10.0/Fonia.Patch.dll"
#r "../src/Fonia.Render/bin/Release/net10.0/Fonia.Render.dll"
#r "../src/Fonia.Flow/bin/Release/net10.0/Fonia.Flow.dll"
#r "../src/Fonia.Place/bin/Release/net10.0/Fonia.Place.dll"
#r "../src/Fonia.Wav/bin/Release/net10.0/Fonia.Wav.dll"
#r "../src/Fonia.Effects/bin/Release/net10.0/Fonia.Effects.dll"
#r "../src/Fonia.Synth/bin/Release/net10.0/Fonia.Synth.dll"
#r "../src/Fonia.Units/bin/Release/net10.0/Fonia.Units.dll"
#r "../src/Fonia.Music/bin/Release/net10.0/Fonia.Music.dll"
#r "../src/Fonia.Engine/bin/Release/net10.0/Fonia.Engine.dll"
#r "../src/Fonia.Output/bin/Release/net10.0/Fonia.Output.dll"
#r "../src/Fonia.Device/bin/Release/net10.0/Fonia.Device.dll"
#r "../src/Fonia.Device.CoreAudio/bin/Release/net10.0/Fonia.Device.CoreAudio.dll"
#r "../src/Fonia.Surface/bin/Release/net10.0/Fonia.Surface.dll"
#r "../src/Fonia.Phrase/bin/Release/net10.0/Fonia.Phrase.dll"
#r "../src/Fonia.Play/bin/Release/net10.0/Fonia.Play.dll"

open System
open Fonia
open Fonia.Music
open Fonia.Device

let level = 0.09f

/// <summary>
/// What the player's source gave, recorded before the one channel is spread over the device's channels.
/// </summary>
type Heard =
    {
        /// The frames given, in order.
        Samples: float32[]
        /// The frames so far, written by the callback's thread only.
        Position: int[]
    }

/// <summary>
/// The system's backend with a recorder between the player and the device, and the level that keeps the peak at a tenth of full scale.
/// </summary>
/// <param name="heard">Where the frames are recorded.</param>
/// <returns>The backend.</returns>
let recording heard =
    let real = Backends.coreAudio level

    { Open =
        fun request ->
            real.Open request
            |> Result.map (fun opened ->
                let inner = opened.Playing

                { opened with
                    Playing =
                        { new IDevice with
                            /// <summary>The device's offer.</summary>
                            member _.Offered = inner.Offered
                            /// <summary>The device's grant.</summary>
                            member _.Granted = inner.Granted
                            /// <summary>The device's state.</summary>
                            /// <returns>The state.</returns>
                            member _.State() = inner.State()
                            /// <summary>Starts the device with a source that records what it gives.</summary>
                            /// <param name="source">The player's source.</param>
                            /// <returns>The device's answer.</returns>
                            member _.Start source =
                                inner.Start
                                    { new IFrameSource with
                                        /// <summary>Asks the player's source and records the frames it gave.</summary>
                                        /// <param name="target">The span lent.</param>
                                        /// <returns>The frames given.</returns>
                                        member _.Fill target =
                                            let given = source.Fill target
                                            let at = heard.Position[0]

                                            match at + given <= heard.Samples.Length with
                                            | true ->
                                                target.Slice(0, given).CopyTo(Span<float32>(heard.Samples, at, given))
                                                heard.Position[0] <- at + given
                                            | false -> ()

                                            given }
                            /// <summary>Stops the device.</summary>
                            /// <returns>The device's answer.</returns>
                            member _.Stop() = inner.Stop()
                            /// <summary>Stopgap: the device raises no events yet.</summary>
                            /// <returns>None.</returns>
                            member _.TakeEvents() = []
                            /// <summary>What the device holds of the sound it was handed.</summary>
                            /// <returns>The reading.</returns>
                            member _.Ahead() = PlaysAsAsked
                            /// <summary>The platform's means to run a thread ahead of others.</summary>
                            /// <param name="frames">The frames of a turn.</param>
                            /// <returns>The means.</returns>
                            member _.Urgency _ = Urgency.none
                            /// <summary>Stopgap: the latency is not mapped yet.</summary>
                            /// <returns>LatencyNotReported.</returns>
                            member _.Latency() = LatencyNotReported }
                }) }

/// <summary>
/// The first index at which two sample arrays differ in bits.
/// </summary>
/// <param name="expected">The samples expected.</param>
/// <param name="actual">The samples heard.</param>
/// <returns>The index, or nothing when they are the same.</returns>
let firstDifference expected actual =
    Array.zip expected actual
    |> Array.tryFindIndex (fun (first, second) -> BitConverter.SingleToUInt32Bits first <> BitConverter.SingleToUInt32Bits second)

/// <summary>
/// Plays a phrase through the surface's own machinery on the real device and compares what the player's source gave with the offline render at the device's rate.
/// </summary>
let run () =
    let tone = Synth.saw Port.pitch |> Synth.envelope Envelope.pluck

    let song =
        [ Phrase.note tone A4 0.5<beat>; Phrase.note tone C5 0.5<beat>; Phrase.note tone E5 1.0<beat> ]
        |> Phrase.after
        |> Phrase.tempo 240.0<bpm>

    let heard = { Samples = Array.zeroCreate 400000; Position = [| 0 |] }
    let settings = { PlaySettings.standard with TailSeconds = 0.1<s> }
    let played = Playing.score (recording heard) settings song
    printfn "Playing.score: %A" played

    let rate = 44100

    match Score.compile (rate * 1<Hz>) song |> Result.mapError (fun faults -> $"%A{faults}") |> Result.bind (fun compiled -> Score.render settings.TailSeconds compiled |> Result.mapError (fun fault -> $"%A{fault}")) with
    | Error text -> printfn "the offline render was refused: %s" text
    | Ok expected ->
        let peak = expected |> Array.fold (fun most sample -> max most (abs sample)) 0.0f
        printfn "device rate assumed %d Hz; render %d samples (%.3f s), peak %f, played at level %f so peak %f" rate expected.Length (float expected.Length / float rate) peak level (peak * level)

        match firstDifference expected (Array.sub heard.Samples 0 expected.Length) with
        | None -> printfn "THE PLAYER'S SOURCE GAVE THE OFFLINE RENDER BIT FOR BIT: %d samples" expected.Length
        | Some index -> printfn "DIFFERENT at sample %d" index

    let blip = Synth.sawAt 440.0<Hz>
    let again = { Samples = Array.zeroCreate 400000; Position = [| 0 |] }
    printfn "Playing.sound: %A" (Playing.sound (recording again) { settings with HoldSeconds = 0.4<s> } blip)

match Array.tryFind ((=) "--play") (Environment.GetCommandLineArgs()) with
| None -> printfn "Nothing is played. Run `dotnet fsi tools/play_surface.fsx -- --play` to play a phrase of about a second and a blip of half a second through the surface, at 0.09 of the level (a peak below 0.1), on the default output device."
| Some _ -> run ()
