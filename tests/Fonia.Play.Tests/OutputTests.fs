module Fonia.Play.Tests.OutputTests

open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia
open Fonia.Music
open Fonia.Engine
open Fonia.Device
open Fonia.Play.Tests.OutputSupport
open Fonia.Play.Tests.PacedDevice

let private frames = 24000

let private preroll = 4000L

/// <summary>
/// An output over a device the test drives.
/// </summary>
/// <returns>The output and the source the device pulls from.</returns>
let private started () =
    let device, source = drivenDevice ()

    match Firing.over settings ignore device with
    | Ok output -> output, (source ()).Value
    | Error fault -> failwith $"the output was refused: %A{fault}"

/// <summary>
/// Gives an Ok result or fails the test.
/// </summary>
/// <param name="result">The result.</param>
let private ok result =
    match result with
    | Ok _ -> ()
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// Closes an output and gives the journal.
/// </summary>
/// <param name="output">The output.</param>
/// <returns>The journal.</returns>
let private closed output =
    match Firing.close output with
    | Ok journal -> journal
    | Error fault -> failwith $"the output could not be closed: %A{fault}"

/// <summary>
/// Sounds fired at stated samples onto an open output give, bit for bit, the samples of the same sounds placed at those samples and rendered offline, for two patterns of device blocks; two firings of one sound overlap.
/// </summary>
/// <param name="first">The size of the first pattern of blocks.</param>
/// <param name="second">The size of the second.</param>
[<Theory>]
[<InlineData(64, 64)>]
[<InlineData(100, 37)>]
[<InlineData(256, 1)>]
let ``sounds fired at stated samples equal the offline render of the same sounds placed there`` first second =
    let firings =
        [ held, preroll
          lasting, preroll + 300L
          echoing, preroll + 300L
          lasting, preroll + 1500L
          held, preroll + 4000L
          echoing, preroll + 4010L ]

    let output, source = started ()

    firings
    |> List.iter (fun (sound, _) -> output |> Firing.prepare sound |> ok)

    firings
    |> List.iter (fun (sound, frame) -> output |> Firing.fireAtFrame frame sound |> ok)

    let heard = pulled source [ first; second ] frames
    closed output |> ignore

    sameSamples (offline firings frames) heard

/// <summary>
/// Two sounds equal by content are one definition: preparing both admits once, and firing before preparing prepares on the spot.
/// </summary>
[<Fact>]
let ``a sound is admitted once however often it is prepared or fired`` () =
    let output, source = started ()
    let copy = Synth.sawNote A4

    output |> Firing.prepare held |> ok
    output |> Firing.prepare copy |> ok
    output |> Firing.fireAtFrame preroll lasting |> ok
    output |> Firing.fireAtFrame (preroll + 10L) lasting |> ok
    pulled source [ 128 ] 8000 |> ignore

    let journal = closed output

    same [ 1; 1 ] (Journal.admissions journal |> List.map List.length)
    same [] (Journal.refusals journal)

/// <summary>
/// Firing from eight threads at once, twenty-four sounds in all, which the thirty-two voices of the output hold, is never refused and returns on every thread.
/// </summary>
[<Fact>]
let ``firing from eight threads at once is never refused and never blocks`` () =
    let output, source = started ()
    output |> Firing.prepare held |> ok
    output |> Firing.prepare lasting |> ok
    let gate = new Barrier 8

    let tasks =
        [ for thread in 1..8 ->
              Task.Run(fun () ->
                  gate.SignalAndWait() |> ignore

                  [ for _ in 1..3 -> output |> Firing.fire (if thread % 2 = 0 then held else lasting) ])
          ]

    let results = tasks |> List.collect _.Result
    same 24 (List.length results)
    same true (results |> List.forall (fun each -> each = Ok()))
    pulled source [ 256 ] 20000 |> ignore

    let journal = closed output
    same [] (Journal.refusals journal)

/// <summary>
/// A closed output refuses a firing with a typed fault, and closing releases the device once.
/// </summary>
[<Fact>]
let ``a closed output refuses to fire and releases its device once`` () =
    let released = ref 0
    let device, _ = drivenDevice ()

    let output =
        match Firing.over settings (fun () -> Interlocked.Increment(&released.contents) |> ignore) device with
        | Ok made -> made
        | Error fault -> failwith $"%A{fault}"

    output |> Firing.prepare lasting |> ok
    closed output |> ignore

    same 1 released.Value
    same true (match output |> Firing.fire lasting with Error(NotDelivered AlreadyStopped) -> true | _ -> false)

/// <summary>
/// An output opened through a backend plays what is fired on the backend's own thread, and closing releases the device.
/// </summary>
[<Fact>]
let ``an output opened through a backend gives the device frames and releases it on close`` () =
    let pacing = paced 48000 true

    match Firing.openWith settings pacing.Backend with
    | Error fault -> failwith $"%A{fault}"
    | Ok output ->
        output |> Firing.prepare lasting |> ok
        output |> Firing.fire lasting |> ok
        System.Threading.Thread.Sleep 300
        closed output |> ignore
        same 1 (pacing.Opened())
        same 1 (pacing.Released())
        same true (pacing.Heard() |> Array.exists (fun sample -> sample <> 0.0f))
