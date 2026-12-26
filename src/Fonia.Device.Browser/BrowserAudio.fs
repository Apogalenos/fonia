namespace Fonia.Device.Browser

open Fonia
open Fonia.Output

module BrowserAudio =

    /// <summary>
    /// The settings of a page's output for a rate: a tenth of a second of ring, and a tick that may fill all of it.
    /// </summary>
    /// <param name="rate">The context's rate in hertz.</param>
    /// <returns>The settings.</returns>
    /// <remarks>The ring is what a click waits behind and what a busy page may use up; a tenth of a second is ten turns of the pump.</remarks>
    let settings rate =
        let frames = max 1 (rate / 10)
        { RingFrames = frames; ChunkFrames = frames }

    /// <summary>
    /// The reason of a page's refusal in words.
    /// </summary>
    /// <param name="fault">The refusal.</param>
    /// <returns>The reason.</returns>
    let private reasonOf fault =
        match fault with
        | AudioNotAvailable -> "the page has no AudioContext"
        | WorkletNotAvailable -> "the page has no AudioWorklet, which browsers give to pages served by https or from localhost only"
        | ContextRefused reason -> $"the audio context was refused: {reason}"
        | ModuleRefused reason -> $"the script was refused: {reason}"
        | NodeRefused reason -> $"the audio node was refused: {reason}"
        | ShapeRefused _ -> "the ring was refused"
        | PageRefused reason -> reason

    /// <summary>
    /// The fault of an output for a device that could not be opened.
    /// </summary>
    /// <param name="fault">Why it could not.</param>
    /// <returns>The fault.</returns>
    let private refused fault =
        let reason =
            match fault with
            | PageFailed page -> reasonOf page
            | SettingsRefused _ -> "the ring was refused"
            | ChunkNotPositive frames -> $"a tick of {frames} frames was refused"

        Error(NoDevice(PlatformRefused("browser", reason)))

    /// <summary>
    /// Opens a page's output through what the page offers, with the pump the caller gives.
    /// </summary>
    /// <param name="page">What the page offers: the real one, or a fake.</param>
    /// <param name="pump">Starts the calls of the device's tick and gives what stops them.</param>
    /// <returns>A task that ends with the output, or why not; a failure leaves the context closed.</returns>
    let openThrough page pump =
        task {
            match page.Create() with
            | Error fault -> return refused (PageFailed fault)
            | Ok context ->
                let! made = BrowserDevice.openWith { page with Create = fun () -> Ok context } (settings context.Rate) (Request.automatic 7UL)

                match made with
                | Error fault -> return refused fault
                | Ok opened ->
                    let stop = pump opened.Tick

                    let release () =
                        stop ()
                        opened.Close() |> ignore

                    match Firing.overPulled OutputSettings.standard { Channels = opened.Device; Stated = None; Free = release } with
                    | Ok output -> return Ok output
                    | Error fault ->
                        release ()
                        return Error fault
        }

    /// <summary>
    /// Opens the browser's output once and keeps it open, so that sounds can be fired onto it, overlapping.
    /// </summary>
    /// <returns>A task that ends with the output, or why no device was opened.</returns>
    /// <remarks>
    /// The browser lets a page sound only after the user's first click, touch or key: the output waits for it by itself, and what is fired by that click is heard. It needs no threads, no headers and no file served. Every function of `Audio` that takes an output takes this one.
    /// </remarks>
    /// <example>
    /// <code>
    /// let! output = BrowserAudio.openOutput ()
    /// </code>
    /// </example>
    let openOutput () =
        task {
            match! BrowserSystem.load () with
            | Error fault -> return refused (PageFailed fault)
            | Ok page -> return! openThrough page (BrowserSystem.pumpEvery 10)
        }
