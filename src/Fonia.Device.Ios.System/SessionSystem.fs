namespace Fonia.Device.Ios.System

open System.Threading
open AVFoundation
open Foundation
open Fonia.Device.Ios

module SessionSystem =

    /// <summary>
    /// The failure of a call of the session that answered an error.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="code">The code of the error the session answered.</param>
    /// <returns>The failure with the error's code.</returns>
    let private refused call code = Error { Call = call; Cause = SessionRefused code }

    /// <summary>
    /// Puts the session in the category and activates it.
    /// </summary>
    /// <param name="category">The category.</param>
    /// <returns>Unit, or the failure of the category or of the activation.</returns>
    let activate category =
        let session = AVAudioSession.SharedInstance()

        let chosen =
            match category with
            | Ambient -> AVAudioSessionCategory.Ambient
            | SoloAmbient -> AVAudioSessionCategory.SoloAmbient
            | Playback -> AVAudioSessionCategory.Playback

        match session.SetCategory chosen with
        | null ->
            match session.SetActive true with
            | null -> Ok()
            | error -> refused ActivateSession (int error.Code)
        | error -> refused ActivateSession (int error.Code)

    /// <summary>
    /// Deactivates the session.
    /// </summary>
    /// <returns>Unit, or the failure.</returns>
    let deactivate () =
        match AVAudioSession.SharedInstance().SetActive false with
        | null -> Ok()
        | error -> refused DeactivateSession (int error.Code)

    /// <summary>
    /// Reads what the session claims.
    /// </summary>
    /// <returns>The reading.</returns>
    let readSession () =
        let session = AVAudioSession.SharedInstance()

        let route =
            session.CurrentRoute.Outputs
            |> Array.map (fun port -> $"{port.PortType} {port.PortName}")
            |> String.concat "; "

        Ok
            {
                ClaimedRate = session.SampleRate
                BufferSeconds = session.IOBufferDuration
                LatencySeconds = session.OutputLatency
                OutputChannels = int session.OutputNumberOfChannels
                Route = route
            }

    let description =
        { Session = readSession
          PortType =
            fun () ->
                AVAudioSession.SharedInstance().CurrentRoute.Outputs
                |> Array.tryHead
                |> Option.map (fun port -> string port.PortType)
          PortName =
            fun () ->
                AVAudioSession.SharedInstance().CurrentRoute.Outputs
                |> Array.tryHead
                |> Option.map (fun port -> port.PortName) }

    /// <summary>
    /// Observes the session's notifications, and takes the observation away.
    /// </summary>
    /// <returns>The function that observes, and the function that takes the observation away; the tokens the system gave are kept between them.</returns>
    let observation () =
        let tokens = ref Array.empty<NSObject>

        let observe announce =
            let interruption =
                AVAudioSession.Notifications.ObserveInterruption(fun _ arguments ->
                    match arguments.InterruptionType with
                    | AVAudioSessionInterruptionType.Began -> announce SessionInterruptionBegan
                    | AVAudioSessionInterruptionType.Ended ->
                        announce (SessionInterruptionEnded(arguments.Option.HasFlag AVAudioSessionInterruptionOptions.ShouldResume))
                    | other -> ignore other)

            let route =
                AVAudioSession.Notifications.ObserveRouteChange(fun _ arguments ->
                    announce (SessionRouteChanged(Session.reasonOfCode (int arguments.Reason))))

            let lost = AVAudioSession.Notifications.ObserveMediaServicesWereLost(fun _ _ -> announce MediaServicesLost)
            let reset = AVAudioSession.Notifications.ObserveMediaServicesWereReset(fun _ _ -> announce MediaServicesReset)
            Interlocked.Exchange(&tokens.contents, [| interruption; route; lost; reset |]) |> ignore
            Ok()

        let unobserve () =
            Interlocked.Exchange(&tokens.contents, Array.empty<NSObject>)
            |> Array.iter (fun token -> NSNotificationCenter.DefaultCenter.RemoveObserver token)

            Ok()

        observe, unobserve
