namespace Fonia.Device.Ios

open System.Runtime.InteropServices
open Fonia.Device
open Fonia.Output

/// <summary>
/// Why a device could not be opened.
/// </summary>
type IosOpenFault =
    | SystemFailed of failure: IosFailure
    | DeviceWithoutOutput
    | ClientFormatRefused of refused: Grant

/// <summary>
/// An opened iOS device: the port, and what the port has no place for.
/// </summary>
[<NoEquality; NoComparison>]
type IosOpened =
    {
        /// The port.
        Device: IDevice
        /// What the session claimed when the device was opened.
        Session: SessionReading
        /// What the output unit reported on its hardware side when the device was opened: the rate and channels the device was granted from.
        Hardware: HardwareReading
        /// Takes the events since the last call, oldest first; each is delivered once.
        TakeEvents: unit -> IosEvent list
        /// The counts the callback keeps.
        Counts: unit -> CoreAudio.Counts
        /// Closes the device: stops it if it runs, takes the observation away, uninitialises and disposes the unit and deactivates the session. Total and idempotent; the second call does nothing.
        Close: unit -> IosFailure list
    }

module IosDevice =

    /// <summary>
    /// The fault of the port that a device that could not be opened comes to.
    /// </summary>
    /// <param name="fault">Why the device was not opened.</param>
    /// <returns>The format refused with its grant; a failure of the system as `IosControl.systemFault` says; no output as the device gone.</returns>
    let faultOfOpening fault =
        match fault with
        | ClientFormatRefused granted -> FormatRefused granted
        | SystemFailed failure -> IosControl.systemFault failure
        | DeviceWithoutOutput -> DeviceGone

    /// <summary>
    /// Reads the unit's hardware side: initialises the unit, reads, and uninitialises it again, so that the client format can be set afterwards.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="handle">The unit.</param>
    /// <returns>The reading, or the first failure; the unit is left uninitialised when the first call succeeded.</returns>
    let private hardwareOf calls handle =
        match calls.Initialise handle with
        | Error failure -> Error failure
        | Ok() ->
            match calls.ReadHardware handle, calls.Uninitialise handle with
            | Ok hardware, Ok() -> Ok hardware
            | Error failure, _
            | Ok _, Error failure -> Error failure

    /// <summary>
    /// What a device does when the session announces something.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="handle">The unit.</param>
    /// <param name="shared">What is shared with the callback.</param>
    /// <param name="control">What the lifecycle needs of the system.</param>
    /// <param name="post">Tells the host.</param>
    /// <param name="notification">What the session announced.</param>
    /// <remarks>
    /// The state is changed before the host is told, so a host that has read an event reads a state that agrees with it. An interruption takes a running device out of its run without making it gone: the state is Interrupted, the unit is stopped, the source is not called and is kept. The end of an interruption runs the device again with that source when the system says to resume and the host has not stopped it meanwhile; when the system says not to, the device stays suspended until the host stops it (the system's word is that the application's own playback is not to go on by itself). A change of route is read against the grant: the same rate and enough channels is told and goes on, anything else is told and makes the device gone, for the host to open another (ADR-0004 addition, rule I). A loss of the media services is the system's own undoing of every session and unit: the device is gone.
    /// </remarks>
    let private react calls handle shared control post notification =
        match notification with
        | SessionInterruptionBegan ->
            CoreAudio.Lifecycle.suspend shared control |> ignore
            post SessionWasInterrupted
        | SessionInterruptionEnded mayResume ->
            match mayResume with
            | true -> CoreAudio.Lifecycle.resume shared control |> ignore
            | false -> ()

            post (InterruptionHasEnded mayResume)
        | SessionRouteChanged reason ->
            match calls.ReadHardware handle with
            | Error failure ->
                CoreAudio.Lifecycle.becomeLost shared
                post (RouteUnreadable(reason, failure))
            | Ok now when Session.suits control.Granted now -> post (RouteChangedKeepingFormat reason)
            | Ok now ->
                CoreAudio.Lifecycle.becomeLost shared
                post (RouteChangedLeavingFormat(reason, now))
        | MediaServicesLost ->
            CoreAudio.Lifecycle.becomeLost shared
            post MediaServicesWereLost
        | MediaServicesReset ->
            CoreAudio.Lifecycle.becomeLost shared
            post MediaServicesWereReset

    /// <summary>
    /// Opens the output of the iOS device through a set of system calls.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="category">The category the session is put in.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not; a failure leaves nothing acquired.</returns>
    /// <remarks>
    /// The session is activated, the unit is made, initialised and asked for the rate and channels of its hardware side, and uninitialised; the device offers that rate only (the session's claim is not used: the simulator's is wrong, and a client format at it would make the system convert) and float32 only, and the grant is the core's pure grant of that offer. The unit is then handed float32 interleaved in the granted channels at the granted rate, the render callback, and initialised again, and the session's announcements are observed. The callback is one delegate made here and kept alive by a handle until the device is closed.
    /// </remarks>
    let openWith calls category request =
        match calls.Activate category with
        | Error failure -> Error(SystemFailed failure)
        | Ok() ->
            let abandon fault =
                calls.Deactivate() |> ignore
                Error fault

            match calls.ReadSession() with
            | Error failure -> abandon (SystemFailed failure)
            | Ok session ->
                match calls.New() with
                | Error failure -> abandon (SystemFailed failure)
                | Ok handle ->
                    let abandonUnit fault =
                        calls.Dispose handle |> ignore
                        abandon fault

                    match hardwareOf calls handle with
                    | Error failure -> abandonUnit (SystemFailed failure)
                    | Ok hardware when hardware.ChannelCount < 1 -> abandonUnit DeviceWithoutOutput
                    | Ok hardware ->
                        let offered = CoreAudio.Offer.destination (Session.reading session hardware)
                        let granted = Request.grant request offered
                        let shared = CoreAudio.Callback.make granted.GrantedChannels
                        let events = Mailbox.make ()
                        let portEvents = Mailbox.make ()

                        let post event =
                            Mailbox.post event events |> ignore

                            match Session.portEvent session event with
                            | Some portEvent -> Mailbox.post portEvent portEvents |> ignore
                            | None -> ()

                        let fault exceptionType message =
                            CoreAudio.Lifecycle.becomeBroken shared exceptionType message
                            post (CallbackThrew(exceptionType, message))

                        let callback = CoreAudio.RenderCallback(fun _ flags _ _ frames list -> CoreAudio.Callback.guarded shared fault flags (int frames) list)
                        let keepCallback = GCHandle.Alloc callback

                        let release () =
                            let released =
                                [ calls.Unobserve()
                                  calls.Uninitialise handle
                                  calls.Dispose handle
                                  calls.Deactivate() ]
                                |> List.choose (function
                                    | Ok() -> None
                                    | Error failure -> Some failure)

                            keepCallback.Free()
                            released

                        let control =
                            IosControl.make
                                offered
                                granted
                                (fun () -> calls.Activate category |> Result.bind (fun () -> calls.Start handle))
                                (fun () -> calls.Stop handle)
                                release
                                post
                                (fun () -> Mailbox.takeAll portEvents)
                                (fun () -> Session.latency session)

                        let steps =
                            [ CoreAudio.Lifecycle.step
                                  (fun () -> calls.SetFormat handle (float granted.GrantedRate) granted.GrantedChannels)
                                  ignore
                              CoreAudio.Lifecycle.step (fun () -> calls.SetCallback handle callback) ignore
                              CoreAudio.Lifecycle.step (fun () -> calls.Initialise handle) (fun () -> calls.Uninitialise handle |> ignore)
                              CoreAudio.Lifecycle.step (fun () -> calls.Observe(react calls handle shared control post)) (fun () -> calls.Unobserve() |> ignore) ]

                        match CoreAudio.Lifecycle.run steps [] with
                        | Error failure ->
                            keepCallback.Free()

                            match failure.Call = SetClientFormat && IosControl.refusesFormat failure with
                            | true -> abandonUnit (ClientFormatRefused granted)
                            | false -> abandonUnit (SystemFailed failure)
                        | Ok() ->
                            let device, close = CoreAudio.Lifecycle.device shared control

                            Ok
                                {
                                    Device = device
                                    Session = session
                                    Hardware = hardware
                                    TakeEvents = fun () -> Mailbox.takeAll events
                                    Counts = fun () -> CoreAudio.Callback.counts shared
                                    Close = close
                                }
