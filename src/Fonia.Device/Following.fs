namespace Fonia.Device

open System.Threading

module Following =

    /// <summary>
    /// Reads the description after every pause and tells it when it is not the one told last, until the pause says to end.
    /// </summary>
    /// <param name="pause">Waits for the next reading, and answers false to end.</param>
    /// <param name="describe">What reads the description.</param>
    /// <param name="notify">What is told.</param>
    /// <param name="last">The description told last, or read first.</param>
    [<TailCall>]
    let rec watch pause describe notify last =
        match pause () with
        | false -> ()
        | true ->
            let now = describe ()

            if now <> last then
                notify now

            watch pause describe notify now

    /// <summary>
    /// What tells a program the description again when it changes, by reading it once each time a length of time has passed.
    /// </summary>
    /// <param name="milliseconds">The time between two readings.</param>
    /// <param name="describe">What reads the description.</param>
    /// <returns>A function that takes what is told and returns what stops the telling.</returns>
    /// <remarks>The program is told on a thread of this follower's, never after the stop has returned unless the stop is called by what is told.</remarks>
    let every milliseconds describe =
        fun notify ->
            let halt = new ManualResetEventSlim()
            let first = describe ()

            let thread =
                Thread((fun () -> watch (fun () -> not (halt.Wait(millisecondsTimeout = milliseconds))) describe notify first), IsBackground = true)

            thread.Start()

            Ok(fun () ->
                halt.Set()

                if Thread.CurrentThread <> thread then
                    thread.Join())
