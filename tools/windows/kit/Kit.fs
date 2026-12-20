module Fonia.WindowsKit.Kit

open System
open System.IO
open System.Runtime.InteropServices
open Fonia.Device.Windows
open Fonia.Output

/// <summary>
/// What the program is asked to do.
/// </summary>
type Mode =
    | ProbeOnly
    | PlayAndCapture

/// <summary>
/// A command understood: what to do and the file the report goes to.
/// </summary>
type Invocation =
    {
        /// What to do.
        Mode: Mode
        /// The file the report is written to.
        File: string
    }

let usage = "Usage: FoniaFirstRun probe [file] or FoniaFirstRun play [file]. Nothing was done."

/// <summary>
/// Reads the command line.
/// </summary>
/// <param name="arguments">The words after the program's name: probe or play, then optionally a file name.</param>
/// <returns>The invocation, or the usage text.</returns>
let parse arguments =
    match List.ofArray arguments with
    | [ "probe" ] -> Ok { Mode = ProbeOnly; File = "probe-output.txt" }
    | [ "play" ] -> Ok { Mode = PlayAndCapture; File = "play-output.txt" }
    | [ "probe"; file ] -> Ok { Mode = ProbeOnly; File = file }
    | [ "play"; file ] -> Ok { Mode = PlayAndCapture; File = file }
    | _ -> Error usage

/// <summary>
/// Runs the probe over the machine's real calls, printing its lines to the current output.
/// </summary>
/// <returns>How the probe ended.</returns>
let private probing () =
    printfn "Fonia Windows probe. It plays nothing and never calls Start. Every line ends in what the plan recalled and whether the answer agrees."
    printfn ""

    match Probe.run () with
    | Ok() ->
        printfn ""
        printfn "PROBE FINISHED: every call answered; nothing was played."
        Finished
    | Error text ->
        printfn ""
        printfn "%s" text
        printfn "PROBE STOPPED at the first call that answered with a code the probe did not expect."
        Stopped text

/// <summary>
/// Plays the reference score through the backend with a tap at the seam, printing the report to the current output.
/// </summary>
/// <returns>How the run ended.</returns>
let private playing () =
    printfn "Fonia Windows play and capture. It plays about three quarters of a second, quietly, on the default output device."
    printfn ""

    match Playing.play (Request.automatic 7UL) with
    | Ok(report, true) ->
        report |> List.iter (printfn "%s")
        Finished
    | Ok(report, false) ->
        report |> List.iter (printfn "%s")
        Differed
    | Error text ->
        printfn "%s" text
        Stopped text

/// <summary>
/// Does what is asked over the machine's real calls, printing to the current output.
/// </summary>
/// <param name="mode">What to do.</param>
/// <returns>How the run ended; a missing system library is a value, never an exception.</returns>
let perform mode =
    let reading = System.real.Read()
    let version = Environment.OSVersion.Version

    Facts.lines RuntimeInformation.OSDescription (string RuntimeInformation.ProcessArchitecture) RuntimeInformation.FrameworkDescription (OperatingSystem.IsWindows()) version.Major version.Build reading
    |> List.iter (printfn "%s")

    printfn ""

    match reading with
    | Error { FailedCall = call; Outcome = LibraryAbsent } ->
        printfn "NOTHING WAS TRIED: the library %s is not on this computer (library absent)." (Call.library call)
        Absent(Call.library call)
    | Error { Outcome = Returned _ | Win32Error _ | FormatDamaged _ }
    | Ok _ ->
        match mode with
        | ProbeOnly -> probing ()
        | PlayAndCapture -> playing ()

/// <summary>
/// Opens the report file.
/// </summary>
/// <param name="file">The path.</param>
/// <returns>The writer, or why the file could not be opened.</returns>
let private opened file =
    try
        Ok(new StreamWriter(path = file))
    with
    | :? IOException as failure -> Error failure.Message
    | :? UnauthorizedAccessException as failure -> Error failure.Message
    | :? ArgumentException as failure -> Error failure.Message
    | :? NotSupportedException as failure -> Error failure.Message

/// <summary>
/// Runs a piece of work with the current output pointed at a writer, and puts the output back and closes the writer after.
/// </summary>
/// <param name="writer">Where the output goes meanwhile.</param>
/// <param name="work">The work.</param>
/// <returns>What the work returns.</returns>
let private writingTo writer work =
    let original = Console.Out
    Console.SetOut writer

    try
        work ()
    finally
        Console.SetOut original
        writer.Dispose()

/// <summary>
/// Runs one invocation over the machine's real calls with the report going to its file.
/// </summary>
/// <param name="invocation">What to do and the file the report goes to.</param>
/// <returns>How the run ended; a file that cannot be opened is an ending.</returns>
let reporting invocation =
    match opened invocation.File with
    | Error reason -> Unwritable(invocation.File, reason)
    | Ok writer -> writingTo writer (fun () -> perform invocation.Mode)

/// <summary>
/// The whole program given a command: reads the command line, writes the report to its file and tells the person in one plain line how it went.
/// </summary>
/// <param name="arguments">The command line.</param>
/// <param name="say">Where the one plain line goes.</param>
/// <returns>The exit code.</returns>
let main arguments say =
    let ending, file =
        match parse arguments with
        | Error text -> Misused text, ""
        | Ok invocation -> reporting invocation, invocation.File

    say (Ending.plainLine file ending)
    Ending.exitCode ending

/// <summary>
/// What a person at a console gives the guided run: somewhere to say things, a wait for the Enter key, and the folder the files go to.
/// </summary>
type Terminal =
    {
        /// Says one line to the person.
        Say: string -> unit
        /// Waits for the Enter key; false when the console was closed and no key can come.
        Pause: unit -> bool
        /// The folder of the program itself, where both files are written.
        Folder: string
    }

let realConsole =
    { Say = printfn "%s"
      Pause = fun () -> System.Console.In.ReadLine() |> Option.ofObj |> Option.isSome
      Folder = AppContext.BaseDirectory }

/// <summary>
/// Writes a note at the end of a report file, saying nothing when the file cannot be reached.
/// </summary>
/// <param name="file">The report file.</param>
/// <param name="text">The note.</param>
let private appendNote file text =
    try
        File.AppendAllText(file, string text)
    with
    | :? IOException -> ()
    | :? UnauthorizedAccessException -> ()
    | :? ArgumentException -> ()
    | :? NotSupportedException -> ()

/// <summary>
/// Runs one part of the guided run so that nothing can end the program before the person has text to send back.
/// </summary>
/// <param name="console">Where lines go.</param>
/// <param name="run">The work for one invocation.</param>
/// <param name="invocation">What to do and the file.</param>
/// <returns>How it ended; a failure nobody named becomes the ending Crashed, written to the file and to the screen.</returns>
/// <remarks>
/// The one last-resort handler of this tool's entry point. Every call that documents its exceptions is handled by name elsewhere (the opening of the file, the missing system library); this handler stops only what nobody named, and reports the exception's type, message and trace in the file and on the screen, never silently.
/// </remarks>
let private lastResort console run invocation =
    try
        run invocation
    with failure ->
        let text = $"UNEXPECTED FAILURE {failure.GetType().FullName}: {failure.Message}{Environment.NewLine}{failure.StackTrace}"
        appendNote invocation.File (Environment.NewLine + text + Environment.NewLine)
        console.Say text
        Crashed text

/// <summary>
/// The whole first run by itself: says what it will do, probes, offers the tune, plays it and sums up, never closing before Enter.
/// </summary>
/// <param name="console">Where lines go and how Enter is awaited.</param>
/// <param name="run">The work for one invocation.</param>
/// <returns>The exit code: the first part that did not go well, else 0.</returns>
let guided console run =
    let say = console.Say
    let probing = { Mode = ProbeOnly; File = Path.Combine(console.Folder, "probe-output.txt") }
    let playingInvocation = { Mode = PlayAndCapture; File = Path.Combine(console.Folder, "play-output.txt") }
    let guard = lastResort console run
    say "Fonia sound test. It looks at this computer's sound system in two short parts and plays one short quiet tune at the end. Nothing is installed."
    say ""
    say "Part 1 of 2: looking at the sound system. This plays nothing and takes a few seconds."
    let first = guard probing

    match first with
    | Unwritable _ -> ()
    | Finished
    | Differed
    | Stopped _
    | Absent _
    | Misused _
    | Crashed _ -> say $"Part 1 wrote the file {probing.File}"

    say ""

    let second =
        match first with
        | Absent _
        | Unwritable _ -> None
        | Finished
        | Differed
        | Stopped _
        | Misused _
        | Crashed _ ->
            say "Part 2 of 2: please turn your speakers or headphones down a little first."
            say "Press Enter to play a short quiet tune (under one second), or close this window to skip"

            match console.Pause() with
            | true ->
                let ending = guard playingInvocation

                match ending with
                | Unwritable _ -> ()
                | Finished
                | Differed
                | Stopped _
                | Absent _
                | Misused _
                | Crashed _ -> say $"Part 2 wrote the file {playingInvocation.File}"

                Some ending
            | false -> None

    say ""
    let probeLine = Ending.plainLine "probe-output.txt" first
    say $"Part 1, the look at the sound system: {probeLine}"

    match second, first with
    | Some ending, _ ->
        let tuneLine = Ending.plainLine "play-output.txt" ending
        say $"Part 2, the tune: {tuneLine}"
    | None, (Absent _ | Unwritable _) -> say "Part 2, the tune: it was not tried, because part 1 could not go on. There is nothing from it to send back."
    | None, (Finished | Differed | Stopped _ | Misused _ | Crashed _) -> say "Part 2, the tune: it was skipped. There is nothing from it to send back."

    say "The files are in the same folder as this program."
    say "Press Enter to close"
    console.Pause() |> ignore

    [ first; yield! Option.toList second ] |> List.map Ending.exitCode |> List.tryFind ((<>) 0) |> Option.defaultValue 0

/// <summary>
/// The entry of the program: no argument is the whole guided run in a console that stays open; any argument is the command as before.
/// </summary>
/// <param name="arguments">The command line.</param>
/// <param name="console">The console the guided run uses.</param>
/// <param name="run">The work for one invocation.</param>
/// <returns>The exit code.</returns>
let start arguments console run =
    match arguments with
    | [||] -> guided console run
    | _ -> main arguments console.Say
