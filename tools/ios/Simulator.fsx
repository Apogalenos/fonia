open System
open System.Diagnostics
open System.IO
open System.Text.Json

/// <summary>
/// What a finished command left.
/// </summary>
type Finished =
    {
        /// The exit code, or minus one when the command was stopped after its time.
        Code: int
        /// What it wrote to its output and its error, in that order.
        Text: string
    }

/// <summary>
/// Runs a command, waits for it for a time, and stops it by its process id if it is still running.
/// </summary>
/// <param name="program">The program.</param>
/// <param name="arguments">The arguments.</param>
/// <param name="seconds">How long to wait.</param>
/// <returns>What it left.</returns>
let run program arguments seconds =
    let start = ProcessStartInfo program
    arguments |> List.iter start.ArgumentList.Add
    start.RedirectStandardOutput <- true
    start.RedirectStandardError <- true
    start.UseShellExecute <- false
    use started = Process.Start start
    let output = started.StandardOutput.ReadToEndAsync()
    let failure = started.StandardError.ReadToEndAsync()

    match started.WaitForExit(seconds * 1000) with
    | true -> { Code = started.ExitCode; Text = output.Result + failure.Result }
    | false ->
        started.Kill true
        { Code = -1; Text = "stopped after the time given" }

/// <summary>
/// The identifier of the available device with the name.
/// </summary>
/// <param name="name">The device's name.</param>
/// <returns>The identifier of the first device of that name that the system lists as available.</returns>
let deviceNamed name =
    use document = JsonDocument.Parse((run "xcrun" [ "simctl"; "list"; "devices"; "available"; "-j" ] 60).Text)

    document.RootElement.GetProperty("devices").EnumerateObject()
    |> Seq.collect (fun runtime -> runtime.Value.EnumerateArray())
    |> Seq.find (fun device -> device.GetProperty("name").GetString() = name)
    |> fun device -> device.GetProperty("udid").GetString()

/// <summary>
/// Whether the device is booted now.
/// </summary>
/// <param name="udid">The device's identifier.</param>
/// <returns>True when the system lists it as booted.</returns>
let isBooted udid = (run "xcrun" [ "simctl"; "list"; "devices"; "booted" ] 60).Text.Contains(string udid)

/// <summary>
/// Runs the probe once in the booted device with the launch arguments and appends what it printed to a file.
/// </summary>
/// <param name="log">The file the output is appended to.</param>
/// <param name="udid">The device's identifier.</param>
/// <param name="bundle">The application's bundle identifier.</param>
/// <param name="arguments">The launch arguments.</param>
/// <returns>The launch command's result.</returns>
let launch log udid bundle arguments =
    let result = run "xcrun" ([ "simctl"; "launch"; "--console"; "--terminate-running-process"; udid; bundle ] @ arguments) 90
    let named = String.concat " " arguments
    File.AppendAllText(log, $"=== launch {named} -> exit {result.Code}\n{result.Text}\n")
    printfn "launched %s -> exit %d, %d bytes" named result.Code result.Text.Length
    result

let runs =
    [ []
      [ "route=delegate" ]
      [ "route=static" ]
      [ "route=unmanaged" ]
      [ "route=delegate"; "client=hardware" ]
      [ "route=unmanaged"; "client=hardware" ]
      [ "route=delegate"; "allocate=1" ]
      [ "route=engine"; "interleaved=0" ]
      [ "route=engine"; "interleaved=0"; "allocate=1" ]
      [ "route=delegate"; "throw=20"; "catch=1" ]
      [ "route=delegate"; "throw=20" ]
      [ "route=static"; "throw=20" ]
      [ "route=unmanaged"; "throw=20" ]
      [ "route=engine"; "interleaved=0"; "throw=20" ]
      [ "route=engine"; "interleaved=1" ] ]

let appPath = fsi.CommandLineArgs[1]
let deviceName = fsi.CommandLineArgs[2]
let logPath = fsi.CommandLineArgs[3]
let bundleId = fsi.CommandLineArgs[4]
let selected = fsi.CommandLineArgs |> Array.skip 5 |> Array.toList
let udid = deviceNamed deviceName
let weBooted = not (isBooted udid)

printfn "device %s %s, booted by this script: %b" deviceName udid weBooted

match weBooted with
| true -> printfn "%s" (run "xcrun" [ "simctl"; "boot"; udid ] 120).Text
| false -> ()

run "xcrun" [ "simctl"; "bootstatus"; udid ] 300 |> ignore
run "xcrun" [ "simctl"; "install"; udid; appPath ] 120 |> ignore

let launches =
    match selected with
    | [] -> runs
    | given -> given |> List.map (fun text -> text.Split ' ' |> Array.filter (fun argument -> argument <> "") |> Array.toList)

launches |> List.iter (launch logPath udid bundleId >> ignore)

printfn "%s" (run "xcrun" [ "simctl"; "terminate"; udid; bundleId ] 30).Text

match weBooted with
| true -> printfn "%s" (run "xcrun" [ "simctl"; "shutdown"; udid ] 120).Text
| false -> ()
