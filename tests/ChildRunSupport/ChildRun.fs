module Fonia.Tests.ChildRun

open System
open System.ComponentModel
open System.Diagnostics
open System.Threading
open Xunit

/// <summary>
/// How a child process ended.
/// </summary>
type ChildOutcome =
    | Finished of exitCode: int * output: string
    | TimedOut of processId: int * output: string

let private oneAtATime = new SemaphoreSlim 1

/// <summary>
/// The load average the machine reports, for the message of a child that overran its limit.
/// </summary>
/// <returns>The text of the program uptime, or unknown when it cannot be run or does not answer in ten seconds.</returns>
let private loadAverage () =
    try
        let start = ProcessStartInfo("uptime", RedirectStandardOutput = true)
        use run = Process.Start start
        let text = run.StandardOutput.ReadToEndAsync()

        match run.WaitForExit 10000 with
        | true -> text.Result.Trim()
        | false ->
            run.Kill true
            "unknown"
    with :? Win32Exception ->
        "unknown"

/// <summary>
/// Runs a child process with its standard input closed and waits for it for at most a limit; past the limit the child and its own children are stopped by process id.
/// </summary>
/// <param name="program">The program to start.</param>
/// <param name="arguments">Its arguments.</param>
/// <param name="directory">The working directory of the child.</param>
/// <param name="environment">Environment variables to set for the child, each a name and a value.</param>
/// <param name="limitSeconds">The longest wait, in seconds.</param>
/// <returns>Finished with the exit code and the standard output and error, or TimedOut with the process id that was stopped and what was printed so far.</returns>
/// <remarks>
/// Children are started one at a time in a test assembly: the F# interpreter was seen to deadlock, in a wait with three threads stuck in Monitor.Enter, when several ran together under a load average above twenty, and a test with no bound on its wait hung a landing for 27 minutes. The standard input is closed at once, so a child that reads it sees the end of the file. The limit is a bound on a wait, not a timing of the library: a child of the interpreter measured 1.8 to 2.2 seconds and a child test run 4.5 to 5.7 seconds on 18 December 2026 at load averages of 33 to 51, and callers pass sixty times the longest of their kind.
/// </remarks>
let outcomeOf program arguments directory environment limitSeconds =
    oneAtATime.Wait()

    try
        let start =
            ProcessStartInfo(
                program,
                Arguments = arguments,
                WorkingDirectory = directory,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            )

        for name, value in environment do
            start.Environment[name] <- value

        use run = Process.Start start
        run.StandardInput.Close()
        let output = run.StandardOutput.ReadToEndAsync()
        let failure = run.StandardError.ReadToEndAsync()

        match run.WaitForExit(limitSeconds * 1000) with
        | true ->
            run.WaitForExit()
            Finished(run.ExitCode, output.Result + failure.Result)
        | false ->
            let processId = run.Id
            run.Kill true
            run.WaitForExit()
            TimedOut(processId, output.Result + failure.Result)
    finally
        oneAtATime.Release() |> ignore

/// <summary>
/// Runs a child as outcomeOf does and fails the test by assertion when it does not finish within the limit.
/// </summary>
/// <param name="name">What the child is, for the message: the script or the test run.</param>
/// <param name="program">The program to start.</param>
/// <param name="arguments">Its arguments.</param>
/// <param name="directory">The working directory of the child.</param>
/// <param name="environment">Environment variables to set for the child, each a name and a value.</param>
/// <param name="limitSeconds">The longest wait, in seconds.</param>
/// <returns>The exit code and the standard output and error of a child that finished.</returns>
/// <remarks>
/// The failure names the child, the limit, the process id that was stopped and the load average at that moment. It is never a pass and never a retry.
/// </remarks>
let run name program arguments directory environment limitSeconds =
    match outcomeOf program arguments directory environment limitSeconds with
    | Finished(code, output) -> code, output
    | TimedOut(processId, output) ->
        raise (
            Xunit.Sdk.XunitException
                $"{name} did not finish within {limitSeconds} s and was stopped (process {processId}); load average: {loadAverage ()}; printed so far: {output}"
        )
