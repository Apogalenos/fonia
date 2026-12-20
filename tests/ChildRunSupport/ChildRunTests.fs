module Fonia.Tests.ChildRunTests

open System
open System.Diagnostics
open Xunit
open Fonia.Tests.ChildRun

/// <summary>
/// The program and arguments of a child that sleeps for half a minute on any platform.
/// </summary>
/// <returns>The program and its arguments.</returns>
let private sleeper () =
    match OperatingSystem.IsWindows() with
    | true -> "ping", "-n 30 127.0.0.1"
    | false -> "sleep", "30"

/// <summary>
/// A child that sleeps past a limit of one second is stopped and reported as timed out, well before it would have ended.
/// </summary>
[<Fact>]
let ``a child that sleeps past its limit is stopped and reported as timed out`` () =
    let program, arguments = sleeper ()
    let clock = Stopwatch.StartNew()
    let outcome = outcomeOf program arguments AppContext.BaseDirectory [] 1

    match outcome with
    | TimedOut(processId, _) -> Assert.True(processId > 0)
    | Finished(code, _) -> Assert.Fail $"the sleeper finished with {code}"

    Assert.True(clock.Elapsed < TimeSpan.FromSeconds 20.0, $"the wait took {clock.Elapsed}")

/// <summary>
/// The waiting helper turns the overrun into a failure by assertion that names the child, the limit and the load.
/// </summary>
[<Fact>]
let ``the waiting helper fails by assertion and says which child, how long and the load`` () =
    let program, arguments = sleeper ()
    let failure = Assert.Throws<Xunit.Sdk.XunitException>(fun () -> run "the planted sleeper" program arguments AppContext.BaseDirectory [] 1 |> ignore)
    Assert.Contains("the planted sleeper", failure.Message)
    Assert.Contains("within 1 s", failure.Message)
    Assert.Contains("load average", failure.Message)

/// <summary>
/// A child that finishes is reported with its exit code and what it printed.
/// </summary>
[<Fact>]
let ``a child that finishes gives its exit code and its output`` () =
    let code, output = run "the version query" "dotnet" "--version" AppContext.BaseDirectory [] 120
    Assert.Equal(0, code)
    Assert.False(String.IsNullOrWhiteSpace output)

/// <summary>
/// A child that reads its standard input to the end finishes at once, because the input was closed.
/// </summary>
[<Fact>]
let ``a child that reads its standard input sees the end of it`` () =
    let code, _ = run "the sorter" "sort" "" AppContext.BaseDirectory [] 60
    Assert.Equal(0, code)

/// <summary>
/// An environment variable given for the child is the one the child sees.
/// </summary>
[<Fact>]
let ``an environment variable given for the child reaches it`` () =
    let program, arguments =
        match OperatingSystem.IsWindows() with
        | true -> "cmd", "/c echo %FONIA_CHILD_PROBE%"
        | false -> "sh", "-c \"echo $FONIA_CHILD_PROBE\""

    let _, output = run "the echo" program arguments AppContext.BaseDirectory [ "FONIA_CHILD_PROBE", "seen" ] 60
    Assert.Contains("seen", output)
