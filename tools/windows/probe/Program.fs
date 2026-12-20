module Fonia.WindowsProbe.Program

open Fonia.WindowsKit

/// <summary>
/// Runs the probe over the default render endpoint and prints its report to the console; it plays nothing.
/// </summary>
/// <param name="arguments">The command line, which is ignored.</param>
/// <returns>0 when every call answered, 1 when the probe stopped, 2 when the system's library is absent.</returns>
[<EntryPoint>]
let main arguments =
    arguments |> Array.iter (printfn "argument ignored: %s")
    let ending = Kit.perform Kit.ProbeOnly
    Ending.exitCode ending
