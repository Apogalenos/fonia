module Fonia.WindowsFirstRun.Program

open Fonia.WindowsKit

/// <summary>
/// Runs the kit's program: with no argument the whole guided first run in a console that stays open, with arguments the command as before.
/// </summary>
/// <param name="arguments">The command line: nothing for the whole guided run, or probe or play and optionally the file to write.</param>
/// <returns>The exit code.</returns>
[<EntryPoint>]
let main arguments = Kit.start arguments Kit.realConsole Kit.reporting
