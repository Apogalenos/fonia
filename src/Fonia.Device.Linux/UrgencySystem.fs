namespace Fonia.Device.Linux

open System
open System.Runtime.InteropServices
open Fonia.Device

module UrgencySystem =

    [<DllImport("libc.so.6")>]
    extern int private sched_setscheduler(int thread, int policy, int& priority)

    [<Literal>]
    let private Ordinary = 0

    [<Literal>]
    let private FirstInFirstOut = 1

    [<Literal>]
    let private ResetOnFork = 0x40000000

    [<Literal>]
    let private modest = 10

    /// <summary>
    /// Gives the calling thread a scheduling policy and a priority.
    /// </summary>
    /// <param name="policy">The policy.</param>
    /// <param name="priority">The priority within it.</param>
    /// <returns>Whether the system agreed; false on a system without the call.</returns>
    /// <remarks>A thread or a process the caller starts from this thread does not inherit the policy.</remarks>
    let private scheduled policy priority =
        let mutable asked = priority

        try
            sched_setscheduler (0, policy ||| ResetOnFork, &asked) = 0
        with
        | :? DllNotFoundException
        | :? EntryPointNotFoundException -> false

    let urgency =
        { Raise = fun () -> scheduled FirstInFirstOut modest
          Lower = fun () -> scheduled Ordinary 0 |> ignore
          Milliseconds = fun () -> Environment.TickCount64 }
