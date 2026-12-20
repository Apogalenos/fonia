namespace Fonia.Device.Ios

open System
open System.Runtime.InteropServices
open Fonia.Device

module UnitSystem =

    /// <summary>
    /// The four characters of a code as the number the frameworks use.
    /// </summary>
    /// <param name="text">Four ASCII characters.</param>
    /// <returns>The number, the first character in the high byte.</returns>
    let private code text =
        Text.Encoding.ASCII.GetBytes(string text) |> Array.fold (fun total letter -> (total <<< 8) ||| int letter) 0

    /// <summary>
    /// Runs a call on a block of zeroed native memory that is freed after it.
    /// </summary>
    /// <param name="bytes">The size of the block.</param>
    /// <param name="work">What is done with the block's address.</param>
    /// <returns>What the work returns.</returns>
    let private withMemory bytes work =
        let size = max bytes 8
        let memory = Marshal.AllocHGlobal(nativeint size)

        try
            Span<byte>(memory.ToPointer(), size).Clear()
            work memory
        finally
            Marshal.FreeHGlobal memory

    /// <summary>
    /// Makes the result of a call from the status it returned.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="status">The status.</param>
    /// <returns>Unit for success, or the failure.</returns>
    let private outcomeOf call status =
        match CoreAudio.Status.ofCode status with
        | None -> Ok()
        | Some named -> Error { Call = call; Cause = UnitRefused named }

    /// <summary>
    /// Runs a call of the system, and turns the two exceptions a missing framework or function throws into a failure.
    /// </summary>
    /// <param name="call">The call, for the failure.</param>
    /// <param name="work">The call itself.</param>
    /// <returns>What it returned, or the failure.</returns>
    let private guarded call work =
        try
            work ()
        with
        | :? DllNotFoundException -> Error { Call = call; Cause = LibraryAbsent }
        | :? EntryPointNotFoundException -> Error { Call = call; Cause = LibraryAbsent }

    /// <summary>
    /// Makes an instance of the RemoteIO output unit.
    /// </summary>
    /// <returns>The instance, or the failure.</returns>
    let private newUnit () =
        guarded NewUnit (fun () ->
            withMemory 32 (fun block ->
                Marshal.WriteInt32(block, 0, code "auou")
                Marshal.WriteInt32(block, 4, code "rioc")
                Marshal.WriteInt32(block, 8, code "appl")

                match CoreAudio.Native.AudioComponentFindNext(0n, block) with
                | 0n -> Error { Call = NewUnit; Cause = UnitRefused(CoreAudio.Unrecognised 0) }
                | found ->
                    CoreAudio.Native.AudioComponentInstanceNew(found, block + 24n)
                    |> outcomeOf NewUnit
                    |> Result.map (fun () -> Marshal.ReadIntPtr(block, 24))))

    /// <summary>
    /// Reads the rate and channels of the unit's hardware side: the output scope of bus zero, which the unit fills in when it is initialised.
    /// </summary>
    /// <param name="handle">The unit.</param>
    /// <returns>The reading, or the failure.</returns>
    let private readHardware handle =
        guarded ReadHardware (fun () ->
            withMemory 48 (fun memory ->
                Marshal.WriteInt32(memory, 40, 40)

                CoreAudio.Native.AudioUnitGetProperty(handle, 8u, 2u, 0u, memory, memory + 40n)
                |> outcomeOf ReadHardware
                |> Result.map (fun () ->
                    {
                        Hertz = BitConverter.Int64BitsToDouble(Marshal.ReadInt64 memory)
                        ChannelCount = Marshal.ReadInt32(memory, 28)
                    })))

    /// <summary>
    /// Sets the format the application hands the unit: float32, interleaved, packed, on the input scope of bus zero.
    /// </summary>
    /// <param name="handle">The unit.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="channels">The channels.</param>
    /// <returns>Unit, or the failure.</returns>
    let private setFormat handle rate channels =
        guarded SetClientFormat (fun () ->
            withMemory 40 (fun format ->
                Marshal.WriteInt64(format, 0, BitConverter.DoubleToInt64Bits rate)
                Marshal.WriteInt32(format, 8, code "lpcm")
                Marshal.WriteInt32(format, 12, 1 ||| 8)
                Marshal.WriteInt32(format, 16, 4 * channels)
                Marshal.WriteInt32(format, 20, 1)
                Marshal.WriteInt32(format, 24, 4 * channels)
                Marshal.WriteInt32(format, 28, channels)
                Marshal.WriteInt32(format, 32, 32)
                CoreAudio.Native.AudioUnitSetProperty(handle, 8u, 1u, 0u, format, 40u) |> outcomeOf SetClientFormat))

    /// <summary>
    /// Sets the render callback of the unit, on the input scope of bus zero.
    /// </summary>
    /// <param name="handle">The unit.</param>
    /// <param name="callback">The delegate, kept alive by the caller for as long as the unit lives.</param>
    /// <returns>Unit, or the failure.</returns>
    let private setCallback handle callback =
        guarded SetRenderCallback (fun () ->
            withMemory 16 (fun record ->
                Marshal.WriteIntPtr(record, 0, Marshal.GetFunctionPointerForDelegate<CoreAudio.RenderCallback> callback)
                Marshal.WriteIntPtr(record, 8, 0n)
                CoreAudio.Native.AudioUnitSetProperty(handle, 23u, 1u, 0u, record, 16u) |> outcomeOf SetRenderCallback))

    /// <summary>
    /// The system's calls, the unit's over AudioToolbox and the session's from the functions given.
    /// </summary>
    /// <param name="activate">Puts the session in the category and activates it.</param>
    /// <param name="deactivate">Deactivates the session.</param>
    /// <param name="readSession">Reads what the session claims.</param>
    /// <param name="observe">Asks the session to tell the function what it announces.</param>
    /// <param name="unobserve">Takes the observation away.</param>
    /// <returns>The record of calls: the unit's are the one place that calls AudioToolbox.</returns>
    /// <remarks>
    /// The declarations are those the macOS backend holds (`Native`); the unit is the RemoteIO unit, whose render callback and client format are on the input scope of bus zero and whose hardware side is the output scope (docs/spikes/ios-audio-probe.md).
    /// </remarks>
    let over activate deactivate readSession observe unobserve =
        {
            Activate = activate
            Deactivate = deactivate
            ReadSession = readSession
            Observe = observe
            Unobserve = unobserve
            New = newUnit
            Initialise = fun handle -> guarded InitialiseUnit (fun () -> CoreAudio.Native.AudioUnitInitialize handle |> outcomeOf InitialiseUnit)
            ReadHardware = readHardware
            Uninitialise = fun handle -> guarded UninitialiseUnit (fun () -> CoreAudio.Native.AudioUnitUninitialize handle |> outcomeOf UninitialiseUnit)
            SetFormat = setFormat
            SetCallback = setCallback
            Start = fun handle -> guarded StartUnit (fun () -> CoreAudio.Native.AudioOutputUnitStart handle |> outcomeOf StartUnit)
            Stop = fun handle -> guarded StopUnit (fun () -> CoreAudio.Native.AudioOutputUnitStop handle |> outcomeOf StopUnit)
            Dispose = fun handle -> guarded DisposeUnit (fun () -> CoreAudio.Native.AudioComponentInstanceDispose handle |> outcomeOf DisposeUnit)
        }
