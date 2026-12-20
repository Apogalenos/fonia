namespace Fonia.AndroidProbe

open System
open System.Diagnostics
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop

module Callbacks =

    /// <summary>
    /// The data callback as a delegate type, the route that hands the system a thunk the runtime makes.
    /// </summary>
    type DataDelegate = delegate of nativeint * nativeint * nativeint * int -> int

    /// <summary>
    /// The error callback as a delegate type.
    /// </summary>
    type ErrorDelegate = delegate of nativeint * nativeint * int -> unit

    /// <summary>
    /// A type of this module that stands for the module, so that reflection can find its methods.
    /// </summary>
    type Anchor = class end

    let capacity = 16384
    let stamps = Array.zeroCreate<int64> capacity
    let allocations = Array.zeroCreate<int64> capacity
    let managedThreads = Array.zeroCreate<int> capacity
    let framesAsked = Array.zeroCreate<int> capacity
    let handles = Array.zeroCreate<nativeint> 4
    let control = Array.zeroCreate<int> 8

    /// <summary>
    /// Makes the storage ready for one stream.
    /// </summary>
    /// <param name="target">The number of callbacks after which the callback asks the stream to stop.</param>
    /// <param name="throwAt">The index of the callback that raises a managed exception, or minus one.</param>
    /// <param name="bytesPerFrame">The size of one frame in the granted format.</param>
    let reset target throwAt bytesPerFrame =
        Array.Clear(stamps)
        Array.Clear(allocations)
        Array.Clear(managedThreads)
        Array.Clear(framesAsked)
        Array.Clear(handles)
        Array.Clear(control)
        control.[1] <- min target capacity
        control.[2] <- bytesPerFrame
        control.[3] <- throwAt

    /// <summary>
    /// The work of one data callback: records what the thread is, writes silence, says whether to go on.
    /// </summary>
    /// <param name="stream">The stream the system gives.</param>
    /// <param name="user">The user data the system gives back.</param>
    /// <param name="data">The buffer the system lends.</param>
    /// <param name="frames">The frames the system asks for.</param>
    /// <returns>Zero to continue, one to stop.</returns>
    let body stream user data frames =
        let i = control.[0]
        handles.[0] <- stream
        handles.[1] <- user

        match i < capacity with
        | true ->
            stamps.[i] <- Stopwatch.GetTimestamp()
            allocations.[i] <- GC.GetAllocatedBytesForCurrentThread()
            managedThreads.[i] <- Environment.CurrentManagedThreadId
            framesAsked.[i] <- frames
            control.[0] <- i + 1
        | false -> ()

        match i = control.[3] with
        | true -> raise (InvalidOperationException "a managed exception raised inside the data callback")
        | false -> ()

        NativeMemory.Clear(NativePtr.toVoidPtr (NativePtr.ofNativeInt<byte> data), unativeint (frames * control.[2]))

        match i + 1 >= control.[1] with
        | true -> 1
        | false -> 0

    /// <summary>
    /// The work of the error callback: keeps the code and counts the call.
    /// </summary>
    /// <param name="stream">The stream the system gives.</param>
    /// <param name="user">The user data the system gives back.</param>
    /// <param name="code">The error the system reports.</param>
    let errorBody stream user code =
        handles.[2] <- stream
        handles.[3] <- user
        control.[4] <- code
        control.[5] <- control.[5] + 1

    /// <summary>
    /// The data callback as a method the runtime hands out a function pointer to.
    /// </summary>
    /// <param name="stream">The stream the system gives.</param>
    /// <param name="user">The user data the system gives back.</param>
    /// <param name="data">The buffer the system lends.</param>
    /// <param name="frames">The frames the system asks for.</param>
    /// <returns>Zero to continue, one to stop.</returns>
    [<UnmanagedCallersOnly>]
    let dataByPointer stream user data frames = body stream user data frames

    /// <summary>
    /// The error callback as a method the runtime hands out a function pointer to.
    /// </summary>
    /// <param name="stream">The stream the system gives.</param>
    /// <param name="user">The user data the system gives back.</param>
    /// <param name="code">The error the system reports.</param>
    [<UnmanagedCallersOnly>]
    let errorByPointer stream user code = errorBody stream user code

    let dataDelegate = DataDelegate(fun stream user data frames -> body stream user data frames)

    let errorDelegate = ErrorDelegate(fun stream user code -> errorBody stream user code)

    /// <summary>
    /// The function pointer of an unmanaged-callable method of this module.
    /// </summary>
    /// <param name="name">The method's name.</param>
    /// <returns>The pointer.</returns>
    let pointerOf name =
        typeof<Anchor>.DeclaringType.GetMethod(name).MethodHandle.GetFunctionPointer()

    /// <summary>
    /// Whether a method of this module carries the attribute that makes it callable from native code.
    /// </summary>
    /// <param name="name">The method's name.</param>
    /// <returns>True when the attribute is on the method as compiled.</returns>
    let isUnmanagedCallable name =
        Attribute.IsDefined(typeof<Anchor>.DeclaringType.GetMethod(name), typeof<UnmanagedCallersOnlyAttribute>)

    /// <summary>
    /// The function pointers of a delegate pair; the delegates are fields of this module and live as long as the process.
    /// </summary>
    /// <returns>The data callback's and the error callback's pointers.</returns>
    let delegatePointers () =
        Marshal.GetFunctionPointerForDelegate dataDelegate, Marshal.GetFunctionPointerForDelegate errorDelegate
