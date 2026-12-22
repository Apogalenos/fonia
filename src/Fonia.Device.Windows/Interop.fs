namespace Fonia.Device.Windows

open System
open System.Runtime.InteropServices

/// <summary>
/// The shape of a COM method that takes only the interface pointer and answers a code.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThis = delegate of nativeint -> int

/// <summary>
/// The shape of IUnknown's AddRef and Release: the interface pointer in, a count out.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CountOfThis = delegate of nativeint -> uint32

/// <summary>
/// The shape of a COM method that takes one pointer or handle and answers a code.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThisPointer = delegate of nativeint * nativeint -> int

/// <summary>
/// The shape of a COM method that takes two pointers and answers a code.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThisTwoPointers = delegate of nativeint * nativeint * nativeint -> int

/// <summary>
/// The shape of IAudioRenderClient::GetBuffer: a count of frames and the pointer that receives the address.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThisCountPointer = delegate of nativeint * uint32 * nativeint -> int

/// <summary>
/// The shape of IAudioRenderClient::ReleaseBuffer: a count of frames and the flags.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThisCountFlags = delegate of nativeint * uint32 * uint32 -> int

/// <summary>
/// The shape of IMMDeviceEnumerator::GetDefaultAudioEndpoint: the data flow, the role and the pointer that receives the device.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfEndpointRequest = delegate of nativeint * int * int * nativeint -> int

/// <summary>
/// The shape of IMMDevice::Activate: the interface identifier, the class context, the activation parameters and the pointer that receives the interface.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfActivation = delegate of nativeint * nativeint * uint32 * nativeint * nativeint -> int

/// <summary>
/// The shape of IMMDevice::OpenPropertyStore: the access mode and the pointer that receives the property store.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfThisAccessPointer = delegate of nativeint * uint32 * nativeint -> int

/// <summary>
/// The shape of IAudioClient::Initialize: the share mode, the stream flags, the buffer duration, the periodicity, the format and the session identifier.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfInitialisation = delegate of nativeint * int * uint32 * int64 * int64 * nativeint * nativeint -> int

/// <summary>
/// The shape of IAudioClient::IsFormatSupported: the share mode, the format and the pointer that receives the closest match.
/// </summary>
[<UnmanagedFunctionPointer(CallingConvention.StdCall)>]
type CodeOfFormatQuestion = delegate of nativeint * int * nativeint * nativeint -> int

module Native =

    [<Literal>]
    let ole32 = "ole32.dll"

    [<Literal>]
    let kernel32 = "kernel32.dll"

    [<Literal>]
    let avrt = "avrt.dll"

    [<DllImport(ole32)>]
    extern int CoInitializeEx(nativeint reserved, uint32 model)

    [<DllImport(ole32)>]
    extern void CoUninitialize()

    [<DllImport(ole32)>]
    extern int CoCreateInstance(nativeint clsid, nativeint outer, uint32 context, nativeint iid, nativeint created)

    [<DllImport(ole32)>]
    extern void CoTaskMemFree(nativeint memory)

    [<DllImport(ole32)>]
    extern int PropVariantClear(nativeint value)

    [<DllImport(kernel32, SetLastError = true)>]
    extern nativeint CreateEventW(nativeint attributes, int manualReset, int initial, nativeint name)

    [<DllImport(kernel32)>]
    extern int SetEvent(nativeint handle)

    [<DllImport(kernel32, SetLastError = true)>]
    extern int CloseHandle(nativeint handle)

    [<DllImport(kernel32)>]
    extern uint32 WaitForSingleObject(nativeint handle, uint32 milliseconds)

    [<DllImport(avrt, SetLastError = true)>]
    extern nativeint AvSetMmThreadCharacteristicsW(nativeint task, nativeint index)

    [<DllImport(avrt, SetLastError = true)>]
    extern int AvRevertMmThreadCharacteristics(nativeint handle)

module Com =

    /// <summary>
    /// The address of the method at a position in the table of an interface.
    /// </summary>
    /// <param name="instance">The interface pointer: the address of a pointer to the table.</param>
    /// <param name="position">The position in the table, counting IUnknown's three first.</param>
    /// <returns>The method's address.</returns>
    let methodAddress instance position =
        Marshal.ReadIntPtr(Marshal.ReadIntPtr instance, position * IntPtr.Size)

    /// <summary>
    /// A delegate of a shape for the method at a position in the table of an interface; made once, called without allocating.
    /// </summary>
    /// <param name="instance">The interface pointer.</param>
    /// <param name="position">The position in the table.</param>
    /// <returns>The delegate; its first argument is always the interface pointer.</returns>
    let methodOf<'shape> instance position =
        Marshal.GetDelegateForFunctionPointer<'shape>(methodAddress instance position)

    /// <summary>
    /// Releases an interface pointer: the table's third method.
    /// </summary>
    /// <param name="instance">The interface pointer; zero is left alone.</param>
    let release instance =
        match instance = 0n with
        | true -> ()
        | false -> (methodOf<CountOfThis> instance Identifiers.Slots.release).Invoke instance |> ignore
