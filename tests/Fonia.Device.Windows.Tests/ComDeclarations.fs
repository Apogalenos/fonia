module Fonia.Device.Windows.Tests.ComDeclarations

open System
open System.Runtime.InteropServices

/// <summary>
/// IMMDeviceEnumerator declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("A95664D2-9614-4F35-A746-DE8DB63617E6"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IMMDeviceEnumerator =
    [<PreserveSig>]
    /// <summary>The method EnumAudioEndpoints.</summary>
    /// <param name="flow">The argument flow.</param>
    /// <param name="mask">The argument mask.</param>
    /// <param name="devices">The argument devices.</param>
    /// <returns>The code.</returns>
    abstract EnumAudioEndpoints: flow: int * mask: int * devices: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetDefaultAudioEndpoint.</summary>
    /// <param name="flow">The argument flow.</param>
    /// <param name="role">The argument role.</param>
    /// <param name="device">The argument device.</param>
    /// <returns>The code.</returns>
    abstract GetDefaultAudioEndpoint: flow: int * role: int * device: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetDevice.</summary>
    /// <param name="id">The argument id.</param>
    /// <param name="device">The argument device.</param>
    /// <returns>The code.</returns>
    abstract GetDevice: id: nativeint * device: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method RegisterEndpointNotificationCallback.</summary>
    /// <param name="client">The argument client.</param>
    /// <returns>The code.</returns>
    abstract RegisterEndpointNotificationCallback: client: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method UnregisterEndpointNotificationCallback.</summary>
    /// <param name="client">The argument client.</param>
    /// <returns>The code.</returns>
    abstract UnregisterEndpointNotificationCallback: client: nativeint -> int

/// <summary>
/// IMMDevice declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("D666063F-1587-4E43-81F1-B948E807363F"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IMMDevice =
    [<PreserveSig>]
    /// <summary>The method Activate.</summary>
    /// <param name="iid">The argument iid.</param>
    /// <param name="context">The argument context.</param>
    /// <param name="parameters">The argument parameters.</param>
    /// <param name="created">The argument created.</param>
    /// <returns>The code.</returns>
    abstract Activate: iid: nativeint * context: uint32 * parameters: nativeint * created: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method OpenPropertyStore.</summary>
    /// <param name="access">The argument access.</param>
    /// <param name="store">The argument store.</param>
    /// <returns>The code.</returns>
    abstract OpenPropertyStore: access: uint32 * store: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetId.</summary>
    /// <param name="id">The argument id.</param>
    /// <returns>The code.</returns>
    abstract GetId: id: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetState.</summary>
    /// <param name="state">The argument state.</param>
    /// <returns>The code.</returns>
    abstract GetState: state: nativeint -> int

/// <summary>
/// IAudioClient declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("1CB9AD4C-DBFA-4C32-B178-C2F568A703B2"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IAudioClient =
    [<PreserveSig>]
    /// <summary>The method Initialize.</summary>
    /// <param name="mode">The argument mode.</param>
    /// <param name="flags">The argument flags.</param>
    /// <param name="duration">The argument duration.</param>
    /// <param name="periodicity">The argument periodicity.</param>
    /// <param name="format">The argument format.</param>
    /// <param name="session">The argument session.</param>
    /// <returns>The code.</returns>
    abstract Initialize: mode: int * flags: uint32 * duration: int64 * periodicity: int64 * format: nativeint * session: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetBufferSize.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <returns>The code.</returns>
    abstract GetBufferSize: frames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetStreamLatency.</summary>
    /// <param name="latency">The argument latency.</param>
    /// <returns>The code.</returns>
    abstract GetStreamLatency: latency: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetCurrentPadding.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <returns>The code.</returns>
    abstract GetCurrentPadding: frames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method IsFormatSupported.</summary>
    /// <param name="mode">The argument mode.</param>
    /// <param name="format">The argument format.</param>
    /// <param name="closest">The argument closest.</param>
    /// <returns>The code.</returns>
    abstract IsFormatSupported: mode: int * format: nativeint * closest: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetMixFormat.</summary>
    /// <param name="format">The argument format.</param>
    /// <returns>The code.</returns>
    abstract GetMixFormat: format: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetDevicePeriod.</summary>
    /// <param name="defaultPeriod">The argument defaultPeriod.</param>
    /// <param name="minimumPeriod">The argument minimumPeriod.</param>
    /// <returns>The code.</returns>
    abstract GetDevicePeriod: defaultPeriod: nativeint * minimumPeriod: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method Start.</summary>
    /// <returns>The code.</returns>
    abstract Start: unit -> int
    [<PreserveSig>]
    /// <summary>The method Stop.</summary>
    /// <returns>The code.</returns>
    abstract Stop: unit -> int
    [<PreserveSig>]
    /// <summary>The method Reset.</summary>
    /// <returns>The code.</returns>
    abstract Reset: unit -> int
    [<PreserveSig>]
    /// <summary>The method SetEventHandle.</summary>
    /// <param name="handle">The argument handle.</param>
    /// <returns>The code.</returns>
    abstract SetEventHandle: handle: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetService.</summary>
    /// <param name="iid">The argument iid.</param>
    /// <param name="service">The argument service.</param>
    /// <returns>The code.</returns>
    abstract GetService: iid: nativeint * service: nativeint -> int

/// <summary>
/// IAudioClient3 declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("7ED4EE07-8E67-4CD4-8C1A-2B7A5987AD42"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IAudioClient3 =
    [<PreserveSig>]
    /// <summary>The method Initialize.</summary>
    /// <param name="mode">The argument mode.</param>
    /// <param name="flags">The argument flags.</param>
    /// <param name="duration">The argument duration.</param>
    /// <param name="periodicity">The argument periodicity.</param>
    /// <param name="format">The argument format.</param>
    /// <param name="session">The argument session.</param>
    /// <returns>The code.</returns>
    abstract Initialize: mode: int * flags: uint32 * duration: int64 * periodicity: int64 * format: nativeint * session: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetBufferSize.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <returns>The code.</returns>
    abstract GetBufferSize: frames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetStreamLatency.</summary>
    /// <param name="latency">The argument latency.</param>
    /// <returns>The code.</returns>
    abstract GetStreamLatency: latency: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetCurrentPadding.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <returns>The code.</returns>
    abstract GetCurrentPadding: frames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method IsFormatSupported.</summary>
    /// <param name="mode">The argument mode.</param>
    /// <param name="format">The argument format.</param>
    /// <param name="closest">The argument closest.</param>
    /// <returns>The code.</returns>
    abstract IsFormatSupported: mode: int * format: nativeint * closest: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetMixFormat.</summary>
    /// <param name="format">The argument format.</param>
    /// <returns>The code.</returns>
    abstract GetMixFormat: format: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetDevicePeriod.</summary>
    /// <param name="defaultPeriod">The argument defaultPeriod.</param>
    /// <param name="minimumPeriod">The argument minimumPeriod.</param>
    /// <returns>The code.</returns>
    abstract GetDevicePeriod: defaultPeriod: nativeint * minimumPeriod: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method Start.</summary>
    /// <returns>The code.</returns>
    abstract Start: unit -> int
    [<PreserveSig>]
    /// <summary>The method Stop.</summary>
    /// <returns>The code.</returns>
    abstract Stop: unit -> int
    [<PreserveSig>]
    /// <summary>The method Reset.</summary>
    /// <returns>The code.</returns>
    abstract Reset: unit -> int
    [<PreserveSig>]
    /// <summary>The method SetEventHandle.</summary>
    /// <param name="handle">The argument handle.</param>
    /// <returns>The code.</returns>
    abstract SetEventHandle: handle: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetService.</summary>
    /// <param name="iid">The argument iid.</param>
    /// <param name="service">The argument service.</param>
    /// <returns>The code.</returns>
    abstract GetService: iid: nativeint * service: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method IsOffloadCapable.</summary>
    /// <param name="category">The argument category.</param>
    /// <param name="capable">The argument capable.</param>
    /// <returns>The code.</returns>
    abstract IsOffloadCapable: category: int * capable: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method SetClientProperties.</summary>
    /// <param name="properties">The argument properties.</param>
    /// <returns>The code.</returns>
    abstract SetClientProperties: properties: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetBufferSizeLimits.</summary>
    /// <param name="format">The argument format.</param>
    /// <param name="eventDriven">The argument eventDriven.</param>
    /// <param name="minimum">The argument minimum.</param>
    /// <param name="maximum">The argument maximum.</param>
    /// <returns>The code.</returns>
    abstract GetBufferSizeLimits: format: nativeint * eventDriven: int * minimum: nativeint * maximum: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetSharedModeEnginePeriod.</summary>
    /// <param name="format">The argument format.</param>
    /// <param name="defaultFrames">The argument defaultFrames.</param>
    /// <param name="fundamentalFrames">The argument fundamentalFrames.</param>
    /// <param name="minimumFrames">The argument minimumFrames.</param>
    /// <param name="maximumFrames">The argument maximumFrames.</param>
    /// <returns>The code.</returns>
    abstract GetSharedModeEnginePeriod: format: nativeint * defaultFrames: nativeint * fundamentalFrames: nativeint * minimumFrames: nativeint * maximumFrames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetCurrentSharedModeEnginePeriod.</summary>
    /// <param name="format">The argument format.</param>
    /// <param name="currentFrames">The argument currentFrames.</param>
    /// <returns>The code.</returns>
    abstract GetCurrentSharedModeEnginePeriod: format: nativeint * currentFrames: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method InitializeSharedAudioStream.</summary>
    /// <param name="flags">The argument flags.</param>
    /// <param name="frames">The argument frames.</param>
    /// <param name="format">The argument format.</param>
    /// <param name="session">The argument session.</param>
    /// <returns>The code.</returns>
    abstract InitializeSharedAudioStream: flags: uint32 * frames: uint32 * format: nativeint * session: nativeint -> int

/// <summary>
/// IAudioRenderClient declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("F294ACFC-3146-4483-A7BF-ADDCA7C260E2"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IAudioRenderClient =
    [<PreserveSig>]
    /// <summary>The method GetBuffer.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <param name="data">The argument data.</param>
    /// <returns>The code.</returns>
    abstract GetBuffer: frames: uint32 * data: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method ReleaseBuffer.</summary>
    /// <param name="frames">The argument frames.</param>
    /// <param name="flags">The argument flags.</param>
    /// <returns>The code.</returns>
    abstract ReleaseBuffer: frames: uint32 * flags: uint32 -> int

/// <summary>
/// IPropertyStore declared by hand in the order of its header, which is the order of its table.
/// </summary>
[<ComImport; Guid("886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99"); InterfaceType(ComInterfaceType.InterfaceIsIUnknown)>]
type IPropertyStore =
    [<PreserveSig>]
    /// <summary>The method GetCount.</summary>
    /// <param name="count">The argument count.</param>
    /// <returns>The code.</returns>
    abstract GetCount: count: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetAt.</summary>
    /// <param name="index">The argument index.</param>
    /// <param name="key">The argument key.</param>
    /// <returns>The code.</returns>
    abstract GetAt: index: uint32 * key: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method GetValue.</summary>
    /// <param name="key">The argument key.</param>
    /// <param name="value">The argument value.</param>
    /// <returns>The code.</returns>
    abstract GetValue: key: nativeint * value: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method SetValue.</summary>
    /// <param name="key">The argument key.</param>
    /// <param name="value">The argument value.</param>
    /// <returns>The code.</returns>
    abstract SetValue: key: nativeint * value: nativeint -> int
    [<PreserveSig>]
    /// <summary>The method Commit.</summary>
    /// <returns>The code.</returns>
    abstract Commit: unit -> int
