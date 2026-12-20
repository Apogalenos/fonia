module Fonia.Device.Windows.Tests.MappingTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// Every call is named as the system names it, in the order of the type, and the eighteen names are all different.
/// </summary>
[<Fact>]
let ``every call is named as the system names it and the names are all different`` () =
    let cases =
        [ ReadEndpoint, "IMMDeviceEnumerator::GetDefaultAudioEndpoint"
          ActivateClient, "IMMDevice::Activate"
          CheckFormat, "IAudioClient::IsFormatSupported"
          InitialiseClient, "IAudioClient::Initialize"
          MakeEvent, "CreateEventW"
          BindEvent, "IAudioClient::SetEventHandle"
          ReadBufferSize, "IAudioClient::GetBufferSize"
          ReadStreamLatency, "IAudioClient::GetStreamLatency"
          OpenRenderClient, "IAudioClient::GetService"
          StartClient, "IAudioClient::Start"
          StopClient, "IAudioClient::Stop"
          ResetClient, "IAudioClient::Reset"
          CloseEvent, "CloseHandle"
          EnterThread, "AvSetMmThreadCharacteristicsW"
          WaitForEvent, "WaitForSingleObject"
          ReadPadding, "IAudioClient::GetCurrentPadding"
          TakeBuffer, "IAudioRenderClient::GetBuffer"
          GiveBuffer, "IAudioRenderClient::ReleaseBuffer" ]

    for call, expected in cases do
        same expected (Call.name call)

    let names = cases |> List.map snd
    same 18 (List.length names)
    same 18 (List.length (List.distinct names))

/// <summary>
/// Each call names the library it goes through: the kernel library for events and waiting, the scheduler's library for entering the thread, and the COM library for the other fourteen.
/// </summary>
[<Fact>]
let ``each call names the library it goes through`` () =
    let cases =
        [ MakeEvent, "kernel32.dll"
          CloseEvent, "kernel32.dll"
          WaitForEvent, "kernel32.dll"
          EnterThread, "avrt.dll"
          ReadEndpoint, "ole32.dll"
          ActivateClient, "ole32.dll"
          CheckFormat, "ole32.dll"
          InitialiseClient, "ole32.dll"
          BindEvent, "ole32.dll"
          ReadBufferSize, "ole32.dll"
          ReadStreamLatency, "ole32.dll"
          OpenRenderClient, "ole32.dll"
          StartClient, "ole32.dll"
          StopClient, "ole32.dll"
          ResetClient, "ole32.dll"
          ReadPadding, "ole32.dll"
          TakeBuffer, "ole32.dll"
          GiveBuffer, "ole32.dll" ]

    for call, expected in cases do
        same expected (Call.library call)

    same 18 (List.length cases)

/// <summary>
/// A failure of the system maps to the port's fault: the device gone for a lost code or a damaged format, the library's name when it is absent, and otherwise the call's name with the number, over every call of the type.
/// </summary>
[<Fact>]
let ``a failure of the system maps to the port's fault with the call name or the library name`` () =
    let failure outcome = { FailedCall = StartClient; Outcome = outcome }
    let refused code = SystemRefused { Call = "IAudioClient::Start"; Code = code }

    let cases =
        [ Returned DeviceInvalidated, DeviceGone
          Returned ServiceNotRunning, DeviceGone
          Returned ResourcesInvalidated, DeviceGone
          Returned ElementNotFound, DeviceGone
          Returned RpcDisconnected, DeviceGone
          Returned DeviceInUse, refused -2004287478
          Returned AccessDenied, refused -2147024891
          Returned(Unrecognised -5), refused -5
          Returned UnsupportedFormat, refused -2004287480
          Win32Error 6, refused 6
          FormatDamaged(TooShort 3), DeviceGone
          LibraryAbsent, SystemAbsent "ole32.dll" ]

    for outcome, expected in cases do
        same expected (WindowsDevice.systemFault (failure outcome))

    same (SystemAbsent "kernel32.dll") (WindowsDevice.systemFault { FailedCall = MakeEvent; Outcome = LibraryAbsent })
    same (SystemAbsent "avrt.dll") (WindowsDevice.systemFault { FailedCall = EnterThread; Outcome = LibraryAbsent })

    let calls =
        [ ReadEndpoint, "IMMDeviceEnumerator::GetDefaultAudioEndpoint"
          ActivateClient, "IMMDevice::Activate"
          CheckFormat, "IAudioClient::IsFormatSupported"
          InitialiseClient, "IAudioClient::Initialize"
          MakeEvent, "CreateEventW"
          BindEvent, "IAudioClient::SetEventHandle"
          ReadBufferSize, "IAudioClient::GetBufferSize"
          ReadStreamLatency, "IAudioClient::GetStreamLatency"
          OpenRenderClient, "IAudioClient::GetService"
          StartClient, "IAudioClient::Start"
          StopClient, "IAudioClient::Stop"
          ResetClient, "IAudioClient::Reset"
          CloseEvent, "CloseHandle"
          EnterThread, "AvSetMmThreadCharacteristicsW"
          WaitForEvent, "WaitForSingleObject"
          ReadPadding, "IAudioClient::GetCurrentPadding"
          TakeBuffer, "IAudioRenderClient::GetBuffer"
          GiveBuffer, "IAudioRenderClient::ReleaseBuffer" ]

    for call, name in calls do
        same (SystemRefused { Call = name; Code = -2004287478 }) (WindowsDevice.systemFault { FailedCall = call; Outcome = Returned DeviceInUse })
        same DeviceGone (WindowsDevice.systemFault { FailedCall = call; Outcome = Returned DeviceInvalidated })

/// <summary>
/// With a granted format a failed call maps an unsupported format to that grant, and every other outcome as the system's own fault does.
/// </summary>
[<Fact>]
let ``a failed call with a granted format refuses the format only for an unsupported format`` () =
    let granted = Fonia.Output.Request.grant automatic (Offer.destination builtIn)
    let failure outcome = { FailedCall = StartClient; Outcome = outcome }
    same (FormatRefused granted) (WindowsDevice.faultOf granted (failure (Returned UnsupportedFormat)))
    same DeviceGone (WindowsDevice.faultOf granted (failure (Returned DeviceInvalidated)))
    same (SystemRefused { Call = "IAudioClient::Start"; Code = -2004287478 }) (WindowsDevice.faultOf granted (failure (Returned DeviceInUse)))
    same (SystemAbsent "ole32.dll") (WindowsDevice.faultOf granted (failure LibraryAbsent))
    same (SystemRefused { Call = "IAudioClient::Start"; Code = 6 }) (WindowsDevice.faultOf granted (failure (Win32Error 6)))

/// <summary>
/// A device that could not be opened maps to the port's fault: a refused format carries its grant, a refused client format carries its grant, a system failure maps as the system's fault does, and a refused mix format or a buffer of no frames is the device gone.
/// </summary>
[<Fact>]
let ``an opening refusal maps to the port's fault`` () =
    let granted = Fonia.Output.Request.grant automatic (Offer.destination builtIn)
    same (FormatRefused granted) (WindowsDevice.faultOfOpening (ClientFormatRefused granted))
    same (SystemAbsent "ole32.dll") (WindowsDevice.faultOfOpening (SystemFailed { FailedCall = ReadEndpoint; Outcome = LibraryAbsent }))
    same (SystemRefused { Call = "IAudioClient::Initialize"; Code = -2004287478 }) (WindowsDevice.faultOfOpening (SystemFailed { FailedCall = InitialiseClient; Outcome = Returned DeviceInUse }))
    same DeviceGone (WindowsDevice.faultOfOpening (SystemFailed { FailedCall = ReadEndpoint; Outcome = Returned DeviceInvalidated }))
    same DeviceGone (WindowsDevice.faultOfOpening (MixFormatRefused NoChannels))
    same DeviceGone (WindowsDevice.faultOfOpening (BufferUnusable 0))

/// <summary>
/// What the port's host is told of each of the thirteen events of the backend: another endpoint, another format, an unreadable endpoint, an invalidated device and a faulted source become the port's events, and the other eight become nothing.
/// </summary>
[<Fact>]
let ``each event of the backend is offered to the port or belongs only to the account`` () =
    let unreadable = { FailedCall = ReadEndpoint; Outcome = Returned ElementNotFound }
    let invalidated = { FailedCall = ReadPadding; Outcome = Returned DeviceInvalidated }

    let otherEndpoint =
        { RatesOffered = OnlyRate 44100
          NaturalRate = 44100
          ChannelsOffered = 2
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    let surroundEndpoint =
        { RatesOffered = OnlyRate 48000
          NaturalRate = 48000
          ChannelsOffered = 6
          NaturalChannels = 6
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    let cases =
        [ DefaultEndpointChanged "{other}", Some Fonia.Device.DeviceEvent.DefaultOutputChanged
          MixFormatChanged { stereoMix with Rate = 44100 }, Some(Fonia.Device.DeviceEvent.FormatChanged otherEndpoint)
          MixFormatChanged { stereoMix with Channels = 6; ChannelMask = 0x3Fu }, Some(Fonia.Device.DeviceEvent.FormatChanged surroundEndpoint)
          EndpointUnreadable unreadable, Some Fonia.Device.DeviceEvent.DeviceRemoved
          Invalidated invalidated, Some Fonia.Device.DeviceEvent.DeviceRemoved
          LoopFaulted("InvalidOperationException", "m"), Some(Fonia.Device.DeviceEvent.CallbackFaulted("InvalidOperationException", "m"))
          CallFailed unreadable, None
          StartRefused unreadable, None
          StopRefused unreadable, None
          EventNeverFired 3, None
          WaitFailed -1, None
          PaddingBeyondBuffer(481, 480), None
          NotPrioritised 5, None
          LoopStillInside, None ]

    for event, expected in cases do
        same expected (Offer.portEvent builtIn event)
