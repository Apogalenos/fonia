module Fonia.Device.Windows.Tests.LayoutTests

open System
open System.Reflection
open System.Runtime.InteropServices
open Xunit
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.ComDeclarations
open Fonia.Device.Windows.Tests.FormatTests

/// <summary>
/// The fields of a structure in declaration order with their offsets as the marshaller lays them out.
/// </summary>
/// <returns>Each field's declared name with its offset.</returns>
let offsets<'shape> () =
    typeof<'shape>.GetFields(BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic)
    |> Array.map (fun field -> field.Name.TrimEnd('@'), int (Marshal.OffsetOf(typeof<'shape>, field.Name)))

/// <summary>
/// WAVEFORMATEX is eighteen bytes with its fields at the offsets mmreg.h gives, as the documentation tabulates them.
/// </summary>
[<Fact>]
let ``the plain wave format has the documented size and offsets`` () =
    same 18 (Marshal.SizeOf<WaveFormatEx>())

    same
        [| "FormatTag", 0; "Channels", 2; "SamplesPerSec", 4; "AvgBytesPerSec", 8; "BlockAlign", 12; "BitsPerSample", 14; "ExtraSize", 16 |]
        (offsets<WaveFormatEx> ())

/// <summary>
/// WAVEFORMATEXTENSIBLE is forty bytes: the plain format, the valid bits at 18, the mask at 20 and the sub-format at 24.
/// </summary>
[<Fact>]
let ``the extensible wave format has the documented size and offsets`` () =
    same 40 (Marshal.SizeOf<WaveFormatExtensible>())
    same [| "Format", 0; "ValidBitsPerSample", 18; "ChannelMask", 20; "SubFormat", 24 |] (offsets<WaveFormatExtensible> ())

/// <summary>
/// PROPERTYKEY is twenty bytes, its format identifier first; PROPVARIANT's union starts at 8 and the structure is 8 plus two pointers.
/// </summary>
[<Fact>]
let ``the property key and the property variant have the documented size and offsets`` () =
    same 20 (Marshal.SizeOf<PropertyKey>())
    same [| "FormatId", 0; "PropertyId", 16 |] (offsets<PropertyKey> ())
    same (8 + 2 * IntPtr.Size) (Marshal.SizeOf<PropertyVariant>())
    same [| "Type", 0; "First", 2; "Second", 4; "Third", 6; "Pointer", 8; "Further", 8 + IntPtr.Size |] (offsets<PropertyVariant> ())

/// <summary>
/// The structure the marshaller writes for a stereo float format is, byte for byte, what the format writer gives and what the byte layout of the documentation says: two independent descriptions of the same structure.
/// </summary>
[<Fact>]
let ``the marshalled structure equals the written bytes and the documented bytes`` () =
    let structure =
        { Format =
            { FormatTag = 0xFFFEus
              Channels = 2us
              SamplesPerSec = 48000u
              AvgBytesPerSec = 384000u
              BlockAlign = 8us
              BitsPerSample = 32us
              ExtraSize = 22us }
          ValidBitsPerSample = 32us
          ChannelMask = 3u
          SubFormat = Identifiers.floatSubFormat }

    let memory = Marshal.AllocHGlobal 40

    try
        Marshal.StructureToPtr(structure, memory, false)
        let bytes = Array.zeroCreate<byte> 40
        Marshal.Copy(memory, bytes, 0, 40)
        same stereoFloatExtensible bytes
        same (MixFormat.toBytes stereoFloat) bytes
        same structure (Marshal.PtrToStructure<WaveFormatExtensible> memory)
        same 22us (Marshal.PtrToStructure<WaveFormatEx> memory).ExtraSize
    finally
        Marshal.FreeHGlobal memory

/// <summary>
/// The identifier written on a hand-declared interface.
/// </summary>
/// <returns>The identifier.</returns>
let declared<'shape> () = typeof<'shape>.GetCustomAttribute<GuidAttribute>().Value |> Guid

/// <summary>
/// Every identifier of an interface written for the vtable route is the one written, separately, on the hand-declared COM interface of the same name.
/// </summary>
[<Fact>]
let ``the identifiers equal those of the declared interfaces`` () =
    same Identifiers.enumeratorInterface (declared<IMMDeviceEnumerator> ())
    same Identifiers.deviceInterface (declared<IMMDevice> ())
    same Identifiers.audioClientInterface (declared<IAudioClient> ())
    same Identifiers.audioClient3Interface (declared<IAudioClient3> ())
    same Identifiers.renderClientInterface (declared<IAudioRenderClient> ())
    same Identifiers.propertyStoreInterface (declared<IPropertyStore> ())

/// <summary>
/// A method of a hand-declared interface, and the table position the backend uses for it.
/// </summary>
type Declaration =
    {
        /// The declared interface.
        Interface: Type
        /// The method's name.
        Method: string
        /// The position in the table that the backend's constants give.
        Position: int
    }

/// <summary>
/// Every table position the backend uses is three plus the method's index in the declaration of the interface in the order of the header.
/// </summary>
[<Fact>]
let ``the table positions equal the declaration order of the interfaces`` () =
    let positionOf declaration =
        let names = declaration.Interface.GetMethods() |> Array.sortBy _.MetadataToken |> Array.map _.Name
        3 + Array.findIndex ((=) declaration.Method) names

    let cases =
        [ { Interface = typeof<IMMDeviceEnumerator>; Method = "GetDefaultAudioEndpoint"; Position = Identifiers.Slots.enumeratorGetDefaultAudioEndpoint }
          { Interface = typeof<IMMDevice>; Method = "Activate"; Position = Identifiers.Slots.deviceActivate }
          { Interface = typeof<IMMDevice>; Method = "OpenPropertyStore"; Position = Identifiers.Slots.deviceOpenPropertyStore }
          { Interface = typeof<IMMDevice>; Method = "GetId"; Position = Identifiers.Slots.deviceGetId }
          { Interface = typeof<IAudioClient>; Method = "Initialize"; Position = Identifiers.Slots.clientInitialize }
          { Interface = typeof<IAudioClient>; Method = "GetBufferSize"; Position = Identifiers.Slots.clientGetBufferSize }
          { Interface = typeof<IAudioClient>; Method = "GetStreamLatency"; Position = Identifiers.Slots.clientGetStreamLatency }
          { Interface = typeof<IAudioClient>; Method = "GetCurrentPadding"; Position = Identifiers.Slots.clientGetCurrentPadding }
          { Interface = typeof<IAudioClient>; Method = "IsFormatSupported"; Position = Identifiers.Slots.clientIsFormatSupported }
          { Interface = typeof<IAudioClient>; Method = "GetMixFormat"; Position = Identifiers.Slots.clientGetMixFormat }
          { Interface = typeof<IAudioClient>; Method = "GetDevicePeriod"; Position = Identifiers.Slots.clientGetDevicePeriod }
          { Interface = typeof<IAudioClient>; Method = "Start"; Position = Identifiers.Slots.clientStart }
          { Interface = typeof<IAudioClient>; Method = "Stop"; Position = Identifiers.Slots.clientStop }
          { Interface = typeof<IAudioClient>; Method = "Reset"; Position = Identifiers.Slots.clientReset }
          { Interface = typeof<IAudioClient>; Method = "SetEventHandle"; Position = Identifiers.Slots.clientSetEventHandle }
          { Interface = typeof<IAudioClient>; Method = "GetService"; Position = Identifiers.Slots.clientGetService }
          { Interface = typeof<IAudioClient3>; Method = "GetService"; Position = Identifiers.Slots.clientGetService }
          { Interface = typeof<IAudioClient3>; Method = "GetSharedModeEnginePeriod"; Position = Identifiers.Slots.client3GetSharedModeEnginePeriod }
          { Interface = typeof<IAudioRenderClient>; Method = "GetBuffer"; Position = Identifiers.Slots.renderGetBuffer }
          { Interface = typeof<IAudioRenderClient>; Method = "ReleaseBuffer"; Position = Identifiers.Slots.renderReleaseBuffer }
          { Interface = typeof<IPropertyStore>; Method = "GetValue"; Position = Identifiers.Slots.propertyStoreGetValue } ]

    for declaration in cases do
        same (declaration.Interface.Name, declaration.Method, declaration.Position) (declaration.Interface.Name, declaration.Method, positionOf declaration)

/// <summary>
/// The flag values are the SDK's as recalled: shared is 0, the event callback flag is 0x40000, the silent buffer flag is 2.
/// </summary>
[<Fact>]
let ``the flags are the recalled values`` () =
    same 0 Identifiers.SharedMode
    same 0x40000 Identifiers.EventCallbackFlag
    same 2 Identifiers.SilentBufferFlag
    same 0x17u Identifiers.AllContexts
    same 0 Identifiers.RenderFlow
    same 0 Identifiers.ConsoleRole

/// <summary>
/// Off Windows, every call of the real seam that begins with a library answers that the library is absent, as a value; on Windows the read of the endpoint is not that answer. No call that follows a pointer is made.
/// </summary>
[<Fact>]
let ``the real seam answers a missing library as a value`` () =
    let absent call = Error { FailedCall = call; Outcome = LibraryAbsent }

    match OperatingSystem.IsWindows() with
    | false ->
        same (absent ReadEndpoint) (System.real.Read())
        same (absent ActivateClient) (System.real.Activate())
        same (absent MakeEvent) (System.real.MakeEvent())
        same (absent CloseEvent) (System.real.CloseEvent 5n)

        match System.real.Enter() with
        | Error failure -> same { FailedCall = EnterThread; Outcome = LibraryAbsent } failure
        | Ok _ -> Assert.Fail "a thread was entered without a library"
    | true ->
        match System.real.Read() with
        | Error { Outcome = LibraryAbsent } -> Assert.Fail "ole32 is absent on Windows"
        | Error _
        | Ok _ -> ()
