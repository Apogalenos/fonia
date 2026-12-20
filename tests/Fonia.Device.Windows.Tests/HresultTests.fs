module Fonia.Device.Windows.Tests.HresultTests

open Xunit
open Microsoft.FSharp.Reflection
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support

let table =
    [ SFalse, 0x00000001
      BufferEmptySuccess, 0x08890001
      ThreadAlreadyRegisteredSuccess, 0x08890002
      PositionStalledSuccess, 0x08890003
      NotInitialised, 0x88890001
      AlreadyInitialised, 0x88890002
      WrongEndpointType, 0x88890003
      DeviceInvalidated, 0x88890004
      NotStopped, 0x88890005
      BufferTooLarge, 0x88890006
      OutOfOrder, 0x88890007
      UnsupportedFormat, 0x88890008
      InvalidSize, 0x88890009
      DeviceInUse, 0x8889000A
      BufferOperationPending, 0x8889000B
      ThreadNotRegistered, 0x8889000C
      ExclusiveModeNotAllowed, 0x8889000E
      EndpointCreateFailed, 0x8889000F
      ServiceNotRunning, 0x88890010
      EventHandleNotExpected, 0x88890011
      ExclusiveModeOnly, 0x88890012
      BufferDurationPeriodNotEqual, 0x88890013
      EventHandleNotSet, 0x88890014
      IncorrectBufferSize, 0x88890015
      BufferSizeError, 0x88890016
      CpuUsageExceeded, 0x88890017
      BufferError, 0x88890018
      BufferSizeNotAligned, 0x88890019
      InvalidDevicePeriod, 0x88890020
      InvalidStreamFlag, 0x88890021
      EndpointOffloadNotCapable, 0x88890022
      OutOfOffloadResources, 0x88890023
      OffloadModeOnly, 0x88890024
      NonOffloadModeOnly, 0x88890025
      ResourcesInvalidated, 0x88890026
      RawModeUnsupported, 0x88890027
      EnginePeriodicityLocked, 0x88890028
      EngineFormatLocked, 0x88890029
      HeadTrackingEnabled, 0x88890030
      HeadTrackingUnsupported, 0x88890040
      NotImplemented, 0x80004001
      NoInterface, 0x80004002
      NullPointer, 0x80004003
      Failed, 0x80004005
      Unexpected, 0x8000FFFF
      AccessDenied, 0x80070005
      OutOfMemory, 0x8007000E
      InvalidArgument, 0x80070057
      ElementNotFound, 0x80070490
      ClassNotRegistered, 0x80040154
      NotInitialisedCom, 0x800401F0
      ChangedMode, 0x80010106
      RpcDisconnected, 0x80010108
      NoAggregation, 0x80040110 ]

/// <summary>
/// Every named code gives its case, and its case gives the code back.
/// </summary>
[<Fact>]
let ``every named code is its case and the case gives the code back`` () =
    for named, number in table do
        same (Some named) (Hresult.ofCode number)
        same number (Hresult.code named)

/// <summary>
/// The table above names every case of the type but the one that holds a number, so no case is left without a code in the module.
/// </summary>
[<Fact>]
let ``the module names every case of the type`` () =
    let cases = FSharpType.GetUnionCases typeof<Hresult> |> Array.map _.Name |> Array.sort
    let tabled = table |> List.map (fun (named, _) -> (FSharpValue.GetUnionFields(named, typeof<Hresult>) |> fst).Name) |> List.append [ "Unrecognised" ] |> List.sort |> Array.ofList
    let listed = Hresult.all |> List.map (fun named -> (FSharpValue.GetUnionFields(named, typeof<Hresult>) |> fst).Name) |> List.append [ "Unrecognised" ] |> List.sort |> Array.ofList
    same cases tabled
    same cases listed

/// <summary>
/// Success is not a case; the codes of the table are distinct.
/// </summary>
[<Fact>]
let ``zero is success and no two cases share a code`` () =
    same None (Hresult.ofCode 0)
    same (List.length table) (table |> List.map snd |> List.distinct |> List.length)

/// <summary>
/// A number nobody named is a case that holds it, and gives it back; any number but zero is some case. The numbers are spread over the whole range of 32 bits by a stride, and the edges are pinned beside them.
/// </summary>
[<Fact>]
let ``any code but zero is a case and the case gives the code back`` () =
    let spread = [ for index in 0 .. 9999 -> int (uint32 index * 429497u) ]
    let edges = [ 1; -1; System.Int32.MaxValue; System.Int32.MinValue; 0x7fffffff; 0x80000000 ]

    for number in spread @ edges do
        match Hresult.ofCode number with
        | None -> same 0 number
        | Some named -> same number (Hresult.code named)

/// <summary>
/// Codes the table does not name, at its edges, are held as numbers.
/// </summary>
[<Fact>]
let ``a number the list does not name is held as a number`` () =
    for number in [ -1; 2; 0x08890004; 0x88890000; 0x8889000D; 0x88890027 + 100; System.Int32.MinValue; System.Int32.MaxValue ] do
        same (Some(Unrecognised number)) (Hresult.ofCode number)

/// <summary>
/// The severity bit is the sign: the informational successes of the audio client are not failures.
/// </summary>
[<Fact>]
let ``only a negative code is a failure`` () =
    same false (Hresult.isFailure 0)
    same false (Hresult.isFailure (Hresult.code SFalse))
    same false (Hresult.isFailure (Hresult.code BufferEmptySuccess))
    same true (Hresult.isFailure (Hresult.code DeviceInvalidated))
    same true (Hresult.isFailure (Hresult.code UnsupportedFormat))
    same true (Hresult.isFailure System.Int32.MinValue)

/// <summary>
/// Which cases mean the endpoint is gone and which that the format is refused.
/// </summary>
[<Fact>]
let ``the cases that mean the device is lost and the format refused are these`` () =
    let lost = [ DeviceInvalidated; ServiceNotRunning; ResourcesInvalidated; ElementNotFound; RpcDisconnected ]

    for named in Hresult.all do
        same (List.contains named lost) (Hresult.meansDeviceLost named)
        same (named = UnsupportedFormat) (Hresult.meansFormatRefused named)

    same false (Hresult.meansDeviceLost (Unrecognised 5))
    same false (Hresult.meansFormatRefused (Unrecognised 5))
