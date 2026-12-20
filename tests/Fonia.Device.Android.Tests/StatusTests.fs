module Fonia.Device.Android.Tests.StatusTests

open Xunit
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// Each code the NDK's header names reads as its status, and a code it does not name keeps its number.
/// </summary>
[<Fact>]
let ``every result code of the header reads as its own status`` () =
    [ -899, Disconnected
      -898, IllegalArgument
      -896, Internal
      -895, InvalidState
      -892, InvalidHandle
      -890, Unimplemented
      -889, Unavailable
      -888, NoFreeHandles
      -887, NoMemory
      -885, TimedOut
      -883, InvalidFormat
      -882, OutOfRange
      -881, NoService
      -880, InvalidRate
      -1, Unlisted -1
      -870, Unlisted -870 ]
    |> List.iter (fun (code, status) -> same status (Status.ofCode code))

/// <summary>
/// Only a refused format, rate, argument or range says that the request is the cause of a failed opening.
/// </summary>
[<Fact>]
let ``a failure to open means a refused format only when the system says so`` () =
    [ InvalidFormat, true
      InvalidRate, true
      IllegalArgument, true
      OutOfRange, true
      Disconnected, false
      InvalidState, false
      InvalidHandle, false
      Unavailable, false
      NoFreeHandles, false
      NoMemory, false
      TimedOut, false
      NoService, false
      Internal, false
      Unimplemented, false
      Unlisted -5, false ]
    |> List.iter (fun (status, refused) -> same refused (Status.meansFormatRefused status))
