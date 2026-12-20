module Fonia.Device.Android.Tests.CodesTests

open Xunit
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// Each encoding the library can carry has the format number of the NDK's header, and reads back as itself; the one it cannot carry has none, and a number the header does not give has no encoding.
/// </summary>
[<Fact>]
let ``the format numbers are those of the header and round trip`` () =
    same (Some 1) (Codes.formatOf Integer16)
    same (Some 2) (Codes.formatOf FloatingPoint32)
    same (Some 3) (Codes.formatOf Integer24Packed)
    same (Some 4) (Codes.formatOf Integer32)
    same None (Codes.formatOf Integer24In32)

    [ Integer16; FloatingPoint32; Integer24Packed; Integer32 ]
    |> List.iter (fun encoding -> same (Some encoding) (Codes.formatOf encoding |> Option.bind Codes.encodingOf))

    same None (Codes.encodingOf 0)
    same None (Codes.encodingOf 5)
    same None (Codes.encodingOf -1)

/// <summary>
/// The performance modes have the numbers of the header, and a number the header does not give is read as none; the sharing modes the same, with shared for a number not given.
/// </summary>
[<Fact>]
let ``the performance and sharing numbers are those of the header`` () =
    same 10 (Codes.performanceCode PerformanceNone)
    same 11 (Codes.performanceCode PowerSaving)
    same 12 (Codes.performanceCode LowLatency)

    [ PerformanceNone; PowerSaving; LowLatency ]
    |> List.iter (fun mode -> same mode (Codes.performanceOf (Codes.performanceCode mode)))

    same PerformanceNone (Codes.performanceOf 0)
    same PerformanceNone (Codes.performanceOf 99)
    same Exclusive (Codes.sharingOf 0)
    same Shared (Codes.sharingOf 1)
    same Shared (Codes.sharingOf 7)

/// <summary>
/// The system is asked for zero where the caller asked for nothing, the number where the caller asked for one, and the system's own format for an encoding it has no format for.
/// </summary>
[<Fact>]
let ``what is asked of the library is zero for the system's own choice`` () =
    let nothing = Offer.ask automatic
    same (struct (0, 0, 0, 12)) (Codes.asked nothing)

    let specific = { nothing with AskRate = RateOf 44100; AskChannels = ChannelsOf 2; AskEncoding = EncodingOf Integer16 }
    same (struct (44100, 2, 1, 12)) (Codes.asked specific)
    same (struct (44100, 2, 0, 12)) (Codes.asked { specific with AskEncoding = EncodingOf Integer24In32 })
