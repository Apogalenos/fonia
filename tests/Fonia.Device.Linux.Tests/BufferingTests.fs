module Fonia.Device.Linux.Tests.BufferingTests

open Xunit
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// The server's default asks for nothing.
/// </summary>
[<Fact>]
let ``the server's default asks for nothing`` () =
    same { TargetBytes = None; MinRequestBytes = None } (Buffering.ask 48000 2 ServerDefault)

/// <summary>
/// Forty milliseconds of stereo at forty-eight thousand hertz is 1920 frames of eight bytes and a quarter of it is the smallest request.
/// </summary>
[<Fact>]
let ``forty milliseconds of stereo at forty-eight thousand hertz is 1920 frames of eight bytes and a quarter of it is the smallest request`` () =
    same { TargetBytes = Some 15360; MinRequestBytes = Some 3840 } (Buffering.ask 48000 2 (TargetMilliseconds 40))

/// <summary>
/// Forty milliseconds of mono at forty-four thousand one hundred hertz is 1764 frames of four bytes.
/// </summary>
[<Fact>]
let ``forty milliseconds of mono at forty-four thousand one hundred hertz is 1764 frames of four bytes`` () =
    same { TargetBytes = Some 7056; MinRequestBytes = Some 1764 } (Buffering.ask 44100 1 (TargetMilliseconds 40))

/// <summary>
/// A fraction of a frame is rounded up to the next frame and the quarter rounds down but never to nothing.
/// </summary>
[<Fact>]
let ``a fraction of a frame is rounded up to the next frame and the quarter rounds down but never to nothing`` () =
    same { TargetBytes = Some 360; MinRequestBytes = Some 88 } (Buffering.ask 44100 2 (TargetMilliseconds 1))
    same { TargetBytes = Some 8; MinRequestBytes = Some 8 } (Buffering.ask 1000 2 (TargetMilliseconds 1))

/// <summary>
/// A target that is not positive is the server's default.
/// </summary>
[<Fact>]
let ``a target that is not positive is the server's default`` () =
    same { TargetBytes = None; MinRequestBytes = None } (Buffering.ask 48000 2 (TargetMilliseconds 0))
    same { TargetBytes = None; MinRequestBytes = None } (Buffering.ask 48000 2 (TargetMilliseconds -5))

/// <summary>
/// Six channels at ninety-six thousand hertz for ten milliseconds is 960 frames of twenty-four bytes.
/// </summary>
[<Fact>]
let ``six channels at ninety-six thousand hertz for ten milliseconds is 960 frames of twenty-four bytes`` () =
    same { TargetBytes = Some 23040; MinRequestBytes = Some 5760 } (Buffering.ask 96000 6 (TargetMilliseconds 10))
