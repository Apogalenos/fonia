module Fonia.Device.Browser.Tests.DescriptionTests

open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// What a fake of the page's reads answers.
/// </summary>
type private Answers =
    {
        /// The context's reading, or why the page could not make a context.
        Output: Result<BrowserContextReading, PageFault>
    }

let private reading =
    {
        ContextRate = 48000
        ContextChannels = 2
        ContextBaseLatency = 0.0058125
        ContextOutputLatency = 0.016
    }

let private expected =
    {
        DeviceName = None
        DeviceMaker = None
        Chip = ChipNotStated
        Connection = ConnectionNotStated
        Frequency = Some 48000<Hz>
        HardwareSamples = SampleFormatNotStated
        HardwareChannels = Some 2
        Program =
            Some
                {
                    ProgramFrequency = 48000<Hz>
                    ProgramChannels = 2
                    ProgramSamples = FloatingSamples 32
                }
        HardwareBuffer = None
        Delay =
            Some
                {
                    DelayFrames = 1047
                    DelayTime = 1047.0<s> / 48000.0
                }
    }

let private answers = { Output = Ok reading }

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told =
    BrowserDescription.describeWith { Output = fun () -> told.Output } ()

/// <summary>
/// Every property known gives exactly the description written by hand.
/// </summary>
[<Fact>]
let ``every property known gives the description written by hand`` () = same (Ok expected) (described answers)

/// <summary>
/// The browser states no device name, maker, chip, connection or hardware format however the context answers.
/// </summary>
[<Fact>]
let ``the browser states no name, maker, chip, connection or hardware format`` () =
    match described answers with
    | Error fault -> Assert.Fail $"expected a description but got %A{fault}"
    | Ok description ->
        same None description.DeviceName
        same None description.DeviceMaker
        same ChipNotStated description.Chip
        same ConnectionNotStated description.Connection
        same SampleFormatNotStated description.HardwareSamples
        same None description.HardwareBuffer

/// <summary>
/// Each property the context does not state becomes its not stated case and the rest stands.
/// </summary>
[<Fact>]
let ``each property the context does not state is not stated and the rest stands`` () =
    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    Delay = None
            })
        (described { Output = Ok { reading with ContextRate = 0 } })

    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    Delay = None
            })
        (described { Output = Ok { reading with ContextRate = -48000 } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 768
                                DelayTime = 768.0<s> / 48000.0
                            }
            })
        (described { Output = Ok { reading with ContextBaseLatency = 0.0 } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 279
                                DelayTime = 279.0<s> / 48000.0
                            }
            })
        (described { Output = Ok { reading with ContextOutputLatency = 0.0 } })

    same
        (Ok { expected with Delay = None })
        (described
            { Output =
                Ok
                    { reading with
                        ContextBaseLatency = 0.0
                        ContextOutputLatency = 0.0 } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 768
                                DelayTime = 768.0<s> / 48000.0
                            }
            })
        (described { Output = Ok { reading with ContextBaseLatency = -1.0 } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 279
                                DelayTime = 279.0<s> / 48000.0
                            }
            })
        (described { Output = Ok { reading with ContextOutputLatency = nan } })

    same
        (Ok { expected with Delay = None })
        (described { Output = Ok { reading with ContextBaseLatency = infinity; ContextOutputLatency = 0.0 } })

/// <summary>
/// The program follows the context's rate and channels: its own rate, up to two channels and float32.
/// </summary>
[<Fact>]
let ``the program follows the context's rate and channels`` () =
    let six =
        { reading with
            ContextRate = 44100
            ContextChannels = 6
            ContextBaseLatency = 0.0
            ContextOutputLatency = 0.016 }

    same
        (Ok
            {
                expected with
                    Frequency = Some 44100<Hz>
                    HardwareChannels = Some 6
                    Program =
                        Some
                            {
                                ProgramFrequency = 44100<Hz>
                                ProgramChannels = 2
                                ProgramSamples = FloatingSamples 32
                            }
                    Delay =
                        Some
                            {
                                DelayFrames = 706
                                DelayTime = 706.0<s> / 44100.0
                            }
            })
        (described { Output = Ok six })

    same
        (Ok
            {
                expected with
                    HardwareChannels = Some 1
                    Program =
                        Some
                            {
                                ProgramFrequency = 48000<Hz>
                                ProgramChannels = 1
                                ProgramSamples = FloatingSamples 32
                            }
            })
        (described { Output = Ok { reading with ContextChannels = 1 } })

/// <summary>
/// A destination of no channels is the fault of no output device, and a rate of zero or less is only not stated.
/// </summary>
[<Fact>]
let ``no default output is a typed fault`` () =
    same (Error NoOutputDevice) (described { Output = Ok { reading with ContextChannels = 0 } })
    same (Error NoOutputDevice) (described { Output = Ok { reading with ContextChannels = -2 } })
    same (Error(DescriptionRefused(SystemAbsent "AudioContext"))) (described { Output = Error AudioNotAvailable })
    same (Error(DescriptionRefused(DeviceFaulted("ContextRefused", "denied")))) (described { Output = Error(ContextRefused "denied") })

/// <summary>
/// The page's own reads make one suspended context, read its figures and close it, connecting and resuming nothing.
/// </summary>
[<Fact>]
let ``the page's own reads describe the context and close it without playing`` () =
    let page, calls =
        pageOf
            { running with
                ScriptRate = 48000
                ScriptChannels = 2
                ScriptBaseLatency = 0.0058125
                ScriptOutputLatency = 0.016 }

    same (Ok expected) (BrowserDescription.describeWith (BrowserSystem.descriptionOf page) ())
    same 1 calls.ContextsClosed.Value
    same [] calls.Attached.Value
    same 0 calls.Resumed.Value
    same 0 calls.SinksReleased.Value

/// <summary>
/// A page that cannot make a context is told as the absence of the audio context, and nothing is closed.
/// </summary>
[<Fact>]
let ``a page that cannot make a context is an absent audio context`` () =
    let page, calls = pageOf { running with ScriptCreateFault = Some AudioNotAvailable }
    same (Error(DescriptionRefused(SystemAbsent "AudioContext"))) (BrowserDescription.describeWith (BrowserSystem.descriptionOf page) ())
    same 0 calls.ContextsClosed.Value
