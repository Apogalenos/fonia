module Fonia.Primitives.Tests.DurationTests

open System
open Xunit
open Fonia.Primitives

/// <summary>
/// Makes a sample rate that the test knows is positive.
/// </summary>
/// <param name="hertz">The rate.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error fault -> failwith $"{fault}"

/// <summary>
/// The whole samples of a duration, for a duration the rule accepts.
/// </summary>
/// <param name="hertz">The rate.</param>
/// <param name="seconds">The duration.</param>
/// <returns>The samples as a plain number.</returns>
let private samplesOf hertz seconds =
    match Duration.samples (rateOf hertz) seconds with
    | Ok count -> count / 1L<sample>
    | Error fault -> failwith $"{fault}"

/// <summary>
/// A hundredth of a second is worked by hand at five rates.
/// </summary>
[<Fact>]
let ``A hundredth of a second is worked by hand at five rates`` () =
    let table = [ 44100, 441L; 48000, 480L; 96000, 960L; 192000, 1920L; 44101, 441L ]

    for hertz, expected in table do
        Assert.Equal(expected, samplesOf hertz 0.01)

/// <summary>
/// Three tenths of a second is worked by hand at five rates.
/// </summary>
[<Fact>]
let ``Three tenths of a second is worked by hand at five rates`` () =
    let table = [ 44100, 13230L; 48000, 14400L; 96000, 28800L; 192000, 57600L; 44101, 13230L ]

    for hertz, expected in table do
        Assert.Equal(expected, samplesOf hertz 0.3)

/// <summary>
/// A half of a sample goes to the even neighbour.
/// </summary>
[<Fact>]
let ``A half of a sample goes to the even neighbour`` () =
    let table = [ 2, 0.25, 0L; 2, 0.75, 2L; 2, 1.25, 2L; 4, 0.625, 2L; 4, 0.875, 4L ]

    for hertz, seconds, expected in table do
        Assert.Equal(expected, samplesOf hertz seconds)

/// <summary>
/// Every count of samples up to a million written as its seconds at 48000 comes back exactly.
/// </summary>
[<Fact>]
let ``Every count of samples up to a million written as its seconds at 48000 comes back exactly`` () =
    for count in 0..1048576 do
        Assert.Equal(int64 count, samplesOf 48000 (float count / 48000.0))

/// <summary>
/// The largest counts the stored patches and budgets use come back exactly at 48000.
/// </summary>
[<Fact>]
let ``The largest counts the stored patches and budgets use come back exactly at 48000`` () =
    for count in [ 4194304L; 16777216L; 2147483647L; 1099511627776L ] do
        Assert.Equal(count, samplesOf 48000 (float count / 48000.0))

/// <summary>
/// The same seconds at 44100 are the product rounded, worked by hand.
/// </summary>
[<Fact>]
let ``The same seconds at 44100 are the product rounded, worked by hand`` () =
    let table = [ 4800L, 4410L; 7L, 6L; 0L, 0L; 48000L, 44100L; 1L, 1L; 100L, 92L ]

    for count, expected in table do
        Assert.Equal(expected, samplesOf 44100 (float count / 48000.0))

/// <summary>
/// A duration compiled at two rates is the same time within half a sample.
/// </summary>
[<Fact>]
let ``A duration compiled at two rates is the same time within half a sample`` () =
    for seconds in [ 0.0; 1e-5; 0.00123; 0.01; 0.3; 2.0 ] do
        for hertz in [ 44100; 48000; 96000; 192000; 44101 ] do
            let error = abs (float (samplesOf hertz seconds) / float hertz - seconds)
            Assert.True(error <= 0.5 / float hertz)

/// <summary>
/// A duration that is not a number, is negative or is too long is a typed fault.
/// </summary>
[<Fact>]
let ``A duration that is not a number, is negative or is too long is a typed fault`` () =
    let rate = rateOf 48000
    Assert.Equal(Error TimeNotNumber, Duration.samples rate nan)
    Assert.Equal(Error(TimeNegative -0.5), Duration.samples rate -0.5)
    Assert.Equal(Error(TimeTooLong 1e300), Duration.samples rate 1e300)
    Assert.Equal(Error(TimeTooLong infinity), Duration.samples rate infinity)
    Assert.Equal(Ok 0L<sample>, Duration.samples rate -0.0)

/// <summary>
/// The fractional form keeps the part of a sample and narrows once.
/// </summary>
[<Fact>]
let ``The fractional form keeps the part of a sample and narrows once`` () =
    let rate = rateOf 44100
    Assert.Equal(Ok(float32 (0.0003 * 44100.0)), Duration.fractional rate 0.0003)
    Assert.Equal(Error TimeNotNumber, Duration.fractional rate nan)

/// <summary>
/// A position in seconds becomes samples by one product narrowed once.
/// </summary>
[<Fact>]
let ``A position in seconds becomes samples by one product narrowed once`` () =
    let rate = rateOf 48000
    Assert.Equal(float32 (float 0.00025f * 48000.0), Duration.narrowedPosition rate 0.00025f)
    Assert.True(Single.IsNaN(Duration.narrowedPosition rate nanf))
