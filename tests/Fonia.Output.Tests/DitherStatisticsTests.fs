module Fonia.Output.Tests.DitherStatisticsTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

let private count = 1 <<< 20

let private offsets =
    lazy
        (let key = Triangular(NoiseKey.ofSeed 0x1234UL 7UL)
         Array.init count (fun position -> Dither.offsetAt key (uint64 position * 1UL<sample>)))

/// <summary>
/// The mean of the offsets lies within 0.002 of the mean the specification states, minus 2^-24.
/// </summary>
/// <remarks>
/// Written before the run. The variance of one offset is 1/6, so the standard deviation of the mean of 2^20 is
/// sqrt(1/6 / 2^20) = 0.000399, and 0.002 is five of them: a correct generator exceeds it about once in 1.7 million runs.
/// The offset of the specification is not exactly centred: its mean is -2^-24, which is 6e-8 and below the bound by a factor
/// of thirty thousand, so the bound is taken around zero.
/// </remarks>
[<Fact>]
let ``the mean of the triangular offset is zero within five standard deviations of the mean`` () =
    let mean = Array.average offsets.Value
    Assert.True(abs mean < 0.002, $"mean {mean}")

/// <summary>
/// The variance of the offsets lies within 0.001 of one sixth of a step squared.
/// </summary>
/// <remarks>
/// Written before the run. The triangular density on [-1, 1) has variance 1/6 and a fourth central moment of 2.4 times
/// the square of the variance (an excess kurtosis of -0.6), so the variance of the sample variance is
/// (1.4 / 36) / 2^20 and its standard deviation 0.000193; 0.001 is more than five of them.
/// </remarks>
[<Fact>]
let ``the variance of the triangular offset is one sixth of a step squared`` () =
    let values = offsets.Value
    let mean = Array.average values
    let variance = values |> Array.averageBy (fun value -> (value - mean) * (value - mean))
    Assert.True(abs (variance - 1.0 / 6.0) < 0.001, $"variance {variance}")

/// <summary>
/// The share of offsets in each of the eight bins of a quarter step across [-1, 1) lies within 0.0025 of the triangular density's: 1/32, 3/32, 5/32, 7/32, 7/32, 5/32, 3/32, 1/32.
/// </summary>
/// <remarks>
/// Written before the run. The density 1 - |x| integrated over a bin gives the shares above. A share p over 2^20 offsets
/// has a standard deviation sqrt(p (1 - p) / 2^20), largest at p = 7/32, where it is 0.000404; 0.0025 is more than six of them.
/// </remarks>
[<Fact>]
let ``the offsets fall in the bins of a triangular density`` () =
    let shares =
        offsets.Value
        |> Array.countBy (fun value -> int (Math.Floor((value + 1.0) / 0.25)))
        |> Map.ofArray

    let expected = [ 1.0; 3.0; 5.0; 7.0; 7.0; 5.0; 3.0; 1.0 ] |> List.map (fun part -> part / 32.0)

    let wrong =
        expected
        |> List.mapi (fun bin share ->
            let found = float (Map.tryFind bin shares |> Option.defaultValue 0) / float count
            bin, share, found)
        |> List.filter (fun (_, share, found) -> abs (share - found) >= 0.0025)

    same List.empty wrong

/// <summary>
/// The offset of one position is uncorrelated with the next: the lag-one correlation lies within 0.005 of zero.
/// </summary>
/// <remarks>
/// Written before the run. Two offsets of neighbouring positions use disjoint indices of the noise stream. For independent
/// values the correlation of 2^20 pairs has a standard deviation of 1/sqrt(2^20) = 0.00098; 0.005 is five of them.
/// </remarks>
[<Fact>]
let ``neighbouring offsets are uncorrelated`` () =
    let values = offsets.Value
    let mean = Array.average values
    let centred = values |> Array.map (fun value -> value - mean)
    let along = Array.sumBy (fun value -> value * value) centred
    let across = Array.pairwise centred |> Array.sumBy (fun (left, right) -> left * right)
    Assert.True(abs (across / along) < 0.005, $"correlation {across / along}")

/// <summary>
/// A constant three tenths of a step above a code, with the triangular dither, has a mean code within 0.005 of that value; without dither every code is the one rounding gives.
/// </summary>
/// <remarks>
/// Written before the run. With a triangular dither the error of the code, whatever the input, has mean zero and variance
/// 1/12 + 1/6 = 1/4, so the mean code of 2^18 samples has a standard deviation of 0.5 / sqrt(2^18) = 0.00098;
/// 0.005 is five of them. Without dither the code of 0.3 steps is always zero, which is 0.3 from the value.
/// </remarks>
[<Fact>]
let ``dither makes the mean code follow a signal below one step`` () =
    let samples = 1 <<< 18
    let level = 0.3f / 32768.0f
    let wanted = float level * 32768.0
    let source = Array.create samples level
    let target = Array.zeroCreate (2 * samples)
    let dither = Triangular(NoiseKey.ofSeed 0x1234UL 7UL)

    Packing.packDithered Integer16 dither 0UL<sample> (ReadOnlySpan<float32>(source)) (Span<byte>(target)) |> ignore
    let meanDithered = Seq.init samples (fun index -> float (BitConverter.ToInt16(target, 2 * index))) |> Seq.average

    Packing.packDithered Integer16 NoDither 0UL<sample> (ReadOnlySpan<float32>(source)) (Span<byte>(target)) |> ignore
    let meanPlain = Seq.init samples (fun index -> float (BitConverter.ToInt16(target, 2 * index))) |> Seq.average

    Assert.True(abs (meanDithered - wanted) < 0.005, $"dithered mean {meanDithered} against {wanted}")
    same 0.0 meanPlain
