module Fonia.Kernels.Tests.ArcSineTests

open System
open Xunit
open Fonia.Kernels

/// <summary>
/// The bound of the kernel: twice the generated polynomial's real bound for the reflected branch, and rounding.
/// </summary>
/// <returns>The bound in radians.</returns>
let private bound () = 2.0 * ArcSineCoefficients.arcSineRealBound + 1e-14

/// <summary>
/// Points of the interval whose arcsine was worked in 50-digit arithmetic by the oracle's Python (mpmath), rounded to double.
/// </summary>
/// <returns>Pairs of the argument and the reference.</returns>
/// <remarks>The arguments are the doubles nearest to 0, 1/4, 1/2, sin(pi/6), sin(pi/3), sqrt(1/2), 0.9, 0.99 and 1.</remarks>
let private references () =
    [ 0.0, 0.0
      0.25, 0.25268025514207865
      0.5, 0.5235987755982989
      0.49999999999999994, 0.5235987755982988
      0.8660254037844386, 1.0471975511965976
      0.7071067811865476, 0.7853981633974484
      0.9, 1.1197695149986342
      0.99, 1.4292568534704693
      1.0, 1.5707963267948966 ]

/// <summary>
/// The kernel at stored points is within its bound of the reference, on both sides of zero.
/// </summary>
[<Fact>]
let ``the arcsine at the points worked by hand is within the analysed bound`` () =
    for share, reference in references () do
        for signed, expected in [ share, reference; -share, -reference ] do
            let actual = ArcSine.ofShare signed

            if not (abs (actual - expected) <= bound ()) then
                Assert.Fail $"asin {signed}: {actual} against {expected}"

/// <summary>
/// The ends are exact: zero is zero and one is half a turn's quarter in double, as the constant states it.
/// </summary>
[<Fact>]
let ``the arcsine of zero and of plus and minus one is exact`` () =
    Assert.Equal(0.0, ArcSine.ofShare 0.0)
    Assert.Equal(0x3FF921FB54442D18LF, ArcSine.ofShare 1.0)
    Assert.Equal(-0x3FF921FB54442D18LF, ArcSine.ofShare -1.0)

/// <summary>
/// The function is odd bit for bit, and a number outside the range or not a number gives not a number.
/// </summary>
[<Fact>]
let ``the arcsine is odd and refuses what is outside its range`` () =
    for index in 1..2000 do
        let share = float index / 2000.0
        Assert.Equal(BitConverter.DoubleToInt64Bits(ArcSine.ofShare share), BitConverter.DoubleToInt64Bits(-(ArcSine.ofShare -share)))

    Assert.True(Double.IsNaN(ArcSine.ofShare 1.0000001))
    Assert.True(Double.IsNaN(ArcSine.ofShare -1.0000001))
    Assert.True(Double.IsNaN(ArcSine.ofShare nan))

/// <summary>
/// Over a dense grid the kernel is within its bound of the platform's arcsine (the test may use it), and it is monotone.
/// </summary>
[<Fact>]
let ``the arcsine over a dense grid is within the bound and never decreases`` () =
    let values = [| for index in 0..200000 -> float index / 200000.0 |] |> Array.map ArcSine.ofShare

    values
    |> Array.iteri (fun index actual ->
        let expected = Math.Asin(float index / 200000.0)

        if not (abs (actual - expected) <= bound ()) then
            Assert.Fail $"asin at index {index}: {actual} against {expected}")

    values |> Array.pairwise |> Array.iteri (fun index (before, after) -> if after < before - 2e-15 then Assert.Fail $"decreases at {index}")

/// <summary>
/// The kernel over the stored shares gives the doubles whose hash an independent evaluation in Python floats stored.
/// </summary>
[<Fact>]
let ``the arcsine reproduces the hash of the independent evaluation bit for bit`` () =
    let directory = IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")
    let shares = IO.File.ReadAllBytes(IO.Path.Combine(directory, "arcsine.input")) |> Array.chunkBySize 8 |> Array.map (fun bytes -> BitConverter.ToDouble(bytes, 0))
    let bytes = shares |> Array.collect (fun share -> BitConverter.GetBytes(ArcSine.ofShare share))
    let digest = Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant()
    Assert.Equal(IO.File.ReadAllText(IO.Path.Combine(directory, "arcsine.sha256")).Trim(), digest)
