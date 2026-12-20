module Fonia.Surface.Tests.StrengthTests

open System
open System.Numerics
open Xunit
open Fonia
open Fonia.Music
open Fonia.Tests
open Fonia.Surface.Tests.Support

let private rate = 48000

/// <summary>
/// The magnitude of the cookbook's high shelf with a slope of one at a frequency, written here from the cookbook's formulas and not read from the engine.
/// </summary>
/// <param name="corner">The corner in hertz.</param>
/// <param name="decibels">The gain above the corner in decibels.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The magnitude as a plain ratio of output to input amplitude.</returns>
let private shelfMagnitude corner decibels frequency =
    let amplitude = Math.Pow(10.0, decibels / 40.0)
    let omega = 2.0 * Math.PI * corner / float rate
    let root = 2.0 * Math.Sqrt amplitude * (Math.Sin omega / 2.0 * Math.Sqrt 2.0)
    let cosine = Math.Cos omega
    let plus = amplitude + 1.0
    let minus = amplitude - 1.0
    let b0 = amplitude * (plus + minus * cosine + root)
    let b1 = -2.0 * amplitude * (minus + plus * cosine)
    let b2 = amplitude * (plus + minus * cosine - root)
    let a0 = plus - minus * cosine + root
    let a1 = 2.0 * (minus - plus * cosine)
    let a2 = plus - minus * cosine - root
    let z = Complex.Exp(Complex(0.0, -2.0 * Math.PI * frequency / float rate))
    let z2 = z * z
    Complex.Abs(b0 + b1 * z + b2 * z2) / Complex.Abs(a0 + a1 * z + a2 * z2)

/// <summary>
/// The root of the mean of the squares of a stretch of samples.
/// </summary>
/// <param name="start">The first sample.</param>
/// <param name="count">The samples.</param>
/// <param name="samples">The samples.</param>
/// <returns>The root mean square.</returns>
let private rms start count samples =
    Array.sub samples start count
    |> Array.sumBy (fun sample -> float sample * float sample)
    |> fun total -> Math.Sqrt(total / float count)

/// <summary>
/// The difference in decibels between two amplitudes.
/// </summary>
/// <param name="reference">The amplitude compared with.</param>
/// <param name="amplitude">The amplitude.</param>
/// <returns>Twenty times the logarithm of the ratio.</returns>
let private decibels reference amplitude = 20.0 * Math.Log10(amplitude / reference)

/// <summary>
/// The gain in decibels that a strength gives a sine, measured over whole cycles after the filter has settled.
/// </summary>
/// <param name="strength">The strength, a function from sound to sound.</param>
/// <param name="frequency">The frequency of the sine in hertz, one that divides the rate into a whole number of samples.</param>
/// <returns>The root mean square of the sound with the strength over that of the sound without, in decibels.</returns>
let private sineGain strength frequency =
    let sound = Synth.sineAt (frequency * 1.0<Hz>)
    let plain = RenderSound.samples rate 1.0 sound
    let shaped = RenderSound.samples rate 1.0 (strength sound)
    decibels (rms 12000 24000 plain) (rms 12000 24000 shaped)

/// <summary>
/// The closed-form gain in decibels of a level and a shelf at a frequency.
/// </summary>
/// <param name="levelDecibels">The level in decibels.</param>
/// <param name="shelfDecibels">The gain of the shelf above 3000 hertz in decibels.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The sum of the level and the shelf's magnitude in decibels.</returns>
let private expectedGain levelDecibels shelfDecibels frequency =
    levelDecibels + 20.0 * Math.Log10(shelfMagnitude 3000.0 shelfDecibels frequency)

let private sounds =
    [ Synth.sawNote A4
      Synth.sineAt 220.0<Hz> |> Synth.level 0.3 |> Reverb.hall Reverb.small
      Synth.triangleNote C5 |> Synth.envelope Envelope.pluck |> Delay.echo Delay.slapback
      Synth.sawAt 110.0<Hz> |> Filter.lowPassAt 900.0<Hz> (Q 0.7) ]

/// <summary>
/// Checks that the normal strength is the identity: the same sound, the same stages, the same patch.
/// </summary>
[<Fact>]
let ``normal changes nothing and gives back the very same sound`` () =
    for sound in sounds do
        same sound (Strength.normal sound)
        same (Sound.stages sound) (Sound.stages (Strength.normal sound))
        same (Sound.origin sound) (Sound.origin (Strength.normal sound))
        let expected = Sound.toPatch sound |> Result.defaultWith (fun faults -> failwith $"%A{faults}")
        sameCompiled expected (Sound.toPatch (Strength.normal sound))

/// <summary>
/// Checks that the soft and the strong strengths add exactly the stated stages: a shelf above 3000 hertz and a level.
/// </summary>
[<Fact>]
let ``soft and strong add a shelf at 3000 hertz and a level of the stated decibels`` () =
    for sound in sounds do
        same
            (Sound.stages sound @ [ Stage.Shelved(3000.0<Hz>, -4.0<dB>); Stage.Levelled 0.501187233627272 ])
            (Sound.stages (Strength.soft sound))

        same
            (Sound.stages sound @ [ Stage.Shelved(3000.0<Hz>, 3.0<dB>); Stage.Levelled 1.584893192461113 ])
            (Sound.stages (Strength.strong sound))

        same (Sound.origin sound) (Sound.origin (Strength.soft sound))
        same (Sound.origin sound) (Sound.origin (Strength.strong sound))

/// <summary>
/// Checks that the stated factors are the stated decibels.
/// </summary>
[<Fact>]
let ``the level factors are minus six and plus four decibels to nine decimals`` () =
    Assert.InRange(Math.Abs(20.0 * Math.Log10 0.501187233627272 - -6.0), 0.0, 1e-9)
    Assert.InRange(Math.Abs(20.0 * Math.Log10 1.584893192461113 - 4.0), 0.0, 1e-9)

/// <summary>
/// Checks soft against the closed form on a sine well below the corner, at the corner and well above it.
/// </summary>
[<Fact>]
let ``soft gives a sine the level and the shelf of the closed form`` () =
    for frequency in [ 240.0; 3000.0; 12000.0 ] do
        let expected = expectedGain -6.0 -4.0 frequency
        let found = sineGain Strength.soft frequency
        Assert.InRange(found - expected, -0.02, 0.02)

/// <summary>
/// Checks strong against the closed form on a sine well below the corner, at the corner and well above it.
/// </summary>
[<Fact>]
let ``strong gives a sine the level and the shelf of the closed form`` () =
    for frequency in [ 240.0; 3000.0; 12000.0 ] do
        let expected = expectedGain 4.0 3.0 frequency
        let found = sineGain Strength.strong frequency
        Assert.InRange(found - expected, -0.02, 0.02)

/// <summary>
/// Checks the meaning of the numbers: below the corner the change is the level alone to a tenth of a decibel, and above it the high end moves further than the low end in the right direction.
/// </summary>
[<Fact>]
let ``soft is darker and strong is brighter than the level alone`` () =
    let lowSoft = sineGain Strength.soft 240.0
    let highSoft = sineGain Strength.soft 12000.0
    let lowStrong = sineGain Strength.strong 240.0
    let highStrong = sineGain Strength.strong 12000.0
    Assert.InRange(lowSoft, -6.1, -5.9)
    Assert.InRange(lowStrong, 3.9, 4.1)
    Assert.InRange(highSoft - lowSoft, -4.1, -3.4)
    Assert.InRange(highStrong - lowStrong, 2.5, 3.1)

/// <summary>
/// Checks soft and strong on white noise: the root mean square gain is the closed form, the integral of the squared magnitude over the band.
/// </summary>
[<Fact>]
let ``soft and strong on white noise give the power of the closed form`` () =
    let noise = Fonia.Synth.Synth.noise 7UL |> Sound.ofPatch
    let plain = RenderSound.samples rate 4.0 noise
    let steps = 20000

    let meanSquare shelf level =
        Seq.init steps (fun step ->
            let frequency = (float step + 0.5) / float steps * float rate / 2.0
            shelfMagnitude 3000.0 shelf frequency ** 2.0)
        |> Seq.average
        |> fun average -> average * level * level

    for strength, shelf, level in
        [ Strength.soft, -4.0, 0.501187233627272
          Strength.strong, 3.0, 1.584893192461113 ] do
        let shaped = RenderSound.samples rate 4.0 (strength noise)
        let found = decibels (rms 4800 187200 plain) (rms 4800 187200 shaped)
        let expected = 10.0 * Math.Log10(meanSquare shelf level)
        Assert.InRange(found - expected, -0.1, 0.1)

/// <summary>
/// Checks that the strengths commute with an echo and a hall, which are linear and unchanging in time as the shelf and the level are: either order gives the same samples to the rounding of single precision.
/// </summary>
[<Fact>]
let ``a strength and an effect give the same samples in either order`` () =
    let noise = Fonia.Synth.Synth.noise 11UL |> Sound.ofPatch

    let hall = Reverb.hall { Reverb.small with Wet = 0.4 }
    let echo = Delay.echo { Delay.slapback with Wet = 0.6 }

    for strength in [ Strength.soft; Strength.strong ] do
        for effect in [ hall; echo ] do
            let before = noise |> strength |> effect |> RenderSound.samples rate 1.0
            let after = noise |> effect |> strength |> RenderSound.samples rate 1.0
            let largest = before |> Array.map (fun sample -> abs (float sample)) |> Array.max
            let difference = Array.map2 (fun left right -> abs (float left - float right)) before after |> Array.max
            Assert.InRange(difference / largest, 0.0, 1e-5)

/// <summary>
/// Checks that strengths stack: soft twice is the level of both and a shelf of both, and a strength after a strength is still a sound that compiles.
/// </summary>
[<Fact>]
let ``a strength after a strength stacks and compiles`` () =
    let twice = Synth.sineAt 240.0<Hz> |> Strength.soft |> Strength.soft
    Assert.True(Result.isOk (Sound.toPatch twice))
    let once = Synth.sineAt 240.0<Hz>
    let plain = RenderSound.samples rate 1.0 once
    let shaped = RenderSound.samples rate 1.0 twice
    Assert.InRange(decibels (rms 12000 24000 plain) (rms 12000 24000 shaped), -12.1, -11.9)

/// <summary>
/// Checks that a strength leaves the release of a sound as it was.
/// </summary>
[<Fact>]
let ``a strength leaves the release of a sound unchanged`` () =
    let sound = Synth.sawNote A4 |> Synth.envelope Envelope.pad
    same (Sound.release sound) (Sound.release (Strength.soft sound))
    same (Sound.release sound) (Sound.release (Strength.strong sound))
    same None (Sound.release (Strength.soft (Synth.sawNote A4)))

/// <summary>
/// Checks the examples of the strength functions.
/// </summary>
[<Fact>]
let ``the examples of the strength functions compile to patches`` () =
    for sound in [ Synth.sawNote A4 |> Strength.normal; Synth.sawNote A4 |> Strength.soft; Synth.sawNote A4 |> Strength.strong ] do
        Assert.True(Result.isOk (Sound.toPatch sound))
