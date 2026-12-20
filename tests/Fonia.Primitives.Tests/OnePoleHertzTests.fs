module Fonia.Primitives.Tests.OnePoleHertzTests

open System
open Xunit
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A sample rate that must be valid.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error fault -> failwith $"a rate of the test is refused: %A{fault}"

/// <summary>
/// The float32 of a bit pattern.
/// </summary>
/// <param name="bits">The bit pattern.</param>
/// <returns>The number.</returns>
let private single bits = BitConverter.UInt32BitsToSingle bits

/// <summary>
/// The pole of the coefficient the rule made, or the refusal.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="hertz">The cut-off in hertz.</param>
/// <returns>The bit pattern of the pole and of the gain, or the error.</returns>
let private madeBits rate hertz =
    OnePole.ofHertz (rateOf rate) hertz
    |> Result.map (fun (OnePole.PoleAndGain(pole, gain)) -> BitConverter.SingleToUInt32Bits pole, BitConverter.SingleToUInt32Bits gain)

/// <summary>
/// The stored cases of rule R9, each by hand: the bits of the cut-off, the rate, the bits of the pole as the independent Python
/// evaluation of the rule gives them (the kernel's polynomial from the stored coefficients, numpy float32), and the true pole
/// exp(-2 pi h / R) of the same float32 hertz to 50 digits (mpmath), written to 25.
/// </summary>
/// <returns>The cases.</returns>
let private storedCases () =
    [ (0x460FB6B3u, 44100, 0x3E8A1610u, 0.2696995808379625691901647)
      (0x447A0000u, 44100, 0x3F5E0160u, 0.8672084907890447705708249)
      (0x42C80000u, 44100, 0x3F7C60E4u, 0.9858534308027079608998106)
      (0x3F800000u, 44100, 0x3F7FF6AAu, 0.9998575342918972867476599)
      (0x399D4952u, 44100, 0x3F7FFFFFu, 0.9999999572572416916018244)
      (0x43DC0000u, 44100, 0x3F7071B7u, 0.9392351762287490529505024)
      (0x459C4000u, 44100, 0x3EFB1FA6u, 0.490475825542193466155817)
      (0x469B0A00u, 44100, 0x3D72567Eu, 0.05916451129407757888523274)
      (0x46A8D200u, 44100, 0x3D3C7B88u, 0.04601624463852781880421191)
      (0x460FB6B3u, 48000, 0x3E999999u, 0.2999999963413534904673095)
      (0x447A0000u, 48000, 0x3F60971Cu, 0.8773057690983456695838146)
      (0x42C80000u, 48000, 0x3F7CABBAu, 0.9869953316576751908187247)
      (0x3F800000u, 48000, 0x3F7FF76Cu, 0.9998691088730915472001936)
      (0x399D4952u, 48000, 0x3F7FFFFFu, 0.9999999607300907359699404)
      (0x43DC0000u, 48000, 0x3F71AC0Au, 0.9440313861814108412467182)
      (0x459C4000u, 48000, 0x3F050B3Bu, 0.5197026439648155696337643)
      (0x469B0A00u, 48000, 0x3D98763Eu, 0.07444427459936159036289337)
      (0x46B7C000u, 48000, 0x3D3C7B88u, 0.04601624463852781880421191)
      (0x460FB6B3u, 88200, 0x3F04F28Eu, 0.5193260833406719705180948)
      (0x447A0000u, 88200, 0x3F6E65C4u, 0.9312402970173943082547481)
      (0x42C80000u, 88200, 0x3F7E2ECBu, 0.9929015212007220814094821)
      (0x3F800000u, 88200, 0x3F7FFB55u, 0.999928764608708157122848)
      (0x43DC0000u, 88200, 0x3F7819A8u, 0.9691414634761785141596797)
      (0x459C4000u, 88200, 0x3F334978u, 0.7003397929164053049523268)
      (0x469B0A00u, 88200, 0x3E791345u, 0.2432375614375328728398936)
      (0x4728D200u, 88200, 0x3D3C7B88u, 0.04601624463852781880421191)
      (0x460FB6B3u, 96000, 0x3F0C378Cu, 0.5477225541652940645931365)
      (0x447A0000u, 96000, 0x3F6FC808u, 0.9366460212365959063460523)
      (0x42C80000u, 96000, 0x3F7E5478u, 0.993476387065981146371409)
      (0x3F800000u, 96000, 0x3F7FFBB6u, 0.99993455229484471855377)
      (0x43DC0000u, 96000, 0x3F78BB9Du, 0.9716127758430365767555946)
      (0x459C4000u, 96000, 0x3F388D2Bu, 0.7209040462952164410148224)
      (0x469B0A00u, 96000, 0x3E8BB250u, 0.2728447811473798198492434)
      (0x4737C000u, 96000, 0x3D3C7B88u, 0.04601624463852781880421191)
      (0x460FB6B3u, 192000, 0x3F3D7611u, 0.7400828022358674323967759)
      (0x447A0000u, 192000, 0x3F77C20Du, 0.9678047433426826857515312)
      (0x42C80000u, 192000, 0x3F7F29E2u, 0.9967328564194024533066614)
      (0x3F800000u, 192000, 0x3F7FFDDBu, 0.9999672756119795736211723)
      (0x43DC0000u, 192000, 0x3F7C571Cu, 0.9857042030158117250897755)
      (0x459C4000u, 192000, 0x3F595C0Au, 0.8490606846952792696566604)
      (0x469B0A00u, 192000, 0x3F05B86Fu, 0.5223454614978288675139936)
      (0x47B7C000u, 192000, 0x3D3C7B88u, 0.04601624463852781880421191) ]

/// <summary>
/// The edges of the range at each rate, from a bisection of the independent evaluation over the float32 bit patterns: the rate, the
/// bits of the least cut-off whose pole is below one, and the bits of half the rate.
/// </summary>
/// <returns>The edges.</returns>
let private edges () =
    [ (44100, 0x395B55DEu, 0x46AC4400u)
      (48000, 0x396EBB80u, 0x46BB8000u)
      (88200, 0x39DB55DEu, 0x472C4400u)
      (96000, 0x39EEBB80u, 0x473B8000u)
      (192000, 0x3A6EBB80u, 0x47BB8000u) ]

/// <summary>
/// The error the rule is analysed to have against the true pole (phase-conversions.md, R9): 1.06 units in the last place of the
/// kernel plus the narrowing of the exponent carried through two to a power.
/// </summary>
/// <param name="hertz">The float32 cut-off widened.</param>
/// <param name="rate">The rate in hertz.</param>
/// <param name="truePole">exp(-2 pi h / R) of the same numbers.</param>
/// <returns>The bound on the distance of the pole from the true pole.</returns>
let private boundOf hertz rate truePole =
    let exponent = 2.0 * Math.PI * hertz / float rate * 1.4426950408889634
    let narrowed = float32 (truePole * 1.0)
    let unit = float (MathF.BitIncrement narrowed - narrowed)
    1.06 * unit + Math.Log 2.0 * exponent * Math.Pow(2.0, -24.0) * (1.0 + Math.Pow(2.0, -19.0)) * truePole

/// <summary>
/// Every stored case gives the pole and the gain bits of the independent evaluation.
/// </summary>
[<Fact>]
let ``the pole of a cut-off in hertz has the bits of the independent evaluation of rule R9`` () =
    same 42 (List.length (storedCases ()))

    for (hertzBits, rate, poleBits, _) in storedCases () do
        let expectedGain = BitConverter.SingleToUInt32Bits(1.0f - single poleBits)
        same (Ok(poleBits, expectedGain)) (madeBits rate (single hertzBits))

/// <summary>
/// Every stored case is within the analysed bound of the true pole to 50 digits.
/// </summary>
[<Fact>]
let ``the pole is within the kernel's stated error and the narrowing of the exponent of the true pole`` () =
    for (hertzBits, rate, _, truePole) in storedCases () do
        let made =
            match madeBits rate (single hertzBits) with
            | Ok(poleBits, _) -> single poleBits
            | Error fault -> failwith $"a stored case is refused: %A{fault}"

        let distance = abs (float made - truePole)
        let bound = boundOf (float (single hertzBits)) rate truePole
        Assert.True(distance <= bound, $"{hertzBits:X} at {rate}: distance {distance} bound {bound}")

/// <summary>
/// A grid of cut-offs evenly in the logarithm at each rate stays within the bound of the platform's exponential, and is refused exactly outside its range.
/// </summary>
[<Fact>]
let ``a grid of cut-offs at five rates is within the bound of the true pole and inside zero to the Nyquist limit`` () =
    let verdicts =
        [ for rate in [ 44100; 48000; 88200; 96000; 192000 ] do
              for step in 0..3999 do
                  let hertz = float32 (Math.Exp(Math.Log 1e-4 + (Math.Log(float rate) - Math.Log 1e-4) * float step / 4000.0))
                  let wide = float hertz

                  match madeBits rate hertz with
                  | Ok(poleBits, _) ->
                      let truePole = Math.Exp(-2.0 * Math.PI * wide / float rate)
                      let pole = single poleBits
                      Assert.True(wide > 0.0 && wide < float rate / 2.0, $"{wide} at {rate} accepted")
                      Assert.True(pole < 1.0f && pole > 0.0431f, $"pole {pole} at {wide} and {rate}")
                      Assert.True(abs (float pole - truePole) <= boundOf wide rate truePole, $"{wide} at {rate}")
                      yield true
                  | Error(HertzHasNoPole(refused, _)) ->
                      same hertz refused
                      Assert.True(wide >= float rate / 2.0 || wide < float rate * 5.0e-9, $"{wide} at {rate} refused")
                      yield false
                  | Error other -> Assert.Fail $"another refusal: %A{other}" ]

    Assert.True((verdicts |> List.filter id |> List.length) > 18000, "too few accepted")

/// <summary>
/// The edges: the least cut-off whose pole is below one, the number below it, half the rate and the number below that.
/// </summary>
[<Fact>]
let ``the least cut-off with a pole below one and the largest below half the rate are accepted and their neighbours are refused with the hertz and the rate`` () =
    for (rate, least, half) in edges () do
        Assert.True((madeBits rate (single least)).IsOk, $"least at {rate}")
        Assert.True((madeBits rate (single (half - 1u))).IsOk, $"below half at {rate}")

        for refused in [ single (least - 1u); single half; single (half + 1u) ] do
            same (Error(HertzHasNoPole(refused, rateOf rate))) (OnePole.ofHertz (rateOf rate) refused |> Result.map ignore)

/// <summary>
/// Zero of either sign, negative numbers, the infinities, a not-a-number and huge numbers have no pole, and the rate is in the error.
/// </summary>
[<Fact>]
let ``zero, a negative number, an infinity, a not-a-number and a huge cut-off are refused at every rate`` () =
    for rate in [ 1; 2; 44100; 48000; 192000 ] do
        for hertz in [ 0.0f; -0.0f; -1.0f; -1e-30f; Single.Epsilon; Single.NegativeInfinity; Single.PositiveInfinity; Single.MaxValue; 1e30f ] do
            same (Error(HertzHasNoPole(hertz, rateOf rate))) (OnePole.ofHertz (rateOf rate) hertz |> Result.map ignore)

        match OnePole.ofHertz (rateOf rate) Single.NaN with
        | Error(HertzHasNoPole(refused, shown)) ->
            same true (Single.IsNaN refused)
            same (rateOf rate) shown
        | other -> Assert.Fail $"not a number was not refused: %A{other |> Result.map ignore}"

/// <summary>
/// The same hertz is another pole at another rate, and a rate of 2 hertz refuses everything but the open interval from 0 to 1.
/// </summary>
[<Fact>]
let ``the same cut-off is a different pole at a different rate and a tiny rate accepts only below half of it`` () =
    let hertz = single 0x460FB6B3u
    let at44100 = madeBits 44100 hertz
    let at48000 = madeBits 48000 hertz
    let at96000 = madeBits 96000 hertz
    Assert.NotEqual(at44100, at48000)
    Assert.NotEqual(at48000, at96000)
    same true ((madeBits 2 0.5f).IsOk)
    same false ((madeBits 2 1.0f).IsOk)
