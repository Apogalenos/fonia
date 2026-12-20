module Fonia.Kernels.Tests.ModalBankTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Tests.StringOracle

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The patterns of a block, so that a comparison is bit for bit.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The patterns.</returns>
let private patterns block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// A mode of the tests.
/// </summary>
/// <param name="frequency">The frequency in hertz.</param>
/// <param name="decay">The seconds to fall by sixty decibels.</param>
/// <param name="gain">The gain.</param>
/// <returns>The specification.</returns>
let private mode frequency decay gain =
    { ResonanceFrequency = frequency
      ResonanceDecaySeconds = decay
      ResonanceGain = gain }

/// <summary>
/// A bank that must be accepted.
/// </summary>
/// <param name="modes">The modes.</param>
/// <returns>The bank.</returns>
let private bankOf modes =
    match ModalBank.create rate modes with
    | Ok bank -> bank
    | Error faults -> failwith $"a bank of the test is refused: %A{faults}"

/// <summary>
/// A click: one at the first sample.
/// </summary>
/// <param name="count">The length.</param>
/// <returns>The block.</returns>
let private click count = Array.init count (fun index -> if index = 0 then 1.0f else 0.0f)

/// <summary>
/// Noise from a generator of the tests.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The length.</param>
/// <returns>The block.</returns>
let private noise seed count =
    let generator = Random(int seed)
    Array.init count (fun _ -> float32 (generator.NextDouble() * 2.0 - 1.0))

/// <summary>
/// The modes of a bank of a given size, spread over the spectrum with different decays and gains.
/// </summary>
/// <param name="size">The number of modes.</param>
/// <returns>The modes.</returns>
let private spread size =
    [ for index in 0 .. size - 1 ->
          mode (float32 (150.0 + 410.0 * float index)) (float32 (0.05 + 0.3 * float (index % 5))) (float32 (1.0 - 0.37 * float (index % 3))) ]

/// <summary>
/// The sum of the modes' outputs written out the way the specification says, in the order of the modes, from a loop of the test.
/// </summary>
/// <param name="poles">The real and imaginary parts of each pole, from a bank of one mode made alone.</param>
/// <param name="gains">The gain of each mode.</param>
/// <param name="input">The input.</param>
/// <returns>The block.</returns>
let private naive poles gains input =
    let count = List.length poles
    let real = Array.zeroCreate count
    let imaginary = Array.zeroCreate count

    input
    |> Array.map (fun sample ->
        let outputs =
            [ for index in 0 .. count - 1 ->
                  let poleReal, poleImaginary = List.item index poles
                  let oldReal, oldImaginary = real[index], imaginary[index]
                  let newReal = CutOff.scalar ((poleReal * oldReal - poleImaginary * oldImaginary) + sample)
                  let newImaginary = CutOff.scalar (poleImaginary * oldReal + poleReal * oldImaginary)
                  real[index] <- newReal
                  imaginary[index] <- newImaginary
                  List.item index gains * newReal ]

        List.reduce (fun total each -> total + each) outputs)

/// <summary>
/// The pole a single mode has as the bank holds it in single precision, read from a bank of one mode of gain one struck by a click: after two samples the ringing is the pole itself.
/// </summary>
/// <param name="specification">The mode.</param>
/// <returns>The real and imaginary parts of the pole.</returns>
let private poleOfMode specification =
    let bank = bankOf [ { specification with ResonanceGain = 1.0f } ]
    let block, after = ModalBank.fill bank [| 1.0f; 0.0f |] (ModalBank.silent bank)
    let _, imaginary = ModalBank.parts after
    block[1], imaginary[0]

/// <summary>
/// The bank of a single mode rings the response of a resonance at the frequency and the decay asked: the frequency to within a twentieth of a cent and the time to fall by sixty decibels to within half of a percent, read from the rendered response of five modes far apart, one at a time.
/// </summary>
[<Fact>]
let ``each resonance of a bank is found at the frequency and the decay asked`` () =
    let asked = [ 220.0f, 0.5f; 523.25f, 1.2f; 1111.0f, 0.3f; 2400.0f, 2.0f; 5000.0f, 0.8f ]
    let bank = bankOf [ for hertz, decay in asked -> mode hertz decay 1.0f ]
    let length = 96000
    let block, _ = ModalBank.fill bank (click length) (ModalBank.silent bank)

    for hertz, decay in asked do
        let omega = 2.0 * Math.PI * float hertz / float rate
        let neper = 6.9078 / (float decay * float rate)
        let found = measuredOmega block omega neper
        Assert.True(abs (cents found omega) < 0.05, $"the mode of {hertz} hertz sounds {cents found omega} cent away")
        let fitted = -6.9078 / decayRate block found
        Assert.True(abs (fitted / float decay - 1.0) < 0.005, $"the mode of {hertz} hertz falls by sixty decibels in {fitted} seconds, not {decay}")

/// <summary>
/// The response of one mode is the closed form g times the real part of the nth power of its pole, with the pole as the bank holds it in single precision (the closed form in double), to within five hundred-thousandths over the first four thousand samples; how far the pole itself is from the frequency and the decay asked is the other test's.
/// </summary>
[<Fact>]
let ``the response of one mode is the closed form of a damped cosine`` () =
    for hertz, decay in [ 110.0f, 1.0f; 1000.0f, 0.1f; 7000.0f, 3.0f ] do
        let bank = bankOf [ mode hertz decay 0.8f ]
        let block, _ = ModalBank.fill bank (click 4000) (ModalBank.silent bank)
        let poleReal, poleImaginary = poleOfMode (mode hertz decay 0.8f)
        let pole = System.Numerics.Complex(float poleReal, float poleImaginary)

        for index in 0..3999 do
            let expected = 0.8 * (System.Numerics.Complex.Pow(pole, float index)).Real
            Assert.True(abs (float block[index] - expected) < 0.00005, $"{hertz} hertz, sample {index}: {block[index]} against {expected}")

/// <summary>
/// The outputs are summed from the first mode to the last, left to right, with the first output as the start of the sum: the kernel equals a loop of the test written that way bit for bit, on gains that make any other order give other bits.
/// </summary>
[<Fact>]
let ``the modes are summed in the order of the specification`` () =
    let modes = [ mode 300.0f 0.4f 1.0e7f; mode 410.0f 0.3f -1.0e7f; mode 530.0f 0.6f 1.0f; mode 700.0f 0.2f 3.0f; mode 90.0f 1.0f -2.0f ]
    let bank = bankOf modes
    let input = noise 5 3000
    let block, _ = ModalBank.fill bank input (ModalBank.silent bank)
    let poles = modes |> List.map poleOfMode
    let gains = modes |> List.map _.ResonanceGain
    same (patterns (naive poles gains input)) (patterns block)
    let reversed = naive (List.rev poles) (List.rev gains) input
    Assert.True(patterns reversed <> patterns block, "the order of the sum does not show in these gains")

/// <summary>
/// The vector form equals the scalar form bit for bit at every length around the width, over two calls that carry the state, for banks of every size around the width.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form bit for bit`` () =
    for size in [ 1; 2; 3; 4; 5; 7; 8; 9; 16; 33 ] do
        let bank = bankOf (spread size)

        for length in [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1000 ] do
            let first = noise (size + length) length
            let second = noise (size + length + 1) length
            let scalarBlock, scalarState = ModalBank.fill bank first (ModalBank.silent bank)
            let vectorBlock, vectorState = ModalBank.fillVector bank first (ModalBank.silent bank)
            same (patterns scalarBlock) (patterns vectorBlock)
            same true (ModalBank.equal scalarState vectorState)
            let scalarBlockTwo, scalarStateTwo = ModalBank.fill bank second scalarState
            let vectorBlockTwo, vectorStateTwo = ModalBank.fillVector bank second vectorState
            same (patterns scalarBlockTwo) (patterns vectorBlockTwo)
            same true (ModalBank.equal scalarStateTwo vectorStateTwo)

/// <summary>
/// Any cut of a render into calls gives the same samples and the same state as one call, in both forms.
/// </summary>
[<Fact>]
let ``any cut of a render into calls gives the same samples and the same state`` () =
    let bank = bankOf (spread 6)
    let input = noise 9 600
    let wholeBlock, wholeState = ModalBank.fill bank input (ModalBank.silent bank)

    for cut in 1..130 do
        for form in [ ModalBank.fill; ModalBank.fillVector ] do
            let pieces = input |> Array.chunkBySize cut

            let blocks, final =
                pieces
                |> Array.fold
                    (fun (blocks, state) piece ->
                        let block, next = form bank piece state
                        block :: blocks, next)
                    ([], ModalBank.silent bank)

            same (patterns wholeBlock) (patterns (blocks |> List.rev |> Array.concat))
            same true (ModalBank.equal wholeState final)

/// <summary>
/// With nothing driving it the ringing of a bank never grows: after a burst, the sum of the squares of every mode's two parts is no greater at a sample than at the one before, for decays from a thousandth of a second to twenty and frequencies from 20 hertz to nearly half the rate.
/// </summary>
[<Fact>]
let ``the energy of a ringing bank never grows when nothing drives it`` () =
    for decay in [ 0.001f; 0.05f; 1.0f; 5.0f; 20.0f ] do
        for hertz in [ 20.0f; 440.0f; 3000.0f; 11000.0f; 23900.0f ] do
            let bank = bankOf [ mode hertz decay 1.0f ]

            let burst = noise 3 64

            for form in [ ModalBank.fill; ModalBank.fillVector ] do
                let _, driven = form bank burst (ModalBank.silent bank)

                let rec energies state count =
                    match count with
                    | 0 -> []
                    | _ ->
                        let _, next = form bank [| 0.0f |] state
                        let real, imaginary = ModalBank.parts next
                        let energy = float real[0] * float real[0] + float imaginary[0] * float imaginary[0]
                        energy :: energies next (count - 1)

                let series = energies driven 4000
                let grew = series |> List.pairwise |> List.exists (fun (before, after) -> after > before)
                Assert.False(grew, $"the ringing of {hertz} hertz with a decay of {decay} seconds grew")

/// <summary>
/// A mode that has rung long enough to fall below the cut-off is exactly zero and never subnormal, in both forms and equal in both.
/// </summary>
[<Fact>]
let ``a ringing that falls below the cut-off becomes exactly zero in both forms`` () =
    let bank = bankOf [ mode 3000.0f 0.001f 1.0f; mode 5000.0f 0.002f -1.0f; mode 100.0f 0.001f 1.0f; mode 800.0f 0.003f 0.5f; mode 1.0f 0.001f 1.0f ]
    let input = Array.append (noise 1 50) (Array.zeroCreate 20000)
    let scalarBlock, scalarState = ModalBank.fill bank input (ModalBank.silent bank)
    let vectorBlock, vectorState = ModalBank.fillVector bank input (ModalBank.silent bank)
    same (patterns scalarBlock) (patterns vectorBlock)
    same true (ModalBank.equal scalarState vectorState)
    let real, imaginary = ModalBank.parts scalarState
    same true (Array.append real imaginary |> Array.forall (fun value -> value = 0.0f))
    same true (scalarBlock |> Array.forall (fun value -> not (Single.IsSubnormal value)))

/// <summary>
/// Settings a bank refuses, each with its fault, and the edges it accepts.
/// </summary>
[<Fact>]
let ``a bank refuses modes outside its ranges and accepts the edges`` () =
    let refused modes = ModalBank.create rate modes

    same (Error [ NoModes ]) (refused [] |> Result.map ignore)
    same (Error [ ModeFrequencyOutsideRange(0, 0.0f, 24000.0f) ]) (refused [ mode 0.0f 1.0f 1.0f ] |> Result.map ignore)
    same (Error [ ModeFrequencyOutsideRange(0, 24000.0f, 24000.0f) ]) (refused [ mode 24000.0f 1.0f 1.0f ] |> Result.map ignore)
    same (Error [ ModeDecayOutsideRange(1, 0.0005f) ]) (refused [ mode 100.0f 1.0f 1.0f; mode 100.0f 0.0005f 1.0f ] |> Result.map ignore)
    same (Error [ ModeDecayOutsideRange(0, 20.5f) ]) (refused [ mode 100.0f 20.5f 1.0f ] |> Result.map ignore)
    same (Error [ ModeGainNotFinite 0 ]) (refused [ mode 100.0f 1.0f Single.NaN ] |> Result.map ignore)
    same (Error [ ModeGainNotFinite 0 ]) (refused [ mode 100.0f 1.0f Single.PositiveInfinity ] |> Result.map ignore)
    same true (match refused [ mode Single.NaN Single.NaN 1.0f ] with Error [ ModeFrequencyOutsideRange _; ModeDecayOutsideRange _ ] -> true | _ -> false)
    same (Error [ TooManyModes(4097, 4096) ]) (refused (List.replicate 4097 (mode 100.0f 1.0f 1.0f)) |> Result.map ignore)
    same true (refused [ mode 0.5f 0.001f 0.0f; mode 23999.0f 20.0f -3.0f ] |> Result.isOk)
    same true (refused (List.replicate 4096 (mode 100.0f 1.0f 1.0f)) |> Result.isOk)
