module Fonia.Tests.StringOracle

open System
open System.Numerics
open Fonia.Kernels

let rate = 48000.0f

/// <summary>
/// The delay line's whole and fractional parts for a pitch, as the specification states them, in float64.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="hertz">The pitch.</param>
/// <returns>The whole samples before the first tap and the fraction of the read.</returns>
let split read hertz =
    let reach = float rate / hertz - 1.0

    match read with
    | ReadCubic ->
        let first = int (floor reach) - 1
        first, reach - float first
    | ReadLinear ->
        let whole = int (floor reach)
        whole, reach - float whole

/// <summary>
/// The response of the interpolating read at an angular frequency, in float64.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="delay">The fraction.</param>
/// <param name="omega">The angular frequency in radians a sample.</param>
/// <returns>The response.</returns>
let response read delay omega =
    let tap amount back = Complex(amount, 0.0) * Complex.Exp(Complex(0.0, -omega * float back))

    match read with
    | ReadCubic ->
        let h0 = (delay - 1.0) * (delay - 2.0) * (delay - 3.0) / -6.0
        let h1 = delay * (delay - 2.0) * (delay - 3.0) / 2.0
        let h2 = delay * (delay - 1.0) * (delay - 3.0) / -2.0
        let h3 = delay * (delay - 1.0) * (delay - 2.0) / 6.0
        tap h0 0 + tap h1 1 + tap h2 2 + tap h3 3
    | ReadLinear -> tap (1.0 - delay) 0 + tap delay 1

/// <summary>
/// The angular frequency at which the loop's phase is one whole turn, found by bisection in float64.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="hertz">The pitch asked.</param>
/// <returns>The angular frequency of the resonance, the whole samples of the read, and the read's fraction.</returns>
let resonance read hertz =
    let whole, delay = split read hertz
    let asked = 2.0 * Math.PI * hertz / float rate

    let excess omega =
        let value = response read delay omega
        omega * float (whole + 1) - Math.Atan2(value.Imaginary, value.Real) - 2.0 * Math.PI

    let rec narrow low high count =
        match count with
        | 0 -> (low + high) / 2.0
        | _ ->
            let middle = (low + high) / 2.0

            match excess middle < 0.0 with
            | true -> narrow middle high (count - 1)
            | false -> narrow low middle (count - 1)

    narrow (asked * 0.98) (asked * 1.02) 200, whole, delay

/// <summary>
/// The pole of the loop, found by the secant method in complex float64 from the characteristic equation of the loop with its loss and its decay.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The side tap of the loss filter.</param>
/// <param name="decay">The decay.</param>
/// <param name="hertz">The pitch asked.</param>
/// <returns>The angular frequency of the sounding mode and its decay in nepers a sample.</returns>
let pole read loss decay hertz =
    let whole, delay = split read hertz
    let unit, _, _ = resonance read hertz

    let equation z =
        let power count = Complex.Exp(Complex(float count, 0.0) * Complex.Log z)
        let tap amount back = Complex(amount, 0.0) / power back

        let interpolation =
            match read with
            | ReadCubic ->
                let h0 = (delay - 1.0) * (delay - 2.0) * (delay - 3.0) / -6.0
                let h1 = delay * (delay - 2.0) * (delay - 3.0) / 2.0
                let h2 = delay * (delay - 1.0) * (delay - 3.0) / -2.0
                let h3 = delay * (delay - 1.0) * (delay - 2.0) / 6.0
                tap h0 0 + tap h1 1 + tap h2 2 + tap h3 3
            | ReadLinear -> tap (1.0 - delay) 0 + tap delay 1

        let filter = tap loss 0 + tap (1.0 - 2.0 * loss) 1 + tap loss 2
        Complex(decay, 0.0) * filter * interpolation / power whole - Complex.One

    let rec secant before now count =
        match count with
        | 0 -> now
        | _ ->
            let valueBefore = equation before
            let valueNow = equation now

            match valueNow = valueBefore with
            | true -> now
            | false -> secant now (now - valueNow * (now - before) / (valueNow - valueBefore)) (count - 1)

    let start = Complex.Exp(Complex(0.0, unit))
    let found = secant start (start * Complex(0.9995, 0.0)) 60
    found.Phase, -Math.Log found.Magnitude

/// <summary>
/// The distance in cents between two angular frequencies.
/// </summary>
/// <param name="measured">The one measured.</param>
/// <param name="asked">The one asked.</param>
/// <returns>The cents.</returns>
let cents measured asked = 1200.0 * Math.Log2(measured / asked)

/// <summary>
/// The amplitude, complex, of a signal at an angular frequency in a Hann window.
/// </summary>
/// <param name="signal">The signal.</param>
/// <param name="omega">The angular frequency.</param>
/// <param name="start">The first sample of the window.</param>
/// <param name="length">The length of the window.</param>
/// <returns>The complex amplitude.</returns>
let demodulated signal omega start length =
    Seq.init length (fun index ->
        let window = 0.5 - 0.5 * Math.Cos(2.0 * Math.PI * float index / float length)
        let sample = float (Array.item (start + index) signal + 0.0f)
        Complex(sample * window, 0.0) * Complex.Exp(Complex(0.0, -omega * float (start + index))))
    |> Seq.fold (fun total each -> total + each) Complex.Zero

/// <summary>
/// The angular frequency of the strongest partial near a guess, from the phase turned between two windows that each hold the partial well above what the rest of the signal leaks into them.
/// </summary>
/// <param name="signal">The signal.</param>
/// <param name="guess">The guess, near enough that the phase turns less than half a turn in a window.</param>
/// <param name="neper">How fast the partial decays, in nepers a sample, which sets the length of the windows: about a neper and a half of fall in each, and at most 8192 samples.</param>
/// <returns>The angular frequency.</returns>
let measuredOmega signal guess neper =
    let length = max 512 (min 8192 (int (1.5 / neper)))
    let first = demodulated signal guess (length / 2) length
    let second = demodulated signal guess (length / 2 + length) length
    guess + (second * Complex.Conjugate first).Phase / float length

/// <summary>
/// The slope of the natural logarithm of the amplitude against the time, by least squares, over the windows above a floor.
/// </summary>
/// <param name="signal">The signal.</param>
/// <param name="omega">The angular frequency of the partial.</param>
/// <returns>The slope in nepers a second.</returns>
let decayRate signal omega =
    let length = 4096

    let points =
        [ for start in 0..2048 .. Array.length signal - length - 1 ->
              float (start + length / 2) / float rate, (demodulated signal omega start length).Magnitude ]

    let floor = (points |> List.map snd |> List.max) * 1.0e-4
    let kept = points |> List.filter (fun (_, amplitude) -> amplitude > floor) |> List.map (fun (time, amplitude) -> time, Math.Log amplitude)
    let count = float (List.length kept)
    let meanTime = (kept |> List.sumBy fst) / count
    let meanLog = (kept |> List.sumBy snd) / count

    (kept |> List.sumBy (fun (time, value) -> (time - meanTime) * (value - meanLog)))
    / (kept |> List.sumBy (fun (time, _) -> (time - meanTime) * (time - meanTime)))
