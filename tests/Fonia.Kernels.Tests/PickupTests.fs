module Fonia.Kernels.Tests.PickupTests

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
/// A pick-up that must be accepted.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="position">The place along the string.</param>
/// <param name="response">The response.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <returns>The setting, and a pick-up that has heard nothing.</returns>
let private made read position response lowest =
    match Pickup.setting rate read position response lowest with
    | Error faults -> failwith $"a setting of the test is refused: %A{faults}"
    | Ok(setting, capacity) ->
        match Pickup.create capacity with
        | Ok fresh -> setting, fresh, capacity
        | Error fault -> failwith $"a pick-up of the test is refused: %A{fault}"

/// <summary>
/// A call that must be accepted.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="signal">The signal.</param>
/// <param name="pitches">The pitches.</param>
/// <param name="state">The pick-up before.</param>
/// <returns>The block and the pick-up after.</returns>
let private filled setting signal pitches state =
    match Pickup.fill setting signal pitches state with
    | Ok result -> result
    | Error fault -> failwith $"a call of the test is refused: %A{fault}"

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
/// The loop of the specification written out in the most direct way, one sample at a time, from the text of the remarks of `Pickup.fill`.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="capacity">The samples of the line.</param>
/// <param name="signal">The signal.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block.</returns>
let private naive setting capacity signal pitches =
    let line = Array.zeroCreate capacity

    Array.init (Array.length signal) id
    |> Array.mapFold (fun last index ->
        let at back = line[((index - back) % capacity + capacity) % capacity]
        let period = setting.PickupRate / Array.item index pitches
        let wanted = setting.PickupPlace * period
        let reach = if wanted >= 2.0f then min (float32 (capacity - 4)) wanted else 2.0f
        let whole = int (floor reach)

        let read =
            match setting.PickupRead with
            | ReadCubic ->
                let first = whole - 1
                let delay = reach - float32 first
                let h0 = ((delay - 1.0f) * (delay - 2.0f) * (delay - 3.0f)) / -6.0f
                let h1 = (delay * (delay - 2.0f) * (delay - 3.0f)) / 2.0f
                let h2 = (delay * (delay - 1.0f) * (delay - 3.0f)) / -2.0f
                let h3 = (delay * (delay - 1.0f) * (delay - 2.0f)) / 6.0f
                ((h0 * at first + h1 * at (first + 1)) + h2 * at (first + 2)) + h3 * at (first + 3)
            | ReadLinear ->
                let delay = reach - float32 whole
                (1.0f - delay) * at whole + delay * at (whole + 1)

        let displacement = CutOff.scalar (Array.item index signal - read)

        let output =
            match setting.PickupGives with
            | Displacement -> displacement
            | Velocity -> CutOff.scalar (displacement - last)

        line[index % capacity] <- CutOff.scalar (Array.item index signal)
        output, displacement) 0.0f
    |> fst

/// <summary>
/// The kernel equals the loop written out naively, bit for bit, for each read and each response, at lengths 0, 1, 5, 300 and 1500, with a pitch that holds and a pitch that moves.
/// </summary>
[<Fact>]
let ``the pick-up equals the loop written out naively bit for bit`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for response in [ Displacement; Velocity ] do
            for length in [ 0; 1; 5; 300; 1500 ] do
                for pitches in [ Array.create length 330.0f; Array.init length (fun index -> 150.0f + 0.4f * float32 index) ] do
                    let setting, fresh, capacity = made read 0.17f response 55.0f
                    let signal = noise (length + 5) length
                    let block, _ = filled setting signal pitches fresh
                    same (patterns (naive setting capacity signal pitches)) (patterns block)

/// <summary>
/// Any cut of a render into calls gives the same samples and the same pick-up as one call.
/// </summary>
[<Fact>]
let ``any cut of a render into calls gives the same samples and the same pick-up`` () =
    let setting, fresh, _ = made ReadCubic 0.3f Velocity 55.0f
    let signal = noise 11 700
    let pitches = Array.init 700 (fun index -> 200.0f + 0.6f * float32 index)
    let whole, wholeState = filled setting signal pitches fresh

    for cut in 1..130 do
        let starts = [ 0 .. cut .. 699 ]

        let blocks, final =
            starts
            |> List.fold
                (fun (blocks, state) start ->
                    let length = min cut (700 - start)
                    let block, next = filled setting (Array.sub signal start length) (Array.sub pitches start length) state
                    block :: blocks, next)
                ([], fresh)

        same (patterns whole) (patterns (blocks |> List.rev |> Array.concat))
        same true (Pickup.equal wholeState final)

/// <summary>
/// A sinusoid at the harmonic h of a pitch passes the displacement pick-up with the gain of the comb, two times the absolute sine of pi times h times the position, exactly where the delay is a whole number of samples, so that the notches are the harmonics whose number times the position is a whole number.
/// </summary>
[<Fact>]
let ``the notches of the comb are the harmonics that have a node at the place`` () =
    let pitch = 250.0
    let length = 8000

    for read in [ ReadCubic; ReadLinear ] do
        for position in [ 0.25f; 1.0f / 3.0f; 1.0f / 6.0f; 0.5f ] do
            let setting, fresh, _ = made read position Displacement 55.0f

            for harmonic in 1..12 do
                let omega = 2.0 * Math.PI * pitch * float harmonic / float rate
                let signal = Array.init length (fun index -> float32 (Math.Sin(omega * float index)))
                let block, _ = filled setting signal (Array.create length (float32 pitch)) fresh
                let amplitude = (demodulated (Array.sub block 2000 4000) omega 0 4000).Magnitude / (demodulated (Array.sub signal 2000 4000) omega 0 4000).Magnitude
                let expected = abs (2.0 * Math.Sin(Math.PI * float harmonic * float position))
                Assert.True(abs (amplitude - expected) < 0.002, $"{read}, position {position}, harmonic {harmonic}: gain {amplitude} against {expected}")

/// <summary>
/// The velocity is the displacement minus the displacement one sample before, bit for bit, across calls.
/// </summary>
[<Fact>]
let ``the velocity is the difference of the displacement`` () =
    let signal = noise 3 1000
    let pitches = Array.create 1000 440.0f
    let displacementSetting, freshDisplacement, _ = made ReadCubic 0.2f Displacement 55.0f
    let velocitySetting, freshVelocity, _ = made ReadCubic 0.2f Velocity 55.0f
    let displacement, _ = filled displacementSetting signal pitches freshDisplacement
    let velocityFirst, middle = filled velocitySetting (Array.sub signal 0 400) (Array.sub pitches 0 400) freshVelocity
    let velocitySecond, _ = filled velocitySetting (Array.sub signal 400 600) (Array.sub pitches 400 600) middle
    let velocity = Array.append velocityFirst velocitySecond

    let expected =
        Array.init 1000 (fun index -> CutOff.scalar (displacement[index] - (if index = 0 then 0.0f else displacement[index - 1])))

    same (patterns expected) (patterns velocity)

/// <summary>
/// A position outside nought to one, a lowest pitch outside its range and a number that is not a number are refused, and a block of another length than the pitches is refused.
/// </summary>
[<Fact>]
let ``a pick-up refuses a place and a pitch outside their ranges`` () =
    let refused position lowest =
        match Pickup.setting rate ReadCubic position Displacement lowest with
        | Ok _ -> []
        | Error faults -> faults

    same [ PositionOutsideRange 0.0f ] (refused 0.0f 55.0f)
    same [ PositionOutsideRange 1.0f ] (refused 1.0f 55.0f)
    same [ PositionOutsideRange 1.5f ] (refused 1.5f 55.0f)
    same true (match refused Single.NaN 55.0f with [ PositionOutsideRange _ ] -> true | _ -> false)
    same [ PickupLowestPitchOutsideRange(7.0f, 8.0f, 12000.0f) ] (refused 0.5f 7.0f)
    same [] (refused 0.001f 12000.0f)
    let setting, fresh, _ = made ReadCubic 0.5f Displacement 55.0f

    match Pickup.fill setting (Array.zeroCreate 5) (Array.zeroCreate 4) fresh with
    | Error(PickupBlocksDiffer(5, 4)) -> ()
    | other -> Assert.Fail $"blocks of different lengths were expected refused: %A{other.IsOk}"

/// <summary>
/// A pitch that is not a pitch never stops the call and never makes a sample that is not finite from a signal that is finite.
/// </summary>
[<Fact>]
let ``a pitch that is not a pitch is held at the nearest the line can make`` () =
    for read in [ ReadCubic; ReadLinear ] do
        let setting, fresh, _ = made read 0.4f Velocity 55.0f

        let pitches =
            Array.init 600 (fun index ->
                match index % 6 with
                | 0 -> Single.NaN
                | 1 -> Single.PositiveInfinity
                | 2 -> 0.0f
                | 3 -> -440.0f
                | 4 -> Single.NegativeInfinity
                | _ -> 330.0f)

        let block, _ = filled setting (noise 2 600) pitches fresh
        same true (Array.forall Single.IsFinite block)
