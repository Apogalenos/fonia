module Fonia.Primitives.Tests.EnvelopeTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// An envelope that must be valid.
/// </summary>
/// <param name="made">The result of a maker.</param>
/// <returns>The envelope.</returns>
let private valid made =
    match made with
    | Ok envelope -> envelope
    | Error error -> failwith $"an envelope of the test is refused: %A{error}"

/// <summary>
/// The value of an envelope at a clock.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private at envelope clock = Envelope.valueAt envelope (clock * 1L<sample>)

/// <summary>
/// A block of an envelope by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockOf form envelope clock length =
    let target = Array.create length -99.0f

    match form with
    | ByNumbers -> Envelope.fillNumbers envelope (clock * 1L<sample>) (Span<float32> target)
    | ByLanes -> Envelope.fillLanes envelope (clock * 1L<sample>) (Span<float32> target)

    target

let private ulp = Math.Pow(2.0, -23.0)

/// <summary>
/// The error bound of an exponential segment, relative to its true value, analysed before the test is run. First order,
/// with u = 2 to the power -23, the unit of one rounding to float32 at the worst place of a binade. (1) The kernel PowerOfTwo
/// is within 1.11 units in the last place of two to its argument (P1.S09), and the result lies between 0.7071 and 1.4143,
/// where a unit is at most u of the value: 1.11 u. (2) The fraction of the exponent, at most a half, is rounded to float32,
/// at most 2 to the power -26 absolute, which moves the power by ln 2 times that, 0.0866 u. (3) The product with the start
/// value, the exact power of two and the final rounding to float32 round once to at most half a unit, 0.5 u. The sum is
/// 1.6966 u, written 1.7 u. (4) What is done in double adds a few units of 2 to the power -53 on an exponent of at most 21
/// octaves: the exponent as two operations, the logarithm of the ratio the test takes, the product, the reference's own
/// rounding; they come to far less than 2 to the power -46 of the value, which is taken.
/// </summary>
/// <param name="reference">The true value.</param>
/// <returns>The largest distance allowed.</returns>
let private exponentialBound reference = (1.7 * ulp + Math.Pow(2.0, -46.0)) * abs reference

/// <summary>
/// The error bound of a straight segment, analysed before the test is run: the value is the double of R2, whose error is
/// at most 4 times 2 to the power -53 of the two ends' magnitudes together (RampTests), then one rounding to float32, at most
/// 2 to the power -24 of the value; the reference's own rounding and the margin make it 6 times 2 to the power -53.
/// </summary>
/// <param name="start">The start value.</param>
/// <param name="finish">The end value.</param>
/// <param name="reference">The true value.</param>
/// <returns>The largest distance allowed.</returns>
let private straightBound start finish reference = Math.Pow(2.0, -24.0) * abs reference + 6.0 * Math.Pow(2.0, -53.0) * (abs start + abs finish)

/// <summary>
/// The stored rows of a segment vector and its parameters.
/// </summary>
/// <param name="name">The vector's name.</param>
/// <returns>The rows [n, value, from, to, length] and the start value, the end value and the length.</returns>
let private segmentVector name =
    let table = rows 5 name
    let first = table[0]
    table, first[2], first[3], int first[4]

/// <summary>
/// The worst excess over a bound, in units of the bound, of an envelope against a stored vector, and its row.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="first">The clock of the first row.</param>
/// <param name="bound">The bound as a function of the reference value.</param>
/// <param name="table">The stored rows.</param>
/// <returns>The largest ratio of the distance to the bound, and the row.</returns>
let private worstRatio envelope first bound table =
    table
    |> Array.map (fun row ->
        let index, reference = Array.item 0 row, Array.item 1 row
        abs (float (at envelope (first + int64 index)) - reference) / bound reference, int index)
    |> Array.max

/// <summary>
/// The straight vectors are matched within the analysed bound at every row, whether the segment starts at the clock zero or
/// far into the clock.
/// </summary>
[<Fact>]
let ``the straight segments are within the analysed bound of the stored vectors`` () =
    for name in [ "a"; "b"; "c" ] do
        let table, start, finish, length = segmentVector $"oscillators/envelope-linear-{name}"
        same (length + 1) table.Length

        for first in [ 0L; 77L; 1000003L ] do
            let envelope = Envelope.linear first start (first + int64 length) finish |> valid
            let ratio, row = worstRatio envelope first (straightBound start finish) table
            Assert.True(ratio <= 1.0, $"linear {name} from {first}: {ratio} of the bound at row {row}")

/// <summary>
/// The exponential vectors are matched within the analysed bound at every row. The octaves are the logarithm of the ratio
/// the test takes, because the kernel takes none.
/// </summary>
[<Fact>]
let ``the exponential segments are within the analysed bound of the stored vectors`` () =
    for name in [ "a"; "b"; "c" ] do
        let table, start, finish, length = segmentVector $"oscillators/envelope-exponential-{name}"
        let octaves = Math.Log2(finish / start)

        for first in [ 0L; 77L; 1000003L ] do
            let envelope = Envelope.exponential first start (first + int64 length) octaves |> valid
            let ratio, row = worstRatio envelope first exponentialBound table
            Assert.True(ratio <= 1.0, $"exponential {name} from {first}: {ratio} of the bound at row {row}")

/// <summary>
/// A planted wrong answer: the exponent kept in float32 before the power, which loses the low bits of an exponent of
/// twenty octaves. The same bound refuses it on the longest fall.
/// </summary>
[<Fact>]
let ``the bound refuses an exponent rounded to single precision`` () =
    let table, start, finish, length = segmentVector "oscillators/envelope-exponential-c"
    let octaves = Math.Log2(finish / start)

    let worst =
        table
        |> Array.map (fun row ->
            let planted = float32 (start * float (PowerOfTwo.number (float32 (octaves * float row[0] / float length))))
            abs (float planted - row[1]) / exponentialBound row[1])
        |> Array.max

    same true (worst > 1.0)

/// <summary>
/// A planted wrong answer: the straight segment computed in float32, which loses the zero crossing of the third vector.
/// The same bound refuses it.
/// </summary>
[<Fact>]
let ``the bound refuses a straight segment computed in single precision`` () =
    let table, start, finish, length = segmentVector "oscillators/envelope-linear-c"
    let from, till = float32 start, float32 finish

    let worst =
        table
        |> Array.map (fun row -> abs (float (from + (till - from) * (float32 row[0] / float32 length)) - row[1]) / straightBound start finish row[1])
        |> Array.max

    same true (worst > 1.0)

/// <summary>
/// At whole exponents the exponential is exact: the value is the start value times a whole power of two, by hand.
/// </summary>
[<Fact>]
let ``an exponential segment is exact at whole numbers of octaves`` () =
    let envelope = Envelope.exponential 10L 8.0 16L -3.0 |> valid
    same [| 8.0f; 8.0f; 4.0f; 4.0f; 2.0f; 1.0f |] [| for clock in [ 0L; 10L; 12L; 12L; 14L; 16L ] -> at envelope clock |]
    same 1.0f (at envelope 17L)
    same 1.0f (at envelope 100000L)
    let rising = Envelope.exponential 0L -0.5 4L 2.0 |> valid
    same [| -0.5f; -1.0f; -2.0f |] [| at rising 0L; at rising 2L; at rising 4L |]

/// <summary>
/// Before the first segment the envelope holds its start value, between segments the end value of the last one, after the
/// last its end value; with no segment it is zero.
/// </summary>
[<Fact>]
let ``an envelope holds its ends and is zero without a segment`` () =
    let straight = Envelope.linear 100L 2.0 200L 4.0 |> valid
    same [| 2.0f; 2.0f; 2.0f; 3.0f; 4.0f; 4.0f |] [| for clock in [ 0L; 99L; 100L; 150L; 200L; 1000000L ] -> at straight clock |]
    same [| 0.0f; 0.0f |] [| at Envelope.silence 0L; at Envelope.silence 123456789L |]
    let gapped = Envelope.linearFrom straight 300L 400L 8.0 |> valid
    same [| 4.0f; 4.0f; 4.0f; 6.0f; 8.0f |] [| for clock in [ 250L; 299L; 300L; 350L; 400L ] -> at gapped clock |]

/// <summary>
/// A segment of no length is a step: before its start the value it had, from its start the end value, for a straight
/// segment, an exponential one and a first segment alike.
/// </summary>
[<Fact>]
let ``a segment of no length is a step`` () =
    let straight = Envelope.linear 50L 1.0 50L 3.0 |> valid
    same [| 1.0f; 1.0f; 3.0f; 3.0f |] [| for clock in [ 0L; 49L; 50L; 51L ] -> at straight clock |]
    let exponential = Envelope.exponential 50L 1.0 50L 3.0 |> valid
    same [| 1.0f; 1.0f; 8.0f; 8.0f |] [| for clock in [ 0L; 49L; 50L; 51L ] -> at exponential clock |]
    let steps = Envelope.exponentialFrom (Envelope.linear 0L 2.0 10L 2.0 |> valid) 5L 5L -1.0 |> valid
    same [| 2.0f; 2.0f; 1.0f; 1.0f |] [| for clock in [ 0L; 4L; 5L; 6L ] -> at steps clock |]

/// <summary>
/// An exponential towards zero is cut to exactly positive zero where it falls below 2 to the power -100, and stays zero to
/// the end of the segment and after it; at the limit itself the value is kept.
/// </summary>
[<Fact>]
let ``an exponential that falls below the cut-off is exactly zero from there`` () =
    let envelope = Envelope.exponential 0L 1.0 12000L -120.0 |> valid
    same (BitConverter.SingleToUInt32Bits CutOff.limit) (BitConverter.SingleToUInt32Bits (at envelope 10000L))
    same true (at envelope 9999L > CutOff.limit)
    same [ 0u; 0u; 0u ] [ for clock in [ 10001L; 11999L; 12000L ] -> BitConverter.SingleToUInt32Bits (at envelope clock) ]
    same 0u (BitConverter.SingleToUInt32Bits (at envelope 1000000L))
    let below = Envelope.exponential 0L 3.0e-31 100L 1.0 |> valid
    same 0u (BitConverter.SingleToUInt32Bits (at below 0L))
    same 0u (BitConverter.SingleToUInt32Bits (at below 50L))

/// <summary>
/// A start value of zero stays zero whatever the octaves, and the sign of a start value is kept.
/// </summary>
[<Fact>]
let ``an exponential from zero stays at zero and a negative one stays negative`` () =
    let zero = Envelope.exponential 0L 0.0 10L 5.0 |> valid
    same [ 0u; 0u; 0u ] [ for clock in [ 0L; 5L; 10L ] -> BitConverter.SingleToUInt32Bits (at zero clock) ]
    let negative = Envelope.exponential 0L -1.0 8L -2.0 |> valid
    same [| -1.0f; -0.5f; -0.25f |] [| at negative 0L; at negative 4L; at negative 8L |]

/// <summary>
/// A segment that starts while another runs begins at the running value of that sample, bit for bit, and the clocks before
/// it keep their values; the running segment's own target is never used.
/// </summary>
[<Fact>]
let ``a segment that interrupts a running one starts from its value there bit for bit`` () =
    let straight = Envelope.linear 0L 0.0 100L 1.0 |> valid
    let exponential = Envelope.exponential 0L 1.0 100L -7.3 |> valid

    for running in [ straight; exponential ] do
        for sample in [ 0L; 1L; 37L; 99L; 100L; 250L ] do
            for next in [ Envelope.linearFrom running sample (sample + 40L) 0.3 |> valid; Envelope.exponentialFrom running sample (sample + 40L) 1.25 |> valid ] do
                same (BitConverter.SingleToUInt32Bits (at running sample)) (BitConverter.SingleToUInt32Bits (at next sample))

                for before in [ 0L; 1L; sample - 1L ] |> List.filter (fun clock -> clock >= 0L && clock < sample) do
                    same (BitConverter.SingleToUInt32Bits (at running before)) (BitConverter.SingleToUInt32Bits (at next before))

    let interrupted = Envelope.linearFrom straight 40L 80L 0.0 |> valid
    same [| 0.4f; 0.2f; 0.0f; 0.0f |] [| at interrupted 40L; at interrupted 60L; at interrupted 80L; at interrupted 500L |]
    same true (at interrupted 100L = 0.0f && at straight 100L = 1.0f)

/// <summary>
/// An interruption drops the segments that begin at or after its start, so what had been planned for later no longer
/// happens, and the value at the start is still the running one.
/// </summary>
[<Fact>]
let ``a segment that interrupts drops the segments that start at or after it`` () =
    let chain = Envelope.linearFrom (Envelope.linear 0L 0.0 10L 1.0 |> valid) 20L 30L 5.0 |> valid
    same [| 1.0f; 1.0f; 3.0f; 5.0f |] [| at chain 10L; at chain 20L; at chain 25L; at chain 30L |]
    let cut = Envelope.linearFrom chain 15L 25L 0.0 |> valid
    same [| 1.0f; 0.5f; 0.0f; 0.0f |] [| at cut 15L; at cut 20L; at cut 25L; at cut 30L |]
    let replaced = Envelope.linearFrom chain 20L 22L -1.0 |> valid
    same [| 1.0f; 0.0f; -1.0f; -1.0f |] [| at replaced 20L; at replaced 21L; at replaced 22L; at replaced 30L |]

/// <summary>
/// The planted wrong answer of a continuation from the old target, which would jump at the interruption, is not the running
/// value: the continuity check refuses it.
/// </summary>
[<Fact>]
let ``the continuity check refuses a continuation from the old target`` () =
    let running = Envelope.linear 0L 0.0 100L 1.0 |> valid
    let fromOldTarget = Envelope.linear 40L 1.0 80L 0.0 |> valid
    same false (BitConverter.SingleToUInt32Bits (at running 40L) = BitConverter.SingleToUInt32Bits (at fromOldTarget 40L))

/// <summary>
/// A segment is refused with the fault it has, in the order of the start before the clock, the end before the start, a
/// value that is not a single-precision number, and octaves that are not, or reach beyond.
/// </summary>
[<Fact>]
let ``a segment is refused for each of its faults`` () =
    same (Error(SegmentStartsBeforeClock -1L)) (Envelope.linear -1L 0.0 5L 1.0 |> Result.map (fun _ -> ()))
    same (Error(SegmentEndsBeforeStart(5L, 4L))) (Envelope.exponential 5L 1.0 4L 1.0 |> Result.map (fun _ -> ()))
    same (Error(LevelNotFinite Double.PositiveInfinity)) (Envelope.linear 0L Double.PositiveInfinity 5L 1.0 |> Result.map (fun _ -> ()))
    same true (match Envelope.linear 0L Double.NaN 5L 1.0 with Error(LevelNotFinite value) -> Double.IsNaN value | _ -> false)
    same (Error(LevelNotFinite 1e300)) (Envelope.linear 0L 0.0 5L 1e300 |> Result.map (fun _ -> ()))
    same (Error(OctavesRefused Double.PositiveInfinity)) (Envelope.exponential 0L 1.0 5L Double.PositiveInfinity |> Result.map (fun _ -> ()))
    same (Error(OctavesRefused 1001.0)) (Envelope.exponential 0L 1.0 5L 1001.0 |> Result.map (fun _ -> ()))
    same (Error(OctavesRefused 200.0)) (Envelope.exponential 0L 1.0 5L 200.0 |> Result.map (fun _ -> ()))
    same (Error(SegmentStartsBeforeClock -3L)) (Envelope.linearFrom Envelope.silence -3L 5L 1.0 |> Result.map (fun _ -> ()))
    same true (Envelope.exponential 0L 1.0 5L -1000.0 |> Result.isOk)

let private chain =
    Envelope.linear 10L 0.0 110L 1.0
    |> valid
    |> fun running -> Envelope.exponentialFrom running 60L 400L -12.5
    |> valid
    |> fun running -> Envelope.linearFrom running 200L 500L 0.75
    |> valid
    |> fun running -> Envelope.exponentialFrom running 700L 700L 2.0
    |> valid
    |> fun running -> Envelope.linearFrom running 900L 1200L -0.5
    |> valid

/// <summary>
/// A block of the envelope equals the value at each clock, in both forms, at every pinned length and from several clocks.
/// </summary>
[<Fact>]
let ``a block holds the value at each clock in both forms on every pinned length`` () =
    for first in [ 0L; 3L; 59L; 60L; 699L; 1100L; 1500L ] do
        for length in lengths do
            let expected = [| for index in 0 .. length - 1 -> at chain (first + int64 index) |]

            for form in [ ByNumbers; ByLanes ] do
                same (patternsOf expected) (patternsOf (blockOf form chain first length))

/// <summary>
/// A replay from any clock, in blocks cut anywhere, gives the same bits as the values one clock at a time: the envelope has
/// no history.
/// </summary>
[<Property(MaxTest = 2000)>]
let ``a replay from any clock in any cut gives the same bits`` () =
    let cases = Gen.zip (Gen.choose (0, 1600)) (Gen.zip (Gen.choose (0, 300)) (Gen.listOf (Gen.choose (0, 40)))) |> Arb.fromGen

    Prop.forAll cases (fun (first, (length, cuts)) ->
        let whole = [| for index in 0 .. length - 1 -> at chain (int64 first + int64 index) |]

        let pieces =
            cuts
            |> List.scan (fun start size -> min length (start + size)) 0
            |> List.pairwise
            |> List.collect (fun (start, finish) -> [ for form in [ ByNumbers; ByLanes ] -> start, finish - start, form ])

        pieces
        |> List.forall (fun (start, size, form) -> patternsOf (blockOf form chain (int64 first + int64 start) size) = patternsOf whole[start .. start + size - 1]))
