[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.FractionalReadTests

open System
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Tests.Allocation

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private rate =
    match SampleRate.create 1 with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// A range that must be valid.
/// </summary>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <returns>The range.</returns>
let private rangeOf least greatest =
    match DelayRange.create least greatest with
    | Ok range -> range
    | Error fault -> failwith $"a range of the test is refused: %A{fault}"

/// <summary>
/// The text of a fault with every number as its bit pattern, so that a fault with a number that is not a number can be compared.
/// </summary>
/// <param name="fault">The fault.</param>
/// <returns>The text.</returns>
let private describe fault =
    let bits value = BitConverter.SingleToUInt32Bits value

    match fault with
    | LeastBelowOne least -> $"least {bits least}"
    | GreatestBelowLeast(least, greatest) -> $"below {bits least} {bits greatest}"
    | GreatestBeyondLimit greatest -> $"beyond {bits greatest}"

/// <summary>
/// The text of the result of making a range.
/// </summary>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <returns>The text of the fault, or "made".</returns>
let private outcomeOfMaking least greatest =
    match DelayRange.create least greatest with
    | Ok _ -> "made"
    | Error fault -> describe fault

/// <summary>
/// The bit pattern of a number, as text.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The bit pattern.</returns>
let private bitsText value = $"{BitConverter.SingleToUInt32Bits value}"

/// <summary>
/// The samples of a history that no hand-picked pattern matches: values whose products and sums round.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <returns>The samples, the one at clock n being the nth.</returns>
let private history length = Array.init length (fun n -> float32 ((n * 37 + 11) % 101) * 0.1234567f - 3.0f)

/// <summary>
/// The delay held within a range, as the decision states it, by comparisons.
/// </summary>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="driving">The driving value.</param>
/// <returns>The driving value when it is within the range, the nearer end when it is outside, the least when it is not a number.</returns>
let private heldBy least greatest driving =
    match driving >= least, driving <= greatest with
    | false, _ -> least
    | true, false -> greatest
    | true, true -> driving

/// <summary>
/// The textbook fractional read: the whole history in one array, indexed by hand, the interpolation in the written order.
/// </summary>
/// <param name="written">Every sample written before the block.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="driving">The driving values of the block, the first for the sample at the clock after the last written.</param>
/// <returns>The block.</returns>
let private plainFractional written least greatest driving =
    let clock = Array.length written

    let at position =
        match position < 0 with
        | true -> 0.0f
        | false -> Array.item position written

    driving
    |> Array.mapi (fun index value ->
        let held = heldBy least greatest value
        let whole = int held
        let fraction = held - float32 whole
        let nearer = at (clock + index - whole)
        let further = at (clock + index - whole - 1)
        let difference = further - nearer
        let scaled = fraction * difference
        nearer + scaled)

/// <summary>
/// A fractional read of a block that must be accepted, into a target of the length of the driving block.
/// </summary>
/// <param name="range">The range.</param>
/// <param name="driving">The driving values.</param>
/// <param name="ring">The ring.</param>
/// <returns>The block read.</returns>
let private readIn range driving ring =
    let target = Array.create (Array.length driving) sentinel

    match DelayRing.readFractional rate range (ReadOnlyMemory<float32>(driving)) ring (Span<float32>(target)) with
    | Interpolated -> target
    | refused -> failwith $"a read of the test is refused: %A{refused}"

/// <summary>
/// A ring of the capacity a range needs, made with a block length and written with samples.
/// </summary>
/// <param name="blockLength">The block length.</param>
/// <param name="range">The range.</param>
/// <param name="samples">What is written.</param>
/// <returns>The ring.</returns>
let private ringFor blockLength range samples =
    ringOf blockLength (DelayRange.ringCapacity range) |> writeAll Verbatim samples

let private drivings =
    [| 3.5f; 13.75f; 7.0f; 5.1f; 9.3f; 0.0f; 100.0f; Single.NaN; Single.PositiveInfinity; Single.NegativeInfinity; 4.0f; 12.999f |]

/// <summary>
/// A block of driving values cycled from a table of the two ends of the sweeps' range, a whole sample, fractions that round, and
/// values outside the range, not a number and the infinities.
/// </summary>
/// <param name="offset">Where in the table the block starts.</param>
/// <param name="length">The number of values.</param>
/// <returns>The driving values.</returns>
let private drivingsFrom offset length = Array.init length (fun index -> drivings[(offset + index) % Array.length drivings])

/// <summary>
/// A range whose least delay is one sample and whose greatest is the same is made, and the capacity and the longest block follow.
/// </summary>
[<Fact>]
let ``A range of one sample is made and its capacity and longest block follow`` () =
    let range = rangeOf 1.0f 1.0f
    same 2 (DelayRange.ringCapacity range)
    same 1 (DelayRange.longestBlock range)
    same (1.0f, 1.0f) (match range with DelayRange.DelayRange(least, greatest) -> least, greatest)

/// <summary>
/// The ring needs the whole part of the greatest delay plus one, and the longest block is the whole part of the least.
/// </summary>
[<Fact>]
let ``The ring needs the whole part of the greatest delay plus one and the longest block is the whole part of the least`` () =
    for least, greatest, capacity, longest in
        [ 3.5f, 10.25f, 11, 3
          4.0f, 4.0f, 5, 4
          2.999f, 2.999f, 3, 2
          1.0f, 16777216.0f, 16777217, 1
          6.0f, 6.75f, 7, 6 ] do
        let range = rangeOf least greatest
        same capacity (DelayRange.ringCapacity range)
        same longest (DelayRange.longestBlock range)

/// <summary>
/// A least delay below one, or not a number, is refused with that delay, and it is the first fault looked for.
/// </summary>
[<Fact>]
let ``A least delay below one or not a number is refused first`` () =
    same $"least {bitsText 0.999f}" (outcomeOfMaking 0.999f 5.0f)
    same $"least {bitsText 0.0f}" (outcomeOfMaking 0.0f 5.0f)
    same $"least {bitsText -1.0f}" (outcomeOfMaking -1.0f 5.0f)
    same $"least {bitsText Single.NaN}" (outcomeOfMaking Single.NaN 5.0f)
    same $"least {bitsText Single.NegativeInfinity}" (outcomeOfMaking Single.NegativeInfinity 5.0f)
    same $"least {bitsText 0.5f}" (outcomeOfMaking 0.5f 0.2f)

/// <summary>
/// A greatest delay below the least, or not a number, is refused with both.
/// </summary>
[<Fact>]
let ``A greatest delay below the least or not a number is refused with both`` () =
    same $"below {bitsText 2.0f} {bitsText 1.5f}" (outcomeOfMaking 2.0f 1.5f)
    same $"below {bitsText 2.0f} {bitsText Single.NaN}" (outcomeOfMaking 2.0f Single.NaN)
    same $"below {bitsText 1.0f} {bitsText 0.0f}" (outcomeOfMaking 1.0f 0.0f)
    same "made" (outcomeOfMaking 2.0f 2.0f)

/// <summary>
/// A greatest delay above two to the power 24, or infinite, is refused, and the limit itself is made.
/// </summary>
[<Fact>]
let ``A greatest delay above two to the power 24 is refused and the limit is made`` () =
    same "made" (outcomeOfMaking 1.0f 16777216.0f)
    same $"beyond {bitsText 16777218.0f}" (outcomeOfMaking 1.0f 16777218.0f)
    same $"beyond {bitsText Single.PositiveInfinity}" (outcomeOfMaking 1.0f Single.PositiveInfinity)
    same $"beyond {bitsText Single.PositiveInfinity}" (outcomeOfMaking Single.PositiveInfinity Single.PositiveInfinity)
    same $"beyond {bitsText 20000000.0f}" (outcomeOfMaking 20000000.0f 20000000.0f)

/// <summary>
/// The whole part and the fraction of a position, written by hand, at the two ends of a range and outside it.
/// </summary>
[<Fact>]
let ``The position of a driving value is held within the range and split into whole part and fraction`` () =
    let range = rangeOf 3.5f 10.25f

    for driving, whole, fraction in
        [ 3.5f, 3, 0.5f
          10.25f, 10, 0.25f
          7.0f, 7, 0.0f
          4.75f, 4, 0.75f
          3.0f, 3, 0.5f
          2.0f, 3, 0.5f
          -9.0f, 3, 0.5f
          Single.NegativeInfinity, 3, 0.5f
          Single.NaN, 3, 0.5f
          10.5f, 10, 0.25f
          1.0e30f, 10, 0.25f
          Single.PositiveInfinity, 10, 0.25f ] do
        let position = FractionalRead.position range driving
        same whole position.WholeSamples
        same (bitsText fraction) (bitsText position.FractionOfSample)

/// <summary>
/// A fraction that does not divide into halves is the float32 difference of the position and its whole part.
/// </summary>
[<Fact>]
let ``The fraction of a position is the float32 difference of the position and its whole part`` () =
    let position = FractionalRead.position (rangeOf 1.0f 20.0f) 5.1f
    same 5 position.WholeSamples
    same (bitsText (5.1f - 5.0f)) (bitsText position.FractionOfSample)
    same (bitsText 0.099999905f) (bitsText position.FractionOfSample)

/// <summary>
/// A range of one sample holds every position at one, whole.
/// </summary>
[<Fact>]
let ``A range of one sample holds every position at one`` () =
    let range = rangeOf 1.0f 1.0f

    for driving in [ 1.0f; 2.5f; 0.0f; Single.NaN; Single.PositiveInfinity ] do
        let position = FractionalRead.position range driving
        same 1 position.WholeSamples
        same (bitsText 0.0f) (bitsText position.FractionOfSample)

/// <summary>
/// The interpolation of two samples is the nearer plus the fraction times the difference, each operation rounded once and none fused.
/// </summary>
/// <remarks>
/// The bound is zero, bit for bit. The values come from an independent evaluation in float32 in the oracle's Python: with a of
/// -0.513, b of 1.474 and f of 0.2 the written order gives pattern 3186409396, a fused multiply and add gives 3186409394, the
/// form a(1 - f) + b f gives 3186409392 and the form a + f b - f a gives 3186409393.
/// </remarks>
[<Fact>]
let ``The interpolation is the nearer plus the fraction times the difference, none fused`` () =
    let result = FractionalRead.interpolate -0.513f 1.474f 0.2f
    same 3186409396u (BitConverter.SingleToUInt32Bits result)

/// <summary>
/// The interpolation is exact where the arithmetic is, and the nearer sample has the weight one minus the fraction.
/// </summary>
[<Fact>]
let ``The interpolation weighs the nearer sample by one minus the fraction`` () =
    same 12.5f (FractionalRead.interpolate 10.0f 20.0f 0.25f)
    same 17.5f (FractionalRead.interpolate 20.0f 10.0f 0.25f)
    same 1.5f (FractionalRead.interpolate 1.0f 2.0f 0.5f)
    same 7.0f (FractionalRead.interpolate 7.0f 100.0f 0.0f)

/// <summary>
/// On a history whose sample at each clock is the clock, a read at a position gives the clock minus the position, exactly.
/// </summary>
/// <remarks>
/// The bound is zero: the positions are multiples of one eighth and the clocks are small, so every operation is exact. This is a
/// check of the direction of the interpolation and of the index of each of the two samples, independent of the textbook read.
/// </remarks>
[<Fact>]
let ``On a ramp a read at a position gives the clock minus the position`` () =
    let range = rangeOf 3.5f 12.0f
    let ring = ringFor 8 range (Array.init 40 float32)
    same [| 36.5f; 29.0f; 34.75f |] (readIn range [| 3.5f; 12.0f; 7.25f |] ring)

/// <summary>
/// A whole-sample position gives the sample that many writes back, bit for bit.
/// </summary>
[<Fact>]
let ``A whole sample position gives the sample that many writes back`` () =
    let range = rangeOf 3.0f 9.0f
    let written = history 50
    let ring = ringFor 8 range written
    let block = readIn range [| 3.0f; 9.0f; 5.0f |] ring
    same (bitsOf [| written[50 - 3]; written[51 - 9]; written[52 - 5] |]) (bitsOf block)

/// <summary>
/// A read before the first write sees positive zero, and interpolates between it and the first samples.
/// </summary>
[<Fact>]
let ``A read that reaches before the first write sees positive zero`` () =
    let range = rangeOf 3.0f 8.0f
    let written = [| 8.0f; 4.0f |]
    let ring = ringFor 4 range written
    same [| 0.0f; 0.0f; 6.0f |] (readIn range [| 3.0f; 8.0f; 3.5f |] ring)
    same (bitsOf (plainFractional written 3.0f 8.0f [| 3.0f; 8.0f; 3.5f |])) (bitsOf (readIn range [| 3.0f; 8.0f; 3.5f |] ring))

/// <summary>
/// Every block length, every number written and every ring block length read what the textbook read does, bit for bit, at the
/// ends of the range, on whole samples, across the seams of the ring and outside the range.
/// </summary>
/// <remarks>
/// The bound is zero. The block lengths are those from none to one more than the longest block of the range (which is refused,
/// tested apart); the written counts cover less than the reach, one block, the seam, and several blocks.
/// </remarks>
[<Fact>]
let ``A fractional read gives what the textbook read gives at every seam and every driving value`` () =
    for least, greatest in [ 3.5f, 13.75f; 1.0f, 1.0f; 6.0f, 6.75f; 2.25f, 20.5f; 1.0f, 9.0f ] do
        let range = rangeOf least greatest

        for blockLength in [ 1; 3; 8; 16 ] do
            for count in [ 0; 1; 2; 5; 8; 13; 14; 15; 16; 17; 21; 29; 64 ] do
                let written = history count
                let ring = ringFor blockLength range written

                for length in 0 .. DelayRange.longestBlock range do
                    for offset in [ 0; 3; 7 ] do
                        let driving = drivingsFrom offset length
                        same (bitsOf (plainFractional written least greatest driving)) (bitsOf (readIn range driving ring))

/// <summary>
/// A driving value that is not a number gives the least delay, and values beyond the ends give the ends.
/// </summary>
[<Fact>]
let ``A driving value that is not a number reads at the least delay and values beyond the ends read at the ends`` () =
    let range = rangeOf 3.5f 10.25f
    let ring = ringFor 8 range (history 60)
    let atLeast = bitsOf (readIn range [| 3.5f; 3.5f; 3.5f |] ring)
    let atGreatest = bitsOf (readIn range [| 10.25f; 10.25f; 10.25f |] ring)
    same atLeast (bitsOf (readIn range [| Single.NaN; Single.NegativeInfinity; 0.25f |] ring))
    same atGreatest (bitsOf (readIn range [| Single.PositiveInfinity; 1.0e30f; 11.0f |] ring))
    same false (atLeast = atGreatest)

/// <summary>
/// A block as long as the whole part of the least delay is accepted, one longer is refused and the target is left as it was.
/// </summary>
[<Fact>]
let ``A block longer than the whole part of the least delay is refused and the target is left`` () =
    let range = rangeOf 3.5f 10.25f
    let ring = ringFor 8 range (history 60)
    let target = Array.create 4 sentinel
    let driving = ReadOnlyMemory<float32>(Array.create 4 5.0f)
    same BlockLongerThanLeast (DelayRing.readFractional rate range driving ring (Span<float32>(target)))
    same (bitsOf (Array.create 4 sentinel)) (bitsOf target)
    let accepted = Array.create 3 sentinel
    same Interpolated (DelayRing.readFractional rate range driving ring (Span<float32>(accepted)))
    same false (bitsOf accepted = bitsOf (Array.create 3 sentinel))

/// <summary>
/// A ring one sample short of what the range needs is refused, and one of exactly that capacity is accepted.
/// </summary>
[<Fact>]
let ``A ring shorter than the range needs is refused and the target is left`` () =
    let range = rangeOf 3.5f 10.25f
    let samples = history 60
    let short = ringOf 8 (DelayRange.ringCapacity range - 1) |> writeAll Verbatim samples
    let target = Array.create 3 sentinel
    let driving = ReadOnlyMemory<float32>(Array.create 3 5.0f)
    same RingShorterThanRange (DelayRing.readFractional rate range driving short (Span<float32>(target)))
    same (bitsOf (Array.create 3 sentinel)) (bitsOf target)
    same Interpolated (DelayRing.readFractional rate range driving (ringFor 8 range samples) (Span<float32>(target)))

/// <summary>
/// Fewer driving values than the target holds are refused and the target is left as it was; more are accepted and the rest ignored.
/// </summary>
[<Fact>]
let ``Fewer driving values than the block are refused and more are ignored`` () =
    let range = rangeOf 3.5f 10.25f
    let ring = ringFor 8 range (history 60)
    let target = Array.create 3 sentinel
    same DrivingShorterThanBlock (DelayRing.readFractional rate range (ReadOnlyMemory<float32>(Array.create 2 5.0f)) ring (Span<float32>(target)))
    same (bitsOf (Array.create 3 sentinel)) (bitsOf target)
    let longer = [| 5.0f; 6.0f; 7.0f; 3.5f; 3.5f |]
    same Interpolated (DelayRing.readFractional rate range (ReadOnlyMemory<float32>(longer)) ring (Span<float32>(target)))
    same (bitsOf (plainFractional (history 60) 3.5f 10.25f [| 5.0f; 6.0f; 7.0f |])) (bitsOf target)

/// <summary>
/// A read of an empty block is accepted and writes nothing.
/// </summary>
[<Fact>]
let ``A fractional read of an empty block is accepted`` () =
    let range = rangeOf 3.5f 10.25f
    same Interpolated (DelayRing.readFractional rate range (ReadOnlyMemory<float32>(Array.empty)) (ringFor 8 range (history 9)) (Span<float32>(Array.empty)))

/// <summary>
/// A read leaves the ring as it was.
/// </summary>
[<Fact>]
let ``A fractional read leaves the ring as it was`` () =
    let range = rangeOf 3.5f 10.25f
    let ring = ringFor 8 range (history 37)
    let before = bitsOf (DelayRing.contents ring)
    readIn range [| 4.0f; 5.5f; 9.0f |] ring |> ignore
    same before (bitsOf (DelayRing.contents ring))

/// <summary>
/// The delay of a source rendered in blocks of any cut, each read before the block's own write, equals the textbook delay of the whole
/// source and gives the same bits for every cut.
/// </summary>
/// <remarks>
/// The bound is zero. The reads are of the ring as it stood before the block, which is why no block may be longer than the whole part
/// of the least delay: the textbook value of sample n uses the source only at clocks before n.
/// </remarks>
[<Fact>]
let ``A source delayed in blocks of any cut equals the textbook delay of the whole source`` () =
    let range = rangeOf 3.5f 13.75f
    let source = history 200
    let driving = drivingsFrom 0 200

    let expected =
        driving
        |> Array.mapi (fun clock value ->
            (plainFractional (Array.sub source 0 clock) 3.5f 13.75f [| value |])[0])

    for cut in [ [ 1 ]; [ 3 ]; [ 2; 3 ]; [ 3; 1; 2 ]; [ 1; 3; 3; 2 ]; [ 0; 3 ] ] do
        let rec go ring clock lengths blocks =
            match clock < Array.length source with
            | false -> Array.concat (List.rev blocks)
            | true ->
                let length = min (List.head lengths) (Array.length source - clock)
                let block = readIn range (Array.sub driving clock length) ring
                let next = writeAll Verbatim (Array.sub source clock length) ring
                go next (clock + length) (List.tail lengths @ [ List.head lengths ]) (block :: blocks)

        let rendered = go (ringOf 8 (DelayRange.ringCapacity range)) 0 cut []
        same (bitsOf expected) (bitsOf (Array.sub rendered 0 200))

/// <summary>
/// Any two cuts of the same source into blocks of the least delay's whole part or fewer give the same bits.
/// </summary>
/// <param name="first">A number that picks the first block length.</param>
/// <param name="second">A number that picks the second block length.</param>
/// <param name="blockLength">A number that picks the block length of the ring.</param>
[<Property>]
let ``Any cut of a source into allowed blocks gives the same delayed source`` first second blockLength =
    let pick number limit = ((number % limit) + limit) % limit + 1
    let range = rangeOf 4.5f 11.25f
    let source = history 90
    let driving = drivingsFrom 2 90

    let render cut =
        let rec go ring clock lengths blocks =
            match clock < Array.length source with
            | false -> Array.concat (List.rev blocks)
            | true ->
                let length = min (List.head lengths) (Array.length source - clock)
                let block = readIn range (Array.sub driving clock length) ring
                go (writeAll Verbatim (Array.sub source clock length) ring) (clock + length) (List.tail lengths @ [ List.head lengths ]) (block :: blocks)

        go (ringOf (pick blockLength 20) (DelayRange.ringCapacity range)) 0 cut []

    bitsOf (render [ 4 ]) = bitsOf (render [ pick first 4; pick second 4 ])

/// <summary>
/// A fractional read allocates nothing: the body is a struct and the target is the caller's.
/// </summary>
/// <remarks>
/// Measured as the least of three readings of the bytes the thread allocates over one read, after the same read ran once to warm it up. The bound is zero bytes.
/// </remarks>
[<Fact>]
let ``A fractional read allocates no bytes`` () =
    let range = rangeOf 3.5f 13.75f
    let ring = ringFor 8 range (history 100)
    let driving = ReadOnlyMemory<float32>(drivingsFrom 0 3)
    let target = Array.create 3 sentinel
    let read () = DelayRing.readFractional rate range driving ring (Span<float32>(target)) |> ignore
    same 0L (bytesOf read)
