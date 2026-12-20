module Fonia.Kernels.Tests.BowedStringTests

open System
open System.Runtime.Intrinsics
open Xunit
open Fonia.Kernels

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// The patterns of a block.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The patterns.</returns>
let private patterns block = Array.map bitsOf block

let private rate = 48000.0f

let private capacity = 1024

/// <summary>
/// A setting at the rate of the tests.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The side tap of the loss filter.</param>
/// <param name="decay">The decay.</param>
/// <param name="place">The bow's place.</param>
/// <param name="contrast">The dynamic friction over the static.</param>
/// <param name="slip">The slip velocity.</param>
/// <returns>The setting.</returns>
let private settingOf read loss decay place contrast slip =
    { Rate = rate
      Read = read
      Loss = loss
      Decay = decay
      Place = place
      Contrast = contrast
      Slip = slip }

/// <summary>
/// A silent string, or a failure of the test.
/// </summary>
/// <returns>The string.</returns>
let private silent () =
    match BowedString.create capacity with
    | Ok state -> state
    | Error fault -> failwith $"a string of the test is refused: %A{fault}"

/// <summary>
/// A call that must be accepted.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="velocities">The bow's velocities.</param>
/// <param name="grips">The bow's grips.</param>
/// <param name="pitches">The pitches.</param>
/// <param name="state">The string.</param>
/// <returns>The block and the string after it.</returns>
let private filled setting velocities grips pitches state =
    match BowedString.fill setting velocities grips pitches state with
    | Ok result -> result
    | Error fault -> failwith $"a call of the test is refused: %A{fault}"

/// <summary>
/// A block of one number.
/// </summary>
/// <param name="count">The length of the block.</param>
/// <param name="value">The number.</param>
/// <returns>The block.</returns>
let private held count value = Array.create count value

/// <summary>
/// A bow that speeds up in a straight line from nothing to a velocity over a number of samples and then stays there.
/// </summary>
/// <param name="count">The length of the block.</param>
/// <param name="velocity">The velocity at the end of the speeding up.</param>
/// <param name="over">The samples the speeding up takes.</param>
/// <returns>The block.</returns>
let private speeding count velocity over =
    Array.init count (fun index -> velocity * float32 (min index over) / float32 over)

/// <summary>
/// Pseudo-random numbers from zero to one, from an integer hash of the index and a seed, exact in double precision.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="index">The index.</param>
/// <returns>The number.</returns>
let private unit seed index =
    float (((int64 index * 2654435761L + int64 seed * 40503L + 12345L) % 4294967296L) >>> 8) / 16777216.0

/// <summary>
/// The friction wave solved in float64 by bisection on the load line, the way the paper states the problem and with none of the closed form.
/// </summary>
/// <param name="contrast">The dynamic friction over the static.</param>
/// <param name="slip">The slip velocity.</param>
/// <param name="grip">The static friction.</param>
/// <param name="velocity">What the load line asks for.</param>
/// <returns>The wave.</returns>
let private bisected contrast slip grip velocity =
    let magnitude = abs velocity
    let always = grip * contrast
    let falling = grip - always

    match magnitude <= grip with
    | true -> velocity
    | false ->
        let curve sliding = always + falling * slip / (slip + sliding)
        let rec narrow low high count =
            match count with
            | 0 -> (low + high) / 2.0
            | _ ->
                let middle = (low + high) / 2.0

                match middle + curve middle - magnitude < 0.0 with
                | true -> narrow middle high (count - 1)
                | false -> narrow low middle (count - 1)

        let found = curve (narrow 0.0 magnitude 200)
        if velocity < 0.0 then -found else found

let private contrasts = [ 0.0f; 0.3f; 0.7f; 1.0f ]
let private slips = [ 0.001f; 0.05f; 1.0f; 100.0f; 1024.0f ]
let private grips = [ 0.001f; 0.1f; 1.0f; 50.0f ]
let private excesses = [ 1.0f + 1.0e-6f; 1.001f; 1.5f; 3.0f; 40.0f; 1.0e3f; 1.0e6f; 1.0e12f; 1.0e18f ]

/// <summary>
/// Every setting of the grid with every velocity of it, both signs and the sticking range.
/// </summary>
/// <returns>The contrast, the slip, the grip and the velocity.</returns>
let private grid () =
    [ for contrast in contrasts do
          for slip in slips do
              for grip in grips do
                  for excess in excesses do
                      yield contrast, slip, grip, grip * excess
                      yield contrast, slip, grip, -(grip * excess)
                  for part in [ 0.0f; 0.25f; 0.999f; 1.0f ] do
                      yield contrast, slip, grip, grip * part
                      yield contrast, slip, grip, -(grip * part) ]

/// <summary>
/// The closed form is the solution of the load line: it lies between the bisected solutions for the velocity moved by 2 to the power -20 in each direction, within 2 to the power -20 of the grip, at every setting of the grid, the worst ones included (a slip of one 1024th against a grip of fifty, a velocity a millionth over the grip, a velocity of 1e18).
/// </summary>
[<Fact>]
let ``the friction is the solution of the load line found by bisection in float64`` () =
    let delta = Math.Pow(2.0, -20.0)

    for contrast, slip, grip, velocity in grid () do
        let found = float (BowedString.friction contrast slip grip velocity)
        let at factor = bisected (float contrast) (float slip) (float grip) (float velocity * factor)
        let low = min (at (1.0 + delta)) (at (1.0 - delta)) - delta * float grip
        let high = max (at (1.0 + delta)) (at (1.0 - delta)) + delta * float grip

        Assert.True(
            found >= low && found <= high,
            $"contrast {contrast} slip {slip} grip {grip} velocity {velocity}: found {found}, the load line gives {at 1.0}"
        )

/// <summary>
/// Away from the steepest part of the curve the closed form agrees with bisection to a hundred-thousandth of the grip with no help from a bracket.
/// </summary>
[<Fact>]
let ``the friction agrees with bisection to a hundred-thousandth of the grip where the curve is not steep`` () =
    for contrast, slip, grip, velocity in grid () do
        match grip * (1.0f - contrast) / slip < 100.0f with
        | false -> ()
        | true ->
            let found = float (BowedString.friction contrast slip grip velocity)
            let wanted = bisected (float contrast) (float slip) (float grip) (float velocity)
            Assert.True(abs (found - wanted) <= 1.0e-5 * float grip, $"{contrast} {slip} {grip} {velocity}: {found} against {wanted}")

/// <summary>
/// While the velocity is within the grip the bow sticks and the wave is the velocity, to the bit.
/// </summary>
[<Fact>]
let ``a bow within its grip sticks and gives the velocity exactly`` () =
    for contrast, slip, grip, velocity in grid () do
        match abs velocity <= grip with
        | false -> ()
        | true -> same (bitsOf velocity) (bitsOf (BowedString.friction contrast slip grip velocity))

/// <summary>
/// No friction wave is above the grip, in any setting, however large the velocity; a grip below nought is a grip of nought, and a bow of no grip gives no wave unless the velocity is nought.
/// </summary>
[<Fact>]
let ``the friction wave never exceeds the grip`` () =
    for contrast, slip, grip, velocity in grid () do
        let wave = BowedString.friction contrast slip grip velocity
        Assert.True(abs wave <= grip, $"{contrast} {slip} {grip} {velocity}: {wave}")

    for velocity in [ 0.5f; -3.0f; 1.0e30f; Single.PositiveInfinity ] do
        same 0.0f (BowedString.friction 0.5f 0.1f 0.0f velocity)
        same 0.0f (BowedString.friction 0.5f 0.1f -2.0f velocity)

/// <summary>
/// The friction is odd: the opposite velocity gives the opposite wave, to the bit.
/// </summary>
[<Fact>]
let ``the friction is odd`` () =
    for contrast, slip, grip, velocity in grid () do
        same
            (bitsOf (-(BowedString.friction contrast slip grip velocity)))
            (bitsOf (BowedString.friction contrast slip grip -velocity))

/// <summary>
/// With no fall of friction (a contrast of one) a sliding bow gives the grip itself.
/// </summary>
[<Fact>]
let ``a contrast of one gives the grip when the bow slides`` () =
    for slip in slips do
        for excess in excesses do
            same 2.0f (BowedString.friction 1.0f slip 2.0f (2.0f * excess))
            same -2.0f (BowedString.friction 1.0f slip 2.0f (-2.0f * excess))

/// <summary>
/// A velocity far beyond any the string will have gives a finite wave, the dynamic friction, with no not-a-number.
/// </summary>
[<Fact>]
let ``a very large velocity gives the dynamic friction`` () =
    for velocity in [ 1.0e15f; 1.0e19f; 1.0e30f ] do
        let wave = BowedString.friction 0.4f 1.0f 1.0f velocity
        Assert.True(abs (wave - 0.4f) < 1.0e-6f, $"{velocity}: {wave}")

/// <summary>
/// Four bows in the lanes of one vector are four bows one at a time, bit for bit, at every point of the grid.
/// </summary>
[<Fact>]
let ``four friction waves in lanes equal four one at a time bit for bit`` () =
    let rows = grid () |> List.toArray

    for start in 0..4 .. Array.length rows - 4 do
        let row lane = rows[start + lane]
        let lanes pick = Vector128.Create(float32 (pick (row 0)), float32 (pick (row 1)), float32 (pick (row 2)), float32 (pick (row 3)))
        let found =
            BowedString.frictionLanes
                (lanes (fun (contrast, _, _, _) -> contrast))
                (lanes (fun (_, slip, _, _) -> slip))
                (lanes (fun (_, _, grip, _) -> grip))
                (lanes (fun (_, _, _, velocity) -> velocity))

        for lane in 0..3 do
            let contrast, slip, grip, velocity = row lane
            same (bitsOf (BowedString.friction contrast slip grip velocity)) (bitsOf (Vector128.GetElement(found, lane)))

    let nan = Single.NaN
    let alone = BowedString.friction 0.5f 1.0f 1.0f nan
    let together = BowedString.frictionLanes (Vector128.Create 0.5f) (Vector128.Create 1.0f) (Vector128.Create 1.0f) (Vector128.Create nan)
    same (bitsOf alone) (bitsOf (Vector128.GetElement(together, 2)))

/// <summary>
/// A bow of velocity a half and a grip of one on a string whose sides are whole samples, a contrast of one, no loss and no decay lost: the first thirty samples by hand. The bridge side is nine samples and one of the filter, the nut side thirty. A bow that sticks gives a half until its own wave returns from the bridge at the tenth sample, which raises the velocity the load line asks for to one, still within the grip; at the twentieth the bridge brings back one, the load line asks for one and a half, the bow slides and gives the grip, one; at the thirtieth the nut brings back minus a half and the bridge side a wave of one.
/// </summary>
[<Fact>]
let ``a bow on a string of whole samples gives the waves worked out by hand`` () =
    let setting = settingOf ReadLinear 0.0f 1.0f 0.25f 1.0f 1.0f
    let count = 31
    let block, _ = filled setting (held count 0.5f) (held count 1.0f) (held count 1200.0f) (silent ())
    let expected = Array.init count (fun index -> if index < 10 then 0.5f elif index < 30 then 1.0f else 0.5f)
    same expected block

/// <summary>
/// With no velocity the string stays silent, to the bit, and so does a string whose bow has no grip.
/// </summary>
[<Fact>]
let ``a string with no bow velocity and a string with no grip stay silent`` () =
    let setting = settingOf ReadCubic 0.1f 0.99f 0.15f 0.5f 0.1f
    let block, _ = filled setting (held 2000 0.0f) (held 2000 0.7f) (held 2000 220.0f) (silent ())
    same true (block |> Array.forall (fun each -> bitsOf each = bitsOf 0.0f))
    let lifted, _ = filled setting (held 2000 0.4f) (held 2000 0.0f) (held 2000 220.0f) (silent ())
    same true (lifted |> Array.forall (fun each -> each = 0.0f))

/// <summary>
/// What the naive loop carries from one sample to the next: the waves leaving towards the bridge and towards the nut, the last first, and the two last bridge reads.
/// </summary>
type private Naive =
    {
        /// <summary>The waves towards the bridge, the last first.</summary>
        Bridge: float32 list
        /// <summary>The waves towards the nut, the last first.</summary>
        Nut: float32 list
        /// <summary>The last bridge read.</summary>
        Last: float32
        /// <summary>The bridge read before the last.</summary>
        BeforeLast: float32
    }

/// <summary>
/// One sample written out in the most direct way: two lists of history, the reads by their formulas, the junction in the order the specification states.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="previous">What the loop carries.</param>
/// <param name="velocity">The bow's velocity.</param>
/// <param name="grip">The bow's grip.</param>
/// <param name="pitch">The pitch in hertz.</param>
/// <returns>The wave towards the bridge and what the loop carries.</returns>
let private naiveStep setting previous velocity grip pitch =
    let place = setting.Place
    let period = setting.Rate / pitch

    let readOf history wanted =
        let reach = if wanted >= 2.0f then min (float32 (capacity - 4)) wanted else 2.0f
        let whole = int (floor reach)
        let at back = List.tryItem (back - 1) history |> Option.defaultValue 0.0f

        match setting.Read with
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

    let bridge = readOf previous.Bridge (place * period - 1.0f)
    let nut = readOf previous.Nut ((1.0f - place) * period)
    let middle = 1.0f - 2.0f * setting.Loss
    let filtered = (setting.Loss * bridge + middle * previous.Last) + setting.Loss * previous.BeforeLast
    let arrivingFromBridge = -(setting.Decay * filtered)
    let arrivingFromNut = -nut
    let asked = velocity - (arrivingFromNut + arrivingFromBridge)
    let wave = BowedString.friction setting.Contrast setting.Slip grip asked
    let toBridge = CutOff.scalar (arrivingFromNut + wave)
    let toNut = CutOff.scalar (arrivingFromBridge + wave)

    toBridge,
    { Bridge = toBridge :: previous.Bridge
      Nut = toNut :: previous.Nut
      Last = bridge
      BeforeLast = previous.Last }

/// <summary>
/// A block rendered by the naive loop.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="velocities">The velocities.</param>
/// <param name="grips">The grips.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block.</returns>
let private naive setting velocities grips pitches =
    let start =
        { Bridge = []
          Nut = []
          Last = 0.0f
          BeforeLast = 0.0f }

    Array.zip3 velocities grips pitches
    |> Array.mapFold (fun carried (velocity, grip, pitch) -> naiveStep setting carried velocity grip pitch) start
    |> fst

/// <summary>
/// The pitch of a gliding string at a sample.
/// </summary>
/// <param name="count">The length.</param>
/// <returns>The pitches.</returns>
let private gliding count =
    Array.init count (fun index -> float32 (180.0 * Math.Pow(2.0, float index / 900.0)))

/// <summary>
/// A bow whose velocity and grip wander from sample to sample, from a hash.
/// </summary>
/// <param name="count">The length.</param>
/// <returns>The velocities and the grips.</returns>
let private wandering count =
    Array.init count (fun index -> float32 (0.2 + 1.6 * unit 1 (index / 37))),
    Array.init count (fun index -> float32 (0.05 + 1.2 * unit 2 (index / 53)))

/// <summary>
/// The kernel is the specification written out naively, bit for bit, in both reads, with the pitch held, gliding and jumping at every sample, and a bow that wanders.
/// </summary>
[<Fact>]
let ``the bowed string equals the loop written out naively bit for bit`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for count in [ 0; 1; 5; 300; 2500 ] do
            let setting = settingOf read 0.13f 0.99f 0.12f 0.4f 0.2f
            let velocities, grips = wandering count

            for pitches in [ held count 330.0f; gliding count; Array.init count (fun index -> if index % 2 = 0 then 90.0f else 3000.0f) ] do
                let block, _ = filled setting velocities grips pitches (silent ())
                same (patterns (naive setting velocities grips pitches)) (patterns block)

/// <summary>
/// The same render in one piece and cut into calls of every length from one to a hundred and thirty gives the same samples and the same string.
/// </summary>
[<Fact>]
let ``any cut of a render into calls gives the same samples and the same string`` () =
    let setting = settingOf ReadCubic 0.1f 0.998f 0.1f 0.5f 0.15f
    let count = 700
    let velocities, grips = wandering count
    let pitches = gliding count
    let whole, wholeState = filled setting velocities grips pitches (silent ())

    for length in 1..130 do
        let pieces, finalState =
            [ 0..length .. count - 1 ]
            |> List.fold
                (fun (made, state) start ->
                    let size = min length (count - start)
                    let block, next = filled setting (Array.sub velocities start size) (Array.sub grips start size) (Array.sub pitches start size) state
                    block :: made, next)
                ([], silent ())

        same (patterns whole) (patterns (pieces |> List.rev |> Array.concat))
        same true (BowedString.equal wholeState finalState)

/// <summary>
/// Four strings in the lanes are four strings one at a time, bit for bit, at the lengths around the width, over two calls that carry the state, from strings that have written different counts of samples.
/// </summary>
[<Fact>]
let ``four bowed strings together equal four one at a time bit for bit`` () =
    let pitchesOf count lane =
        match lane with
        | 0 -> held count 110.0f
        | 1 -> held count 331.0f
        | 2 -> gliding count
        | _ -> held count 1500.0f

    for read in [ ReadCubic; ReadLinear ] do
        for count in [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1000 ] do
            let setting = settingOf read 0.1f 0.997f 0.1f 0.5f 0.15f
            let wander lane = wandering (count + lane)
            let velocities = Array.init 4 (fun lane -> (wander lane |> fst) |> Array.take count)
            let grips = Array.init 4 (fun lane -> (wander lane |> snd) |> Array.take count)
            let pitches = Array.init 4 (pitchesOf count)

            let starts =
                Array.init 4 (fun lane ->
                    let lead = 13 * lane
                    filled setting (held lead 0.7f) (held lead 0.5f) (held lead 200.0f) (silent ()) |> snd)

            let singles =
                Array.init 4 (fun lane ->
                    let first, state = filled setting velocities[lane] grips[lane] pitches[lane] starts[lane]
                    let second, after = filled setting velocities[lane] grips[lane] pitches[lane] state
                    first, second, after)

            match BowedString.fillFour setting velocities grips pitches starts with
            | Error fault -> Assert.Fail $"four strings are refused: %A{fault}"
            | Ok(firstBlocks, firstStates) ->
                match BowedString.fillFour setting velocities grips pitches firstStates with
                | Error fault -> Assert.Fail $"four strings are refused the second time: %A{fault}"
                | Ok(secondBlocks, secondStates) ->
                    for lane in 0..3 do
                        let first, second, after = singles[lane]
                        same (patterns first) (patterns firstBlocks[lane])
                        same (patterns second) (patterns secondBlocks[lane])
                        same true (BowedString.equal after secondStates[lane])

/// <summary>
/// The largest magnitude in a block.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The largest magnitude.</returns>
let private peakOf block = block |> Array.fold (fun peak each -> max peak (abs each)) 0.0f

/// <summary>
/// The largest magnitude in both rings of a string.
/// </summary>
/// <param name="state">The string.</param>
/// <returns>The largest magnitude.</returns>
let private ringsPeak state =
    let line, _, _, _ = BowedString.parts state
    peakOf line

/// <summary>
/// With the linear read, a decay below one and a loss within its range, no wave on either side of the bow ever exceeds twice the largest grip over one less the decay, and none on the nut side exceeds the largest grip times one plus the decay over one less the decay, whatever the bow's velocity, the contrast, the slip and the pitch (even a pitch that jumps at every sample): a wave leaving is the wave arriving from the other side, at most the largest wave of that side, plus a friction wave of at most the grip. The bound is exact in real numbers; the float32 sums are given a relative slack of 64 half-ulps over one less the decay, which they do not use up.
/// </summary>
[<Fact>]
let ``the waves never exceed the bound the grip and the decay give`` () =
    let count = 24000

    for decay in [ 0.5f; 0.9f; 0.99f ] do
        for contrast in [ 0.0f; 0.5f; 1.0f ] do
            for loss in [ 0.0f; 0.25f ] do
                for pitches in [ held count 196.0f; Array.init count (fun index -> if index % 2 = 0 then 120.0f else 2600.0f) ] do
                    let setting = settingOf ReadLinear loss decay 0.13f contrast 0.05f
                    let velocities = Array.init count (fun index -> float32 (3.0 * Math.Sin(float index / 800.0)))
                    let grips = Array.init count (fun index -> float32 (0.2 + 0.3 * unit 5 (index / 41)))
                    let largest = Array.max grips
                    let slack = 1.0f + 64.0f * 5.96e-8f / (1.0f - decay)
                    let bridgeBound = 2.0f * largest / (1.0f - decay) * slack
                    let nutBound = largest * (1.0f + decay) / (1.0f - decay) * slack
                    let block, state = filled setting velocities grips pitches (silent ())
                    let line, _, _, _ = BowedString.parts state
                    Assert.True(peakOf block <= bridgeBound, $"bridge side {peakOf block} above {bridgeBound}")
                    Assert.True(peakOf (Array.sub line capacity capacity) <= nutBound, $"nut side above {nutBound}")
                    Assert.True(peakOf block > 0.01f, "the bound is met by a silent string")

/// <summary>
/// When the bow is lifted (a grip of nought) the string only rings down: its largest wave never rises above what it was at the moment of lifting, with the linear read, any decay up to one and any pitch.
/// </summary>
[<Fact>]
let ``a string whose bow is lifted never rings louder than it was`` () =
    let setting = settingOf ReadLinear 0.2f 1.0f 0.1f 0.5f 0.1f
    let playing = 12000
    let velocities = held playing 1.0f
    let grips = held playing 0.5f
    let _, bowed = filled setting velocities grips (held playing 261.0f) (silent ())
    let before = ringsPeak bowed
    Assert.True(before > 0.1f, "the string did not start")

    let count = 12000
    let pitches = Array.init count (fun index -> if index % 3 = 0 then 100.0f else 2000.0f)
    let block, after = filled setting (held count 1.0f) (held count 0.0f) pitches bowed
    Assert.True(peakOf block <= before, $"the lifted string rang at {peakOf block} above {before}")
    Assert.True(ringsPeak after <= before, "the rings rose")

/// <summary>
/// The frequency, in hertz, of the strongest period of a block, found by the autocorrelation in float64 over the lags around the period asked and refined by a parabola through its peak.
/// </summary>
/// <param name="block">The block.</param>
/// <param name="hertz">The pitch asked.</param>
/// <returns>The frequency of the block.</returns>
let private sounding block hertz =
    let period = float rate / hertz
    let correlation lag =
        Seq.sum (seq { for index in 0 .. Array.length block - lag - 1 -> float (Array.item index block) * float (Array.item (index + lag) block) })

    let low = int (period * 0.9)
    let high = int (period * 1.1) + 1
    let best = [ low..high ] |> List.maxBy correlation
    let before, here, after = correlation (best - 1), correlation best, correlation (best + 1)
    let offset = 0.5 * (before - after) / (before - 2.0 * here + after)
    float rate / (float best + offset)

/// <summary>
/// A bow drawn steadily across the string makes it sound at the pitch the loop is tuned to, within half a percent (cubic read, a place of a tenth, a pitch of 220 hertz), from nothing and with no excitation.
/// </summary>
[<Fact>]
let ``a steady bow makes the string sound at the pitch asked`` () =
    let count = 24000
    let setting = settingOf ReadCubic 0.05f 0.995f 0.1f 0.3f 0.1f
    let block, _ = filled setting (speeding count 1.0f 2000) (held count 0.4f) (held count 220.0f) (silent ())
    let settled = Array.sub block 12000 12000
    Assert.True(peakOf settled > 0.2f, "the string did not start")
    let found = sounding settled 220.0
    Assert.True(abs (found / 220.0 - 1.0) < 0.005, $"the string sounds at {found} hertz")

/// <summary>
/// The size of the component of a block at a harmonic of a period of two hundred samples, from a sum in float64.
/// </summary>
/// <param name="block">The block, a whole number of periods long.</param>
/// <param name="harmonic">The number of the harmonic.</param>
/// <returns>The magnitude of the component.</returns>
let private partialSize block harmonic =
    let turn = 2.0 * Math.PI * float harmonic / 200.0
    let real = block |> Array.mapi (fun index each -> float each * Math.Cos(turn * float index)) |> Array.sum
    let imaginary = block |> Array.mapi (fun index each -> float each * Math.Sin(turn * float index)) |> Array.sum
    Math.Sqrt(real * real + imaginary * imaginary)

/// <summary>
/// With the bow at an eighth of the string and a grip inside the range in which a bow holds a string (Schelleng 1973, recalled), the wave that leaves towards the bridge settles into the motion Helmholtz found in 1863: a sawtooth, whose harmonics fall as one over their number. The period is two hundred samples (240 hertz at the rate of the tests), so that every delay is a whole number of samples; each of the second to the sixth harmonics is within a seventh of one over its number (the bow, at a place of an eighth, takes the eighth away).
/// </summary>
[<Fact>]
let ``a bow of the right grip makes the Helmholtz sawtooth`` () =
    let count = 8000
    let setting = settingOf ReadLinear 0.0f 0.995f 0.125f 0.3f 0.1f
    let block, _ = filled setting (speeding count 1.0f 2000) (held count 5.0f) (held count 240.0f) (silent ())
    let settled = Array.sub block 6000 800
    let first = partialSize settled 1
    Assert.True(first > 0.0, "no fundamental")

    for harmonic in 2..6 do
        let ratio = partialSize settled harmonic / first
        let wanted = 1.0 / float harmonic
        Assert.True(abs (ratio / wanted - 1.0) < 1.0 / 7.0, $"harmonic {harmonic} is {ratio} of the first and the sawtooth gives {wanted}")

/// <summary>
/// The setting is refused for a place, a contrast or a slip outside its range, every reason listed, and accepts the ends of the ranges.
/// </summary>
[<Fact>]
let ``the setting refuses each number outside its range`` () =
    let made place contrast slip =
        BowedString.setting rate ReadCubic 0.1f 0.99f 50.0f place contrast slip |> Result.map snd

    same (Ok 964) (made 0.03125f 0.0f 0.0009765625f)
    same (Ok 964) (made 0.5f 1.0f 1024.0f)
    same (Error [ PlaceOutsideRange(0.03f, 0.03125f, 0.5f) ]) (made 0.03f 0.5f 1.0f)
    same (Error [ PlaceOutsideRange(0.6f, 0.03125f, 0.5f) ]) (made 0.6f 0.5f 1.0f)
    same (Error [ ContrastOutsideRange(1.1f, 0.0f, 1.0f) ]) (made 0.1f 1.1f 1.0f)
    same (Error [ ContrastOutsideRange(-0.1f, 0.0f, 1.0f) ]) (made 0.1f -0.1f 1.0f)
    same (Error [ SlipOutsideRange(0.0f, 0.0009765625f, 1024.0f) ]) (made 0.1f 0.5f 0.0f)
    same (Error [ SlipOutsideRange(2000.0f, 0.0009765625f, 1024.0f) ]) (made 0.1f 0.5f 2000.0f)

    match made Single.NaN Single.NaN Single.NaN with
    | Error [ PlaceOutsideRange _; ContrastOutsideRange _; SlipOutsideRange _ ] -> ()
    | other -> Assert.Fail $"not-a-number was not refused three times: %A{other}"

    match BowedString.setting rate ReadCubic 0.3f 1.5f 50.0f 0.1f 0.5f 1.0f with
    | Error [ LossOutsideRange _; DecayOutsideRange _ ] -> ()
    | other -> Assert.Fail $"the string's own refusals were not listed: %A{other}"

/// <summary>
/// A call whose blocks differ in length, and a string that is too small, are refused as values.
/// </summary>
[<Fact>]
let ``blocks that differ and a ring that is too small are refused`` () =
    let setting = settingOf ReadCubic 0.1f 0.99f 0.1f 0.5f 0.1f
    same (Error(BowBlocksDiffer(3, 2))) (BowedString.fill setting [| 1.0f; 1.0f; 1.0f |] [| 1.0f; 1.0f |] [| 1.0f; 1.0f; 1.0f |] (silent ()) |> Result.map fst)
    same (Error(BowBlocksDiffer(3, 4))) (BowedString.fill setting [| 1.0f; 1.0f; 1.0f |] [| 1.0f; 1.0f; 1.0f |] [| 1.0f; 1.0f; 1.0f; 1.0f |] (silent ()) |> Result.map fst)
    same (Error(BowCapacityTooSmall 7)) (BowedString.create 7 |> Result.map ignore)
    same (Error(BowCapacityTooSmall 7)) (BowedString.restore (Array.zeroCreate 14) 0L 0.0f 0.0f |> Result.map ignore)
    same (Error(BowCapacityTooSmall 8)) (BowedString.restore (Array.zeroCreate 17) 0L 0.0f 0.0f |> Result.map ignore)

/// <summary>
/// A string rebuilt from its parts is the string.
/// </summary>
[<Fact>]
let ``a string rebuilt from its parts is the same string`` () =
    let setting = settingOf ReadCubic 0.1f 0.99f 0.1f 0.5f 0.1f
    let _, played = filled setting (held 500 0.8f) (held 500 0.5f) (held 500 300.0f) (silent ())
    let line, written, last, beforeLast = BowedString.parts played

    match BowedString.restore (Array.copy line) written last beforeLast with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok again ->
        same true (BowedString.equal played again)
        same capacity (BowedString.capacity again)
