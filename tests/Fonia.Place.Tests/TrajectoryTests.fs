[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.TrajectoryTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.PoseClockTests
open Fonia.Tests.Allocation

let unitMap = validMap milliseconds [ 0L, 0L; 1000L, 1000L ]

/// <summary>
/// A pose sample of the millisecond clock with no velocity.
/// </summary>
/// <param name="ticks">The tracker's ticks.</param>
/// <param name="pose">The pose.</param>
/// <returns>The sample, measured.</returns>
let sampleAt ticks pose =
    { SamplePose = pose
      SampleClock = milliseconds
      SampleTicks = ticks
      SampleKind = Measured
      SampleLinear = None
      SampleAngular = None }

/// <summary>
/// A pose at a place with an orientation.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <param name="orientation">The orientation.</param>
/// <returns>The pose.</returns>
let poseOf x y z orientation = { Position = placeAt x y z; Orientation = orientation }

/// <summary>
/// The history the test knows is valid.
/// </summary>
/// <param name="samples">The samples in the order of arrival.</param>
/// <returns>The history.</returns>
let historyOf samples =
    match PoseHistory.create milliseconds samples with
    | Ok history -> history
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The horizon the test knows is valid.
/// </summary>
/// <param name="seconds">The horizon in seconds.</param>
/// <returns>The horizon.</returns>
let horizon seconds =
    match Horizon.create seconds with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The trajectory the test knows is valid.
/// </summary>
/// <param name="seconds">The horizon in seconds.</param>
/// <param name="samples">The samples in the order of arrival.</param>
/// <param name="first">The first sample of the stretch.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The trajectory.</returns>
let trajectoryOf seconds samples first count =
    match Trajectory.over (horizon seconds) unitMap (historyOf samples) first count with
    | Ok trajectory -> trajectory
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The pose at a sample of a trajectory the test knows covers it.
/// </summary>
/// <param name="trajectory">The trajectory.</param>
/// <param name="sample">The sample.</param>
/// <returns>The pose.</returns>
let poseIn trajectory sample =
    match Trajectory.poseAt trajectory sample with
    | Some pose -> pose
    | None -> failwith $"no pose at {sample}"

/// <summary>
/// The seven parts of a pose as an array: the position, then the orientation.
/// </summary>
/// <param name="pose">The pose.</param>
/// <returns>The parts.</returns>
let partsOfPose pose = Array.append (coordinatesOf pose.Position) (partsOf pose.Orientation)

/// <summary>
/// The bit patterns of the seven parts of a pose, so that a comparison is exact and tells zeros apart.
/// </summary>
/// <param name="pose">The pose.</param>
/// <returns>The patterns.</returns>
let bitsOfPose pose = partsOfPose pose |> Array.map BitConverter.DoubleToInt64Bits

let quarter = orientation root 0.0 root 0.0
let first = sampleAt 100L (poseOf 0.0 0.0 0.0 Quaternion.identity)
let second = sampleAt 200L (poseOf 1.0 2.0 3.0 quarter)

/// <summary>
/// The velocity the test knows is valid.
/// </summary>
/// <param name="maker">The function that makes the velocity, linear or angular.</param>
/// <param name="x">The first part.</param>
/// <param name="y">The second part.</param>
/// <param name="z">The third part.</param>
/// <returns>The velocity.</returns>
let velocity maker x y z =
    match maker x y z with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A horizon is above zero and at most a quarter of a second, and the standard one is fifty milliseconds.
/// </summary>
[<Fact>]
let ``a horizon is above zero and at most a quarter of a second, and the standard one is fifty milliseconds`` () =
    same (Error(HorizonOutsideRange 0.0)) (Horizon.create 0.0)
    same (Error(HorizonOutsideRange 0.26)) (Horizon.create 0.26)
    same (Error(HorizonOutsideRange -1.0)) (Horizon.create -1.0)
    same true (Result.isOk (Horizon.create 0.25))
    same true (match Horizon.create nan with Error(HorizonOutsideRange value) -> value <> value | _ -> false)
    same (Horizon.create 0.05) (Ok Horizon.standard)

/// <summary>
/// A history keeps the samples of a clock in the order of their ticks, the later arrival winning a tie.
/// </summary>
[<Fact>]
let ``a history keeps the samples of a clock in the order of their ticks, the later arrival winning a tie`` () =
    let early = sampleAt 100L (poseOf 9.0 9.0 9.0 Quaternion.identity)
    let ordered = historyOf [ first; second ]
    same (PoseHistory.samples ordered) (PoseHistory.samples (historyOf [ second; first ]))
    same (PoseHistory.samples ordered) (PoseHistory.samples (historyOf [ early; second; first ]))
    same [ early; second ] (PoseHistory.samples (historyOf [ first; second; early ]))
    same milliseconds (PoseHistory.clockOf ordered)

/// <summary>
/// A history refuses a sample before zero and a sample of another clock.
/// </summary>
[<Fact>]
let ``a history refuses a sample before zero and a sample of another clock`` () =
    same (Error(SampleBeforeZero -1L)) (PoseHistory.create milliseconds [ first; sampleAt -1L first.SamplePose ])
    same (Error(SampleOnOtherClock 200L)) (PoseHistory.create milliseconds [ first; { second with SampleClock = nanoseconds } ])
    same (Ok(PoseHistory.samples (historyOf []))) (PoseHistory.create milliseconds [] |> Result.map PoseHistory.samples)

/// <summary>
/// Between two samples the position is a straight line and the orientation the eighth of a turn at the middle.
/// </summary>
[<Fact>]
let ``between two samples the position is a straight line and the orientation the eighth of a turn at the middle`` () =
    let trajectory = trajectoryOf 0.1 [ first; second ] 0L 400L
    let middle = poseIn trajectory 150L
    same [| 0.5; 1.0; 1.5 |] (coordinatesOf middle.Position)
    closeTo 3e-16 [| 0.9238795325112867; 0.0; 0.3826834323650898; 0.0 |] (partsOf middle.Orientation)
    closeTo 1e-15 [| 0.25; 0.5; 0.75 |] (coordinatesOf (poseIn trajectory 125L).Position)
    same true (turnBetween Quaternion.identity (poseIn trajectory 125L).Orientation < turnBetween Quaternion.identity middle.Orientation)

/// <summary>
/// At the samples the pose is the sample exactly, before the first it is the first, and a head with no velocity stays where it was left.
/// </summary>
[<Fact>]
let ``at the samples the pose is the sample exactly, before the first it is the first, and a head with no velocity stays where it was left`` () =
    let trajectory = trajectoryOf 0.1 [ first; second ] 0L 6000L
    same (bitsOfPose first.SamplePose) (bitsOfPose (poseIn trajectory 100L))
    same (bitsOfPose first.SamplePose) (bitsOfPose (poseIn trajectory 0L))
    same (bitsOfPose first.SamplePose) (bitsOfPose (poseIn trajectory 99L))
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 200L))
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 201L))
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 5999L))

/// <summary>
/// The pieces record which samples bracketed the stretch and why a pose is held.
/// </summary>
[<Fact>]
let ``the pieces record which samples bracketed the stretch and why a pose is held`` () =
    let pieces = Trajectory.pieces (trajectoryOf 0.1 [ first; second ] 50L 200L)

    match pieces with
    | [ before; between; held ] ->
        same (50L, 100L) (before.From, before.Until)
        same (100L, 200L) (between.From, between.Until)
        same (200L, 250L) (held.From, held.Until)
        same true (match before.PieceRule with BeforeFirst(_, 100L) -> true | _ -> false)
        same true (match between.PieceRule with Between leg -> leg.EarlierTicks = 100L && leg.LaterTicks = 200L | _ -> false)
        same true (match held.PieceRule with HeldAfter found -> found.HeldBecause = NoVelocityGiven && found.HeldTicks = 200L | _ -> false)
        same 0.0 (Piece.ageSeconds between 150L)
        same 0.0 (Piece.ageSeconds before 60L)
        same true (abs (Piece.ageSeconds held 249L - 0.049) < 1e-15)
    | other -> Assert.Fail $"expected three pieces, got {List.length other}"

/// <summary>
/// A head with velocity goes on to the horizon with its velocity fading to nothing and is held there.
/// </summary>
[<Fact>]
let ``a head with velocity goes on to the horizon with its velocity fading to nothing and is held there`` () =
    let moving =
        { second with
            SampleLinear = Some(velocity Velocity.linear 1.0 0.0 0.0)
            SampleAngular = Some(velocity Velocity.angular 0.0 2.0 0.0) }

    let trajectory = trajectoryOf 0.1 [ first; moving ] 150L 1000L
    let at250 = poseIn trajectory 250L
    closeTo 1e-15 [| 1.0375; 2.0; 3.0 |] (coordinatesOf at250.Position)
    let atHorizon = poseIn trajectory 300L
    closeTo 1e-15 [| 1.05; 2.0; 3.0 |] (coordinatesOf atHorizon.Position)
    same (bitsOfPose atHorizon) (bitsOfPose (poseIn trajectory 1000L))
    let turn = Quaternion.turned (0.0, 2.0, 0.0) 0.05 quarter
    closeTo 1e-15 (partsOf turn) (partsOf atHorizon.Orientation)
    closeTo 1e-15 (partsOf (Quaternion.turned (0.0, 2.0, 0.0) 0.0375 quarter)) (partsOf at250.Orientation)
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 200L))

    match Trajectory.pieces trajectory |> List.map _.PieceRule with
    | [ Between _; Coasting coast; HeldAfter held ] ->
        same 0.1 coast.HorizonSeconds
        same 1000.0 coast.SamplesInSecond
        same true (held.HeldBecause = HorizonReached)
        same 0.0 (Piece.ageSeconds (List.item 1 (Trajectory.pieces trajectory)) 200L)
        same true (abs (Piece.ageSeconds (List.item 1 (Trajectory.pieces trajectory)) 250L - 0.05) < 1e-15)
        same true (abs (Piece.ageSeconds (List.item 2 (Trajectory.pieces trajectory)) 1000L - 0.8) < 1e-15)
    | _ -> Assert.Fail "expected between, coasting, held"

/// <summary>
/// The extrapolation is held at once when the velocity is not given or the last pose was predicted.
/// </summary>
[<Fact>]
let ``the extrapolation is held at once when the velocity is not given or the last pose was predicted`` () =
    let linear = Some(velocity Velocity.linear 1.0 0.0 0.0)
    let predicted = { second with SampleKind = Predicted; SampleLinear = linear }
    let trajectory = trajectoryOf 0.1 [ first; predicted ] 0L 1000L
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 250L))

    match List.last (Trajectory.pieces trajectory) |> _.PieceRule with
    | HeldAfter held -> same true (held.HeldBecause = LastWasPredicted)
    | _ -> Assert.Fail "expected held"

    let onlyLinear = trajectoryOf 0.1 [ first; { second with SampleLinear = linear } ] 0L 1000L
    same (partsOf quarter) (partsOf (poseIn onlyLinear 300L).Orientation)
    same (partsOf quarter) (partsOf (poseIn onlyLinear 250L).Orientation)
    closeTo 1e-15 [| 1.0375 |] (Array.take 1 (coordinatesOf (poseIn onlyLinear 250L).Position))

/// <summary>
/// A head that stops has a zero velocity and stays where it is.
/// </summary>
[<Fact>]
let ``a head that stops has a zero velocity and stays where it is`` () =
    let stopped =
        { second with
            SampleLinear = Some(velocity Velocity.linear 0.0 0.0 0.0)
            SampleAngular = Some(velocity Velocity.angular 0.0 0.0 0.0) }

    let trajectory = trajectoryOf 0.1 [ first; stopped ] 150L 400L
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 250L))
    same (bitsOfPose second.SamplePose) (bitsOfPose (poseIn trajectory 549L))

/// <summary>
/// The extrapolation never goes beyond the horizon whatever the velocity.
/// </summary>
[<Fact>]
let ``the extrapolation never goes beyond the horizon whatever the velocity`` () =
    let fast =
        { second with
            SampleLinear = Some(velocity Velocity.linear 1000.0 0.0 0.0)
            SampleAngular = Some(velocity Velocity.angular 20.0 0.0 0.0) }

    let trajectory = trajectoryOf 0.05 [ first; fast ] 0L 100000L
    let farthest = poseIn trajectory 99999L
    same true (abs ((coordinatesOf farthest.Position)[0] - 1.0 - 25.0) < 1e-9)
    same (bitsOfPose (poseIn trajectory 300L)) (bitsOfPose farthest)
    same (bitsOfPose (poseIn trajectory 1000L)) (bitsOfPose farthest)

/// <summary>
/// The velocity fades linearly so the displacement is monotone and has no jump at the horizon.
/// </summary>
[<Fact>]
let ``the velocity fades linearly so the displacement is monotone and has no jump at the horizon`` () =
    let moving = { second with SampleLinear = Some(velocity Velocity.linear 1.0 0.0 0.0) }
    let trajectory = trajectoryOf 0.1 [ first; moving ] 200L 300L
    let positions = [ 200L .. 499L ] |> List.map (fun sample -> (coordinatesOf (poseIn trajectory sample).Position)[0])
    same true (List.pairwise positions |> List.forall (fun (before, after) -> after >= before))
    same true (List.pairwise positions |> List.forall (fun (before, after) -> after - before <= 0.001 + 1e-12))
    same true (List.pairwise positions |> List.map (fun (before, after) -> after - before) |> List.pairwise |> List.forall (fun (earlier, later) -> later <= earlier + 1e-15))

/// <summary>
/// Samples that arrive out of order or twice, or are older than the stretch, make the same trajectory.
/// </summary>
[<Fact>]
let ``samples that arrive out of order or twice, or are older than the stretch, make the same trajectory`` () =
    let reference = trajectoryOf 0.1 [ first; second ] 0L 400L
    let shuffled = trajectoryOf 0.1 [ second; first ] 0L 400L
    let ancient = sampleAt 0L (poseOf 50.0 50.0 50.0 (orientation 0.0 1.0 0.0 0.0))
    let withAncient = trajectoryOf 0.1 [ ancient; first; second ] 100L 300L
    let corrected = trajectoryOf 0.1 [ sampleAt 100L (poseOf 7.0 7.0 7.0 Quaternion.identity); first; second ] 0L 400L

    for sample in 0L .. 399L do
        same (bitsOfPose (poseIn reference sample)) (bitsOfPose (poseIn shuffled sample))
        same (bitsOfPose (poseIn reference sample)) (bitsOfPose (poseIn corrected sample))

    for sample in 100L .. 399L do
        same (bitsOfPose (poseIn reference sample)) (bitsOfPose (poseIn withAncient sample))

/// <summary>
/// A tracker in nanoseconds gives the same trajectory as one in milliseconds.
/// </summary>
[<Fact>]
let ``a tracker in nanoseconds gives the same trajectory as one in milliseconds`` () =
    let map = validMap nanoseconds [ 0L, 0L; 1_000_000_000L, 1000L ]

    let inNanoseconds samples =
        samples |> List.map (fun sample -> { sample with SampleClock = nanoseconds; SampleTicks = sample.SampleTicks * 1_000_000L })

    let history = match PoseHistory.create nanoseconds (inNanoseconds [ first; second ]) with Ok found -> found | Error fault -> failwith $"refused: %A{fault}"

    match Trajectory.over (horizon 0.1) map history 0L 400L with
    | Ok fast ->
        let slow = trajectoryOf 0.1 [ first; second ] 0L 400L
        for sample in [ 0L; 50L; 100L; 101L; 150L; 175L; 199L; 250L ] do
            closeTo 1e-9 (partsOfPose (poseIn slow sample)) (partsOfPose (poseIn fast sample))
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The faults are values for no samples, another clock and a stretch that is not one.
/// </summary>
[<Fact>]
let ``the faults are values for no samples, another clock and a stretch that is not one`` () =
    let empty = historyOf []
    same (Error NoPoseSamples) (Trajectory.over Horizon.standard unitMap empty 0L 10L |> Result.map Trajectory.pieces)
    let other = validMap nanoseconds [ 0L, 0L; 1_000_000_000L, 1000L ]
    same (Error MapAndHistoryDisagreeOnClock) (Trajectory.over Horizon.standard other (historyOf [ first ]) 0L 10L |> Result.map Trajectory.pieces)
    same (Error(StretchNotValid(-1L, 10L))) (Trajectory.over Horizon.standard unitMap (historyOf [ first ]) -1L 10L |> Result.map Trajectory.pieces)
    same (Error(StretchNotValid(0L, -1L))) (Trajectory.over Horizon.standard unitMap (historyOf [ first ]) 0L -1L |> Result.map Trajectory.pieces)
    same (Error(StretchNotValid(Int64.MaxValue, 2L))) (Trajectory.over Horizon.standard unitMap (historyOf [ first ]) Int64.MaxValue 2L |> Result.map Trajectory.pieces)
    same (Ok []) (Trajectory.over Horizon.standard unitMap (historyOf [ first ]) 50L 0L |> Result.map Trajectory.pieces)
    same None (Trajectory.poseAt (trajectoryOf 0.1 [ first ] 10L 5L) 15L)
    same None (Trajectory.poseAt (trajectoryOf 0.1 [ first ] 10L 5L) 9L)

/// <summary>
/// A sample that is mapped out of the range of the sample clock is refused with its ticks.
/// </summary>
[<Fact>]
let ``a sample that is mapped out of the range of the sample clock is refused with its ticks`` () =
    let far = sampleAt Int64.MaxValue first.SamplePose
    same (Error(PositionOutsideRange Int64.MaxValue)) (Trajectory.over Horizon.standard unitMap (historyOf [ first; far ]) 0L 10L |> Result.map Trajectory.pieces)

/// <summary>
/// Cutting a stretch in two gives the same poses bit for bit, as does replaying it.
/// </summary>
[<Fact>]
let ``cutting a stretch in two gives the same poses bit for bit, as does replaying it`` () =
    let random = Random 21
    for _ in 1..60 do
        let ticks = [ 1..8 ] |> List.scan (fun at _ -> at + int64 (random.Next(1, 90))) (int64 (random.Next(0, 80))) |> List.tail
        let draw () = random.NextDouble() * 4.0 - 2.0

        let samples =
            ticks
            |> List.map (fun at ->
                { sampleAt at (poseOf (draw ()) (draw ()) (draw ()) (drawnOrientation random.NextDouble)) with
                    SampleKind = if random.Next 5 = 0 then Predicted else Measured
                    SampleLinear = if random.Next 2 = 0 then Some(velocity Velocity.linear (draw ()) (draw ()) (draw ())) else None
                    SampleAngular = if random.Next 2 = 0 then Some(velocity Velocity.angular (draw ()) (draw ()) (draw ())) else None })

        let last = List.last ticks
        let whole = trajectoryOf 0.1 samples 0L (last + 400L)
        let cut = int64 (random.Next(1, int last + 300))
        let replay = trajectoryOf 0.1 samples 0L (last + 400L)
        let left = trajectoryOf 0.1 samples 0L cut
        let right = trajectoryOf 0.1 (List.rev samples) cut (last + 400L - cut)

        for sample in 0L .. last + 399L do
            let there = poseIn whole sample
            let piece = if sample < cut then poseIn left sample else poseIn right sample
            same (bitsOfPose there) (bitsOfPose piece)
            same true (abs (Array.sumBy (fun part -> part * part) (partsOf there.Orientation) - 1.0) < 4e-15)
            same (bitsOfPose there) (bitsOfPose (poseIn replay sample))

/// <summary>
/// The poses are continuous from one sample to the next across every piece.
/// </summary>
[<Fact>]
let ``the poses are continuous from one sample to the next across every piece`` () =
    let random = Random 24
    for _ in 1..40 do
        let ticks = [ 1..6 ] |> List.scan (fun at _ -> at + int64 (random.Next(20, 90))) 100L |> List.tail
        let draw () = random.NextDouble() * 0.2 - 0.1

        let samples =
            ticks
            |> List.map (fun at ->
                { sampleAt at (poseOf (draw ()) (draw ()) (draw ()) (turnAbout (draw ()) 0.0 1.0 0.0)) with
                    SampleLinear = Some(velocity Velocity.linear (draw ()) (draw ()) (draw ()))
                    SampleAngular = Some(velocity Velocity.angular (draw ()) (draw ()) (draw ())) })

        let trajectory = trajectoryOf 0.1 samples 0L 1200L

        for sample in 1L .. 1199L do
            let before, after = poseIn trajectory (sample - 1L), poseIn trajectory sample
            closeTo 0.06 (coordinatesOf before.Position) (coordinatesOf after.Position)
            same true (turnBetween before.Orientation after.Orientation < 0.1)

/// <summary>
/// A piece's pose does not allocate when it is found.
/// </summary>
[<Fact>]
let ``a piece's pose does not allocate when it is found`` () =
    let trajectory = trajectoryOf 0.1 [ first; { second with SampleLinear = Some(velocity Velocity.linear 1.0 0.0 0.0) } ] 0L 1000L
    let pieces = Trajectory.pieces trajectory
    let evaluate () =
        let mutable total = 0.0
        for piece in pieces do
            for sample in piece.From .. piece.Until - 1L do
                let (Quaternion.Components(w, _, _, _)) = (Piece.poseAt piece sample).Orientation
                total <- total + w
        total
    let total = ref 0.0
    same 0L (bytesOf (fun () -> total.Value <- evaluate ()))
    same true (total.Value > 0.0)

let sessionSamples =
    let make ticks kind position (w, x, y, z) linear angular =
        let (px, py, pz) = position
        { sampleAt ticks (poseOf px py pz (orientation w x y z)) with
            SampleClock = clockOf "test-microseconds" 1_000_000L
            SampleKind = kind
            SampleLinear = linear |> Option.map (fun (a, b, c) -> velocity Velocity.linear a b c)
            SampleAngular = angular |> Option.map (fun (a, b, c) -> velocity Velocity.angular a b c) }

    [ make 280_000L Measured (0.5, 1.60, -0.3) (-0.9700, -0.1000, -0.2000, -0.0800) None None
      make 190_000L Measured (9.0, 9.0, 9.0) (1.0, 0.0, 0.0, 0.0) None None
      make 100_000L Measured (0.0, 1.6, 0.0) (0.9950, 0.0500, 0.0750, 0.0300) None None
      make 370_000L Measured (0.6, 1.58, -0.35) (0.9500, 0.2000, 0.2500, 0.0500) (Some(0.1, 0.0, 0.0)) (Some(0.2, 0.2, 0.0))
      make 190_000L Measured (0.3, 1.62, -0.1) (0.9800, 0.0900, 0.1200, 0.0600) (Some(0.5, 0.1, -0.2)) (Some(0.1, -0.4, 0.05)) ]

let sessionClock = clockOf "test-microseconds" 1_000_000L

let sessionMap = validMap sessionClock [ 0L, 0L; 500_000L, 24_001L; 2_000_000L, 96_010L ]

/// <summary>
/// The clock map of the fixed session hashes to the stored hash of the independent evaluation.
/// </summary>
[<Fact>]
let ``the clock map of the fixed session hashes to the stored hash of the independent evaluation`` () =
    let ticks = [ 0L; 1L; 250_000L; 500_000L; 2_000_000L; 3_000_000L; 123_456_789L ]
    let bytes = ticks |> List.toArray |> Array.collect (fun at -> BitConverter.GetBytes(BitConverter.DoubleToInt64Bits(ClockMap.samplePosition sessionMap at)))
    same (storedHash "place-clock-map") (Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant())

/// <summary>
/// The trajectory of the fixed session hashes to the stored hash of the independent evaluation.
/// </summary>
[<Fact>]
let ``the trajectory of the fixed session hashes to the stored hash of the independent evaluation`` () =
    let history =
        match PoseHistory.create sessionClock sessionSamples with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    match Trajectory.over Horizon.standard sessionMap history 4000L 17000L with
    | Ok trajectory ->
        let bytes =
            [| 4000L .. 20999L |]
            |> Array.collect (fun sample -> bitsOfPose (poseIn trajectory sample) |> Array.collect BitConverter.GetBytes)

        same (storedHash "place-trajectory") (Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant())

        match Trajectory.pieces trajectory |> List.map _.PieceRule with
        | BeforeFirst _ :: _ as rules ->
            same true (rules |> List.exists (function Between _ -> true | _ -> false))
            same true (rules |> List.exists (function Coasting _ -> true | _ -> false))
            same true (match List.last rules with HeldAfter held -> held.HeldBecause = HorizonReached | _ -> false)
        | _ -> Assert.Fail "expected the session to start before its first pose"
    | Error fault -> Assert.Fail $"refused: %A{fault}"
