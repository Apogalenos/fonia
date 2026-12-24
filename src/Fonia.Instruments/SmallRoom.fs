module internal Fonia.Instruments.SmallRoom

open System
open System.Runtime.Intrinsics
open Fonia.Instruments.Signal
open Fonia.Instruments.Numbers

/// <summary>Samples without their lows, cut by 24 decibels an octave.</summary>
/// <param name="hertz">The corner, where 3 decibels are gone.</param>
/// <param name="samples">The samples.</param>
/// <returns>What lies above it.</returns>
/// <remarks>Two sections after Butterworth, by the bilinear transform.</remarks>
let withoutLows hertz samples =
    let k = tan (Math.PI * hertz / sampleRate)

    let above damped =
        let over = 1.0 + damped * k + k * k
        section (struct (1.0 / over, -2.0 / over, 1.0 / over)) (struct (2.0 * (k * k - 1.0) / over, (1.0 - damped * k + k * k) / over))

    samples |> above (2.0 * cos (Math.PI / 8.0)) |> above (2.0 * sin (Math.PI / 8.0))

/// <summary>A lift around a frequency.</summary>
/// <param name="hertz">The frequency.</param>
/// <param name="decibels">The lift.</param>
/// <param name="narrow">The frequency over the width.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples with it.</returns>
let lifted hertz decibels narrow samples =
    let root = gainOf (decibels / 2.0)
    let angle = tau * hertz / sampleRate
    let alpha = sin angle / (2.0 * narrow)
    let over = 1.0 + alpha / root

    section
        (struct ((1.0 + alpha * root) / over, -2.0 * cos angle / over, (1.0 - alpha * root) / over))
        (struct (-2.0 * cos angle / over, (1.0 - alpha / root) / over))
        samples

/// <summary>A lift of everything above a frequency.</summary>
/// <param name="hertz">The frequency.</param>
/// <param name="decibels">The lift.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples with it.</returns>
let brightened hertz decibels samples =
    let root = gainOf (decibels / 2.0)
    let k = tan (Math.PI * hertz / sampleRate)
    let bent = sqrt (2.0 * root) * k
    let over = 1.0 + bent + root * k * k

    section
        (struct ((root * root + root * bent + root * k * k) / over, 2.0 * (root * k * k - root * root) / over, (root * root - root * bent + root * k * k) / over))
        (struct (2.0 * (root * k * k - 1.0) / over, (1.0 - bent + root * k * k) / over))
        samples

/// <summary>A small room with a drum and a microphone in it.</summary>
type Room =
    {
        /// The length, the width and the height in metres.
        Sides: struct (float * float * float)
        /// Where the drum stands.
        Source: struct (float * float * float)
        /// Where the room is heard.
        Listener: struct (float * float * float)
        /// The part of a sound's pressure that a wall sends back.
        Return: float
        /// The seconds after which nothing more is counted.
        Longest: float
        /// The metres to the near microphone, against which the walls are measured.
        Close: float
    }

/// <summary>One image of a source behind the walls of a box, along one side.</summary>
[<Struct>]
type private Image =
    {
        /// The metres from the listener.
        Off: float
        /// The number of walls it was thrown back by.
        Bounces: int
    }

/// <summary>The images of a source along one side of a box.</summary>
/// <param name="reach">How far away they are still counted, in metres.</param>
/// <param name="side">The length of the side.</param>
/// <param name="source">Where the source stands.</param>
/// <param name="listener">Where it is heard.</param>
/// <returns>The images.</returns>
let private images reach side source listener =
    let most = int (reach / side / 2.0) + 1

    [| -most .. most |]
    |> Array.collect (fun turn ->
        [| { Off = 2.0 * float turn * side + source - listener; Bounces = abs (2 * turn) }
           { Off = 2.0 * float turn * side - source - listener; Bounces = abs (2 * turn - 1) } |])

/// <summary>What the walls of a room send back of a single sample.</summary>
/// <param name="room">The room.</param>
/// <returns>The samples, the direct sound not among them.</returns>
/// <remarks>The images of the source behind the walls of a box, after Allen and Berkley (1979). Each image is shifted by up to a few centimetres, since no wall is quite flat; what a run of ten milliseconds has in common is taken off, so that the walls add no pressure that stands still.</remarks>
let answer room =
    let struct (length, width, height) = room.Sides
    let struct (sx, sy, sz) = room.Source
    let struct (lx, ly, lz) = room.Listener
    let count = samplesIn room.Longest
    let reach = room.Longest * Membrane.airSpeed + 5.0
    let direct = sqrt ((sx - lx) ** 2.0 + (sy - ly) ** 2.0 + (sz - lz) ** 2.0)
    let across, upwards = images reach width sy ly, images reach height sz lz

    let arrivals =
        images reach length sx lx
        |> Array.Parallel.collect (fun x ->
            Array.allPairs across upwards
            |> Array.choose (fun (y, z) ->
                let far = sqrt (x.Off * x.Off + y.Off * y.Off + z.Off * z.Off)
                let at = (far + 0.06 * chance (int (far * 1000.0)) - direct) / Membrane.airSpeed * sampleRate

                match x.Bounces + y.Bounces + z.Bounces with
                | bounces when bounces > 0 && at < float (count - 2) -> Some(struct (at, room.Return ** float bounces * room.Close / far))
                | _ -> None))

    let sum = Array.zeroCreate count

    arrivals
    |> Array.iter (fun struct (at, strength) ->
        let first = int at
        let part = at - float first
        Array.set sum first (sum[first] + strength * (1.0 - part))
        Array.set sum (first + 1) (sum[first + 1] + strength * part))

    let half = samplesIn 0.005
    let running = sum |> Array.scan (+) 0.0

    sum
    |> Array.mapi (fun index sample ->
        let low, high = max 0 (index - half), min count (index + half)
        let fading = 0.5 + 0.5 * cos (Math.PI * float index / float count)
        fading * (sample - (running[high] - running[low]) / float (high - low)))

/// <summary>A sum of products of a filter, laid out in eights, with samples from a place on.</summary>
/// <param name="taps">The filter.</param>
/// <param name="samples">The samples.</param>
/// <param name="start">The place.</param>
/// <param name="index">The next vector of the filter.</param>
/// <param name="one">The sum of every other vector so far.</param>
/// <param name="two">The sum of the vectors between.</param>
/// <returns>The sum.</returns>
let rec private overlapped taps samples start index one two =
    match index + 1 < Array.length taps with
    | false -> Vector256.Sum<float32> (one + two)
    | true ->
        let near = Vector256.Create<float32>(values = samples, index = start + 8 * index)
        let next = Vector256.Create<float32>(values = samples, index = start + 8 * index + 8)
        overlapped taps samples start (index + 2) (one + Array.get taps index * near) (two + Array.get taps (index + 1) * next)

/// <summary>What the walls of a room send back of samples.</summary>
/// <param name="walls">What they send back of a single sample.</param>
/// <param name="samples">The samples.</param>
/// <returns>The samples that come back, longer by the answer of the walls.</returns>
let returned walls samples =
    let long = (Array.length walls + 15) / 16 * 16
    let taps = Array.append (Array.zeroCreate (long - Array.length walls)) (Array.rev walls) |> inEights
    let ahead = Array.concat [ Array.zeroCreate long; Array.map ((*) 1.0 >> float32) samples; Array.zeroCreate long ]

    Array.Parallel.init (Array.length samples + long) (fun index ->
        float (overlapped taps ahead (index + 1) 0 Vector256.Zero Vector256.Zero))
