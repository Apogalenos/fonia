namespace Fonia.Patch

open System.Security.Cryptography
open Fonia.Kernels
open Fonia.Primitives

module PatchHash =

    /// <summary>
    /// The four bytes of an unsigned 32-bit number, least significant first.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The bytes.</returns>
    let private unsigned32 value =
        let word = value + 0u
        [| byte word; byte (word >>> 8); byte (word >>> 16); byte (word >>> 24) |]

    /// <summary>
    /// The eight bytes of an unsigned 64-bit number, least significant first.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The bytes.</returns>
    let private unsigned64 value =
        let word = value + 0UL
        Array.init 8 (fun index -> byte (word >>> (8 * index)))

    /// <summary>
    /// The bytes of a count or an index: an unsigned 32-bit number.
    /// </summary>
    /// <param name="value">The whole number, never negative in a patch.</param>
    /// <returns>The bytes.</returns>
    let private whole value = unsigned32 (uint32 value)

    /// <summary>
    /// The bytes of a list: its length, then each element.
    /// </summary>
    /// <param name="encode">How an element is written.</param>
    /// <param name="items">The elements.</param>
    /// <returns>The bytes.</returns>
    let private listed encode items =
        Array.concat (whole (List.length items) :: List.map encode items)

    /// <summary>
    /// The bytes of a string: the number of UTF-16 code units, then each unit, least significant byte first.
    /// </summary>
    /// <param name="text">The string.</param>
    /// <returns>The bytes.</returns>
    let private textBytes text =
        let units =
            text
            |> Seq.collect (fun unit -> [ byte unit; byte (uint16 unit >>> 8) ])
            |> Seq.toArray

        Array.append (whole (String.length text)) units

    /// <summary>
    /// The bytes of a key: its name, then its copy number.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <returns>The bytes.</returns>
    let private keyBytes key =
        match key with
        | NodeKey.NodeKey(name, copy) -> Array.append (textBytes name) (whole copy)

    /// <summary>
    /// The bytes of a single-precision value: its bit pattern.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The bytes.</returns>
    let private real32Bytes real = unsigned32 (Real32.bits real)

    /// <summary>
    /// The bytes of a double-precision value: its bit pattern.
    /// </summary>
    /// <param name="real">The value.</param>
    /// <returns>The bytes.</returns>
    let private real64Bytes real = unsigned64 (Real64.bits real)

    /// <summary>
    /// The bytes of a line.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <returns>The bytes.</returns>
    let private lineBytes line =
        match line with
        | { Line.StartTime = startTime
            StartValue = startValue
            EndTime = endTime
            EndValue = endValue } ->
            Array.concat [ real64Bytes startTime; real64Bytes startValue; real64Bytes endTime; real64Bytes endValue ]

    /// <summary>
    /// The bytes of a tuning: a tag, then the hertz or the line.
    /// </summary>
    /// <param name="tuning">The tuning.</param>
    /// <returns>The bytes.</returns>
    let private tuningBytes tuning =
        match tuning with
        | Tuning.Steady hertz -> Array.append [| 0uy |] (real64Bytes hertz)
        | Tuning.Sweeping line -> Array.append [| 1uy |] (lineBytes line)
        | Tuning.Driven -> [| 2uy |]

    /// <summary>
    /// The bytes of a loudness: a tag, then the level or the line.
    /// </summary>
    /// <param name="loudness">The loudness.</param>
    /// <returns>The bytes.</returns>
    let private loudnessBytes loudness =
        match loudness with
        | Loudness.Constant level -> Array.append [| 0uy |] (real32Bytes level)
        | Loudness.Moving line -> Array.append [| 1uy |] (lineBytes line)

    /// <summary>
    /// The bytes of a partial of a bank.
    /// </summary>
    /// <param name="partial">The partial.</param>
    /// <returns>The bytes.</returns>
    let private partialBytes partial =
        Array.concat [ tuningBytes partial.Tuning; loudnessBytes partial.Loudness; unsigned32 partial.StartSteps ]

    /// <summary>
    /// The bytes of a segment of an envelope.
    /// </summary>
    /// <param name="segment">The segment.</param>
    /// <returns>The bytes.</returns>
    let private segmentBytes segment =
        match segment with
        | { TimedSegment.StartTime = startTime
            EndTime = endTime
            Movement = movement } ->
            let moved =
                match movement with
                | Movement.Straight(startValue, endValue) ->
                    Array.concat [ [| 0uy |]; real64Bytes startValue; real64Bytes endValue ]
                | Movement.Exponential(startValue, octaves) ->
                    Array.concat [ [| 1uy |]; real64Bytes startValue; real64Bytes octaves ]

            Array.concat [ real64Bytes startTime; real64Bytes endTime; moved ]

    /// <summary>
    /// The bytes of a biquad response: its tag, then its fields.
    /// </summary>
    /// <param name="response">The response.</param>
    /// <returns>The bytes.</returns>
    let private responseBytes response =
        match response with
        | BiquadResponse.Lowpass(cutOff, quality) ->
            Array.concat [ [| 0uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.Highpass(cutOff, quality) ->
            Array.concat [ [| 1uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.BandpassSkirt(cutOff, quality) ->
            Array.concat [ [| 2uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.BandpassPeak(cutOff, quality) ->
            Array.concat [ [| 3uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.Notch(cutOff, quality) ->
            Array.concat [ [| 4uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.Allpass(cutOff, quality) ->
            Array.concat [ [| 5uy |]; real64Bytes cutOff; real64Bytes quality ]
        | BiquadResponse.Peaking(cutOff, quality, gainDb) ->
            Array.concat [ [| 6uy |]; real64Bytes cutOff; real64Bytes quality; real64Bytes gainDb ]
        | BiquadResponse.Lowshelf(cutOff, gainDb) ->
            Array.concat [ [| 7uy |]; real64Bytes cutOff; real64Bytes gainDb ]
        | BiquadResponse.Highshelf(cutOff, gainDb) ->
            Array.concat [ [| 8uy |]; real64Bytes cutOff; real64Bytes gainDb ]

    /// <summary>
    /// The bytes of a shaper curve: its tag.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>The bytes.</returns>
    let private curveBytes curve =
        match curve with
        | HyperbolicTangentCurve -> [| 0uy |]
        | RationalCurve -> [| 1uy |]
        | CubicCurve -> [| 2uy |]
        | HardClipCurve -> [| 3uy |]

    /// <summary>
    /// The bytes of a parameter's role: its tag, the declaration order of the closed set.
    /// </summary>
    /// <param name="role">The role.</param>
    /// <returns>The bytes.</returns>
    let private roleBytes role =
        match role with
        | Level -> [| 0uy |]
        | Factor -> [| 1uy |]
        | Depth -> [| 2uy |]
        | ModulationIndex -> [| 3uy |]
        | Frequency -> [| 4uy |]
        | FrequencyFrom -> [| 5uy |]
        | FrequencyTo -> [| 6uy |]
        | LevelFrom -> [| 7uy |]
        | LevelTo -> [| 8uy |]
        | ValueFrom -> [| 9uy |]
        | ValueTo -> [| 10uy |]
        | OctaveSpan -> [| 11uy |]
        | StartSteps -> [| 12uy |]
        | AudioInput -> [| 13uy |]

    /// <summary>
    /// The bytes of a level follower's form: its tag.
    /// </summary>
    /// <param name="form">The form.</param>
    /// <returns>The bytes.</returns>
    let private formBytes form =
        match form with
        | FollowerForm.Decoupled -> [| 0uy |]
        | FollowerForm.Branching -> [| 1uy |]

    /// <summary>
    /// The bytes of a gain curve's ratio: its tag, then the number for a finite ratio.
    /// </summary>
    /// <param name="ratio">The ratio setting.</param>
    /// <returns>The bytes.</returns>
    let private ratioBytes ratio =
        match ratio with
        | RatioSetting.Finite value -> Array.append [| 0uy |] (real32Bytes value)
        | RatioSetting.Limiting -> [| 1uy |]

    /// <summary>
    /// The bytes of a state-variable filter's output: its tag.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The bytes.</returns>
    let private outputBytes output =
        match output with
        | LowPassOutput -> [| 0uy |]
        | BandPassOutput -> [| 1uy |]
        | HighPassOutput -> [| 2uy |]

    /// <summary>
    /// The bytes of a primitive: its tag, then its parameters.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The bytes.</returns>
    /// <remarks>
    /// A tag is written once and never changes or is reused; a primitive added later takes the next number never used.
    /// </remarks>
    let private primBytes prim =
        match prim with
        | Prim.ModulatedDelay(key, least, greatest) ->
            Array.concat [ [| 17uy |]; keyBytes key; real64Bytes least; real64Bytes greatest ]
        | Prim.SampleSource clip ->
            Array.concat
                [ [| 27uy |]
                  whole (Clip.rate clip)
                  whole (Clip.length clip)
                  Array.init (4 * Clip.length clip) (fun index ->
                      byte (Clip.patternAt (index / 4) clip >>> (8 * (index % 4)))) ]
        | Prim.Biquad(key, response) -> Array.concat [ [| 18uy |]; keyBytes key; responseBytes response ]
        | Prim.OnePole(key, hertz) -> Array.concat [ [| 30uy |]; keyBytes key; real32Bytes hertz ]
        | Prim.StateVariableFilter(key, output, quality) ->
            Array.concat [ [| 28uy |]; keyBytes key; outputBytes output; real64Bytes quality ]
        | Prim.Shaper curve -> Array.append [| 20uy |] (curveBytes curve)
        | Prim.Quantiser bits -> Array.concat [ [| 21uy |]; unsigned32 (uint32 bits) ]
        | Prim.StringLoop(key, read, loss, decay, lowest) ->
            let readByte =
                match read with
                | ReadLinear -> 0uy
                | ReadCubic -> 1uy

            Array.concat [ [| 32uy |]; keyBytes key; [| readByte |]; real32Bytes loss; real32Bytes decay; real32Bytes lowest ]
        | Prim.ShapedString(key, read, loss, decay, lowest, drive) ->
            let readByte =
                match read with
                | ReadLinear -> 0uy
                | ReadCubic -> 1uy

            Array.concat
                [ [| 35uy |]
                  keyBytes key
                  [| readByte |]
                  real32Bytes loss
                  real32Bytes decay
                  real32Bytes lowest
                  real32Bytes drive ]
        | Prim.BowedString(key, read, loss, decay, lowest, place, contrast, slip) ->
            let readByte =
                match read with
                | ReadLinear -> 0uy
                | ReadCubic -> 1uy

            Array.concat
                [ [| 36uy |]
                  keyBytes key
                  [| readByte |]
                  real32Bytes loss
                  real32Bytes decay
                  real32Bytes lowest
                  real32Bytes place
                  real32Bytes contrast
                  real32Bytes slip ]
        | Prim.Pickup(key, read, position, response, lowest) ->
            let readByte =
                match read with
                | ReadLinear -> 0uy
                | ReadCubic -> 1uy

            let responseByte =
                match response with
                | Displacement -> 0uy
                | Velocity -> 1uy

            Array.concat [ [| 34uy |]; keyBytes key; [| readByte; responseByte |]; real32Bytes position; real32Bytes lowest ]
        | Prim.ModalBank(key, modes) ->
            let each { ModeSetting.ModeFrequency = frequency; ModeDecaySeconds = decay; ModeGain = gain } =
                Array.concat [ real32Bytes frequency; real32Bytes decay; real32Bytes gain ]

            Array.concat [ [| 33uy |]; keyBytes key; whole (List.length modes); modes |> List.map each |> Array.concat ]
        | Prim.Hold(key, period) -> Array.concat [ [| 22uy |]; keyBytes key; real64Bytes period ]
        | Prim.LevelFollower(key, form, attack, release) ->
            Array.concat [ [| 23uy |]; keyBytes key; formBytes form; real32Bytes attack; real32Bytes release ]
        | Prim.GainCurve(threshold, ratio, knee) ->
            Array.concat [ [| 24uy |]; real32Bytes threshold; ratioBytes ratio; real32Bytes knee ]
        | Prim.DecibelLevel -> [| 25uy |]
        | Prim.DecibelGain -> [| 26uy |]
        | Prim.Input port -> Array.append [| 0uy |] (whole port)
        | Prim.ParameterPort(name, role, defaultValue) ->
            Array.concat [ [| 29uy |]; textBytes name; roleBytes role; real32Bytes defaultValue ]
        | Prim.Flow expression ->
            let encoded = Fonia.Flow.FlowEncoding.encode expression
            Array.concat [ [| 31uy |]; whole (Array.length encoded); encoded ]
        | Prim.Constant value -> Array.append [| 1uy |] (real32Bytes value)
        | Prim.Ramp line -> Array.append [| 2uy |] (lineBytes line)
        | Prim.Noise noiseKey -> Array.concat [ [| 3uy |]; unsigned64 noiseKey.First; unsigned64 noiseKey.Second ]
        | Prim.Envelope segments -> Array.append [| 4uy |] (listed segmentBytes segments)
        | Prim.Gain factor -> Array.append [| 5uy |] (real32Bytes factor)
        | Prim.RampedGain line -> Array.append [| 6uy |] (lineBytes line)
        | Prim.Multiply -> [| 7uy |]
        | Prim.Add -> [| 8uy |]
        | Prim.AmplitudeModulate depth -> Array.append [| 9uy |] (real32Bytes depth)
        | Prim.Sine(key, tuning) -> Array.concat [ [| 10uy |]; keyBytes key; tuningBytes tuning ]
        | Prim.Operator(key, tuning, index) ->
            Array.concat [ [| 11uy |]; keyBytes key; tuningBytes tuning; real32Bytes index ]
        | Prim.Saw(key, tuning) -> Array.concat [ [| 12uy |]; keyBytes key; tuningBytes tuning ]
        | Prim.Pulse(key, steps, tuning) ->
            Array.concat [ [| 13uy |]; keyBytes key; unsigned32 steps; tuningBytes tuning ]
        | Prim.Triangle(key, tuning) -> Array.concat [ [| 14uy |]; keyBytes key; tuningBytes tuning ]
        | Prim.AdditiveWave(key, shape, tuning) ->
            let shapeBytes =
                match shape with
                | AdditiveShape.AdditiveSaw -> [| 0uy |]
                | AdditiveShape.AdditivePulse steps -> Array.concat [ [| 1uy |]; unsigned32 steps ]
                | AdditiveShape.AdditiveTriangle -> [| 2uy |]

            Array.concat [ [| 35uy |]; keyBytes key; shapeBytes; tuningBytes tuning ]
        | Prim.Bank(key, partials) -> Array.concat [ [| 15uy |]; keyBytes key; listed partialBytes partials ]
        | Prim.Delay(key, seconds) -> Array.concat [ [| 16uy |]; keyBytes key; real64Bytes seconds ]

    /// <summary>
    /// The bytes of a node: its primitive, then its sources.
    /// </summary>
    /// <param name="node">The node.</param>
    /// <returns>The bytes.</returns>
    let private nodeBytes node =
        Array.append (primBytes node.Prim) (listed whole node.Sources)

    let private magic = "FONIAPAT" |> Seq.map byte |> Seq.toArray

    let private version = 2

    /// <summary>
    /// The canonical encoding of a patch.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The bytes of docs/spec/patch-encoding.md.</returns>
    let encode patch =
        Pass.run
            { Start = fun inputs -> inputs, []
              Visit = fun (inputs, chunks) _ node -> inputs, nodeBytes node :: chunks
              Finish =
                fun (inputs, chunks) outputs ->
                    Array.concat
                        [ magic
                          whole version
                          whole inputs
                          whole (List.length chunks)
                          Array.concat (List.rev chunks)
                          listed whole outputs ] }
            patch

    /// <summary>
    /// The hash of a patch: the SHA-256 of its canonical encoding.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The hash as sixty-four lower-case hexadecimal digits.</returns>
    let hash patch =
        System.Convert.ToHexStringLower(SHA256.HashData(encode patch))
