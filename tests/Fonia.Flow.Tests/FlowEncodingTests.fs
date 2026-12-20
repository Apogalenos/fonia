module Fonia.Flow.Tests.FlowEncodingTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.ExpressionGenerators

/// <summary>
/// The number of a float64 as the expression holds it, written out by hand.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

let private payloadNan = BitConverter.UInt64BitsToDouble 0x7FF8000000000123UL

/// <summary>
/// A leg of a flow and a number of seconds.
/// </summary>
/// <param name="flow">The flow.</param>
/// <param name="duration">The seconds.</param>
/// <returns>The leg.</returns>
let private legOf flow duration = { StretchFlow = flow; StretchDuration = n duration }

let private examples =
    [ "constant", Constant(n 3.0)
      "constant-nan-payload", Constant(n payloadNan)
      "constant-negative-zero", Constant(n -0.0)
      "brief-example", Add(Scaled(Sine(Constant(n 0.25), n 1.0), n 120.0), Move(n 250.0, n 5000.0, n 1.2, Smooth))
      "every-ease",
      Sequence(
          [ legOf (Move(n 0.0, n 1.0, n 1.0, Linear)) 1.0
            legOf (Move(n 0.0, n 1.0, n 1.0, stepsOf 7)) 2.0
            legOf (Move(n 0.0, n 1.0, n 1.0, Ease.quadraticIn)) 0.5
            legOf (Move(n 0.0, n 1.0, n 1.0, Ease.cubicOut)) 0.25
            legOf (Move(n 0.0, n 1.0, n 1.0, Ease.quinticInOut)) 0.125
            legOf (Move(n 0.0, n 1.0, n 1.0, Ease.exponentialIn)) 3.0
            legOf (Move(n 0.0, n 1.0, n 1.0, Ease.sinusoidalInOut)) 4.0 ],
          FromNow(n 9.0, n 0.25, Smooth)
      )
      "modulated-clamped-morph",
      Morph(
          Sine(Constant(n 1.0), n 1.0),
          Modulated(Clamp(n 1.0, n 2.0, Constant(n 3.0)), Sine(Constant(n 2.0), n 1.0)),
          Constant(n infinity)
      )
      "sequence-no-legs", Sequence([], Constant(n 1.0))
      "two-to-the",
      TwoToThe(Add(Scaled(Sine(Constant(n 5.0), n 1.0), n 50.0), Move(n 0.0, n 1200.0, n 1.0, Linear)), n 1200.0)
      "two-to-the-nested", TwoToThe(TwoToThe(Constant(n 0.5), n 1.0), n 12.0) ]

/// <summary>
/// The bytes of a stored example: what the independent writer in Python made.
/// </summary>
/// <param name="name">The example's name.</param>
/// <returns>The bytes.</returns>
let private storedBytes name =
    IO.File.ReadAllBytes(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"flow-encoding-{name}.input"))

/// <summary>
/// Each example encodes to the bytes the Python writer made, hashes to the stored hash, and the bytes decode to it.
/// </summary>
[<Fact>]
let ``each example encodes to the bytes the independent writer made and decodes back`` () =
    same 9 examples.Length

    for name, expression in examples do
        let expected = storedBytes name
        same (expected, name) (FlowEncoding.encode expression, name)
        same (storedHash $"flow-encoding-{name}", name) (FlowEncoding.hash expression, name)
        same (Ok expression, name) (FlowEncoding.decode expected, name)

/// <summary>
/// The bytes of a constant one, written by hand: the version, the node tag, the eight bytes of the bits of one.
/// </summary>
[<Fact>]
let ``a constant one is ten bytes written by hand`` () =
    same [| 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0xF0uy; 0x3Fuy |] (FlowEncoding.encode (Constant(n 1.0)))

/// <summary>
/// Whatever an expression holds, not a number with a payload, the infinities and both zeros included, decoding what was
/// encoded gives an equal expression.
/// </summary>
[<Property>]
let ``decoding what was encoded gives the expression back`` () =
    Prop.forAll (Arb.fromGen (Gen.sized (fun size -> expressionOf (min size 4)))) (fun expression ->
        FlowEncoding.decode (FlowEncoding.encode expression) = Ok expression)

/// <summary>
/// A flow made by the makers from awkward floats is given back equal, through its expression, with the unit of the
/// original: the round trip of a typed flow.
/// </summary>
[<Property>]
let ``a flow made by the makers round trips with its unit`` () =
    Prop.forAll (Arb.fromGen (Gen.map3 (fun a b c -> a, b, c) anyFloat anyFloat anyFloat)) (fun (a, b, c) ->
        let flow = Flow.scale (hertz a) (Flow.sine (hertz b)) |> Flow.add (Flow.between (hertz c) (hertz a) (seconds b) Ease.smooth)

        match FlowEncoding.decode (FlowEncoding.encode (Flow.expression flow)) with
        | Ok expression -> Flow.readLike flow expression = flow
        | Error _ -> false)

/// <summary>
/// The hash depends on the bytes alone: equal for equal expressions, different for the zeros of different signs and for
/// two payloads of not a number.
/// </summary>
[<Fact>]
let ``the hash is stable and tells the bits apart`` () =
    same (FlowEncoding.hash (Constant(n 1.0))) (FlowEncoding.hash (Constant(n 1.0)))
    same false (FlowEncoding.hash (Constant(n 0.0)) = FlowEncoding.hash (Constant(n -0.0)))
    same false (FlowEncoding.hash (Constant(n nan)) = FlowEncoding.hash (Constant(n payloadNan)))
    same 64 (FlowEncoding.hash (Constant(n 1.0))).Length

/// <summary>
/// Each way bytes can be wrong gives its own typed error at the offset stated.
/// </summary>
[<Fact>]
let ``damaged bytes give typed errors at stated offsets`` () =
    let constant = FlowEncoding.encode (Constant(n 1.0))
    same (Error(Truncated 0)) (FlowEncoding.decode [||])
    same (Error(UnknownVersion 2uy)) (FlowEncoding.decode (Array.append [| 2uy |] constant[1..]))
    same (Error(Truncated 1)) (FlowEncoding.decode [| 1uy |])
    same (Error(UnknownNode(99uy, 1))) (FlowEncoding.decode [| 1uy; 99uy |])
    same (Error(Truncated 2)) (FlowEncoding.decode (Array.take 5 constant))
    same (Error(TrailingBytes 10)) (FlowEncoding.decode (Array.append constant [| 0uy |]))
    let move = FlowEncoding.encode (Move(n 0.0, n 1.0, n 1.0, Smooth))
    same (Error(UnknownEase(77uy, 26))) (FlowEncoding.decode (Array.append move[..25] [| 77uy |]))
    let power = FlowEncoding.encode (Move(n 0.0, n 1.0, n 1.0, Ease.cubicIn))
    same (Error(UnknownEase(9uy, 27))) (FlowEncoding.decode (Array.concat [ power[..26]; [| 9uy |]; power[28..] ]))
    same (Error(UnknownEase(9uy, 28))) (FlowEncoding.decode (Array.concat [ power[..27]; [| 9uy |] ]))
    let steps = FlowEncoding.encode (Move(n 0.0, n 1.0, n 1.0, stepsOf 3))
    same (Error(StepCountRefused(StepCountBelowOne 0, 27))) (FlowEncoding.decode (Array.concat [ steps[..26]; [| 0uy; 0uy; 0uy; 0uy |] ]))
    let beyond = BitConverter.GetBytes 65537
    same (Error(StepCountRefused(StepCountBeyondLimit 65537, 27))) (FlowEncoding.decode (Array.concat [ steps[..26]; beyond ]))

/// <summary>
/// A count of legs that the bytes cannot hold is refused as truncated before anything is allocated, and nesting past
/// the limit is refused at the node that passes it, at any depth of damage, without a stack overflow.
/// </summary>
[<Fact>]
let ``a huge leg count and a deep nesting are refused without a throw`` () =
    same (Error(Truncated 6)) (FlowEncoding.decode (Array.concat [ [| 1uy; 7uy |]; BitConverter.GetBytes UInt32.MaxValue ]))
    let deep = Array.concat [ [| 1uy |]; Array.create 100000 3uy ]
    same (Error(NestingTooDeep(1 + FlowEncoding.depthLimit))) (FlowEncoding.decode deep)
    let constantNode = Array.tail (FlowEncoding.encode (Constant(n 1.0)))
    let atLimit = Array.concat [ [| 1uy |]; Array.create (FlowEncoding.depthLimit - 1) 3uy; constantNode ]
    same true (match FlowEncoding.decode atLimit with | Error(Truncated _) -> true | _ -> false)

/// <summary>
/// The reader is canonical: whatever one changed byte reads as, it encodes back to those very bytes, and every proper
/// prefix of an encoding is refused. Nothing throws.
/// </summary>
[<Fact>]
let ``a damaged byte reads as an error or as exactly what it says`` () =
    for name, expression in examples do
        let bytes = FlowEncoding.encode expression

        for length in 0 .. bytes.Length - 1 do
            same true (match FlowEncoding.decode (Array.take length bytes) with | Error _ -> true | Ok _ -> false)

        for position in 0 .. bytes.Length - 1 do
            for replacement in [ 0uy; 1uy; 2uy; 7uy; 9uy; 10uy; 0x7Fuy; 0xFFuy; bytes[position] ^^^ 0x55uy ] do
                let damaged = bytes |> Array.mapi (fun index byte -> if index = position then replacement else byte)

                match FlowEncoding.decode damaged with
                | Error _ -> ()
                | Ok read -> same (damaged, name, position) (FlowEncoding.encode read, name, position)
