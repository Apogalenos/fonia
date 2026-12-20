module Fonia.Patch.Tests.PatchHashTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand or stored.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bytes of an unsigned 32-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The four bytes.</returns>
let private word value =
    [ value &&& 0xFFu; (value >>> 8) &&& 0xFFu; (value >>> 16) &&& 0xFFu; (value >>> 24) &&& 0xFFu ]
    |> List.map byte

let private header = [ 0x46uy; 0x4Fuy; 0x4Euy; 0x49uy; 0x41uy; 0x50uy; 0x41uy; 0x54uy ] @ word 2u

/// <summary>
/// The bytes of an unsigned 64-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The bits of the number.</param>
/// <returns>The eight bytes.</returns>
let private quad value = List.init 8 (fun index -> byte (value + 0UL >>> (8 * index)))

/// <summary>
/// The empty patch is the header, no input, no node and no output, byte for byte.
/// </summary>
[<Fact>]
let ``the empty patch encodes as its header and four zero counts`` () =
    same (header @ word 0u @ word 0u @ word 0u |> List.toArray) (PatchHash.encode Patch.empty)

/// <summary>
/// A constant of one encodes as written in the specification, byte for byte.
/// </summary>
[<Fact>]
let ``a constant of one encodes byte for byte as the specification says`` () =
    let expected =
        header @ word 0u @ word 1u @ [ 1uy ] @ word 0x3F800000u @ word 0u @ word 1u @ word 0u

    same (List.toArray expected) (PatchHash.encode (Patch.constant 1.0f))

/// <summary>
/// A delay and its key encode as written: the name in UTF-16, the copy number, the seconds, the sources.
/// </summary>
[<Fact>]
let ``a keyed node encodes its name in sixteen bit units`` () =
    let patch = Patch.delay (NodeKey.nextCopy (key "aé")) (3.0 / 48000.0)

    let expected =
        header
        @ word 1u
        @ word 2u
        @ ([ 0uy ] @ word 0u @ word 0u)
        @ ([ 16uy ] @ word 2u @ [ 0x61uy; 0uy; 0xE9uy; 0uy ] @ word 1u @ quad 0x3F10624DD2F1A9FCUL @ word 1u @ word 0u)
        @ word 1u
        @ word 1u

    same (List.toArray expected) (PatchHash.encode patch)

/// <summary>
/// The text of a hash is sixty-four lower-case hexadecimal digits.
/// </summary>
[<Fact>]
let ``a hash is sixty-four lower-case hexadecimal digits`` () =
    let text = PatchHash.hash (Patch.constant 1.0f)
    same 64 (String.length text)
    same text (text.ToLowerInvariant())
    Assert.True(text |> String.forall Char.IsAsciiHexDigit)

let private everyPrimitive =
    let line = { Line.StartTime = real64 0.0; StartValue = real64 0.0; EndTime = real64 (100.0 / 48000.0); EndValue = real64 1.5 }
    let sweep = { Line.StartTime = real64 0.0; StartValue = real64 100.0; EndTime = real64 (100.0 / 48000.0); EndValue = real64 200.0 }
    let fade = { Line.StartTime = real64 0.0; StartValue = real64 0.0; EndTime = real64 (100.0 / 48000.0); EndValue = real64 1.0 }

    let segments =
        [ { TimedSegment.StartTime = real64 0.0
            EndTime = real64 (10.0 / 48000.0)
            Movement = Movement.Straight(real64 0.0, real64 1.0) }
          { TimedSegment.StartTime = real64 (10.0 / 48000.0)
            EndTime = real64 (20.0 / 48000.0)
            Movement = Movement.Exponential(real64 1.0, real64 -3.5) } ]

    let partials =
        [ { PartialSpec.Tuning = steady 440.0
            Loudness = Loudness.Constant(real32 1.0f)
            StartSteps = 0u }
          { PartialSpec.Tuning = Tuning.Sweeping sweep
            Loudness = Loudness.Moving fade
            StartSteps = 1073741824u } ]

    { Draft.Inputs = 1
      Outputs = [ 1; 3; 6; 8; 11; 15 ]
      Nodes =
        [ node (Prim.Constant(real32 0.5f)) []
          node (Prim.Gain(real32 2.0f)) [ 0 ]
          node (Prim.Ramp line) []
          node (Prim.RampedGain fade) [ 2 ]
          node (Prim.Input 0) []
          node (Prim.Noise(NoiseKey.ofSeed 7UL UInt64.MaxValue)) []
          node Prim.Multiply [ 0; 5 ]
          node (Prim.Envelope segments) []
          node Prim.Add [ 5; 7 ]
          node (Prim.Sine(key "sine", steady 440.0)) []
          node (Prim.Saw(NodeKey.nextCopy (key "saw"), Tuning.Sweeping sweep)) []
          node (Prim.AmplitudeModulate(real32 0.25f)) [ 9; 10 ]
          node (Prim.Pulse(key "pulseé\U0001D11E", 0x80000000u, steady 110.0)) []
          node (Prim.Triangle(key (string (char 0xD800)), steady 55.5)) []
          node (Prim.Bank(key "bank", partials)) []
          node (Prim.Operator(key "operator", steady 220.0, real32 -0.0f)) [ 14 ]
          node (Prim.Delay(NodeKey.nextCopy (NodeKey.nextCopy (key "delay")), real64 (4.0 / 48000.0))) [ 15 ] ] }

/// <summary>
/// The table that the draft of every primitive settles to has the nodes in the order written in the independent
/// reference: leaves and delays first, then the nodes that read, each level in the order of its primitives.
/// </summary>
[<Fact>]
let ``the draft of every primitive settles to the table of the reference`` () =
    let patch = settled everyPrimitive
    same [ 11; 12; 13; 14; 15; 16 ] (Patch.outputs patch)
    same 17 (List.length (Patch.nodes patch))

    same
        [ [ 1 ]; [ 2 ]; [ 1; 3 ]; [ 3; 4 ]; [ 5; 6 ]; [ 9 ] ]
        (Patch.nodes patch |> List.skip 11 |> List.map _.Sources)

    same [ 16 ] (Patch.nodes patch |> List.item 10 |> _.Sources)

/// <summary>
/// The stored hashes of the fixed patches, made by tools/hashes/patch_encoding.py from the specification alone.
/// </summary>
[<Fact>]
let ``the hashes of the fixed patches are the stored ones`` () =
    let comb = Operators.recursion (key "fb") (LoopThrough.Delay(real64 (1.0 / 48000.0))) (Operators.sequence Patch.add (Patch.gain 0.5f))
    let tone = Patch.sine (key "s") (steady 440.0)

    let stored =
        [ "empty", Patch.empty, "ebd214abfd7c4746754a76bdfb9e52faf739c825b04a6dfeeb1df5b3f5939f30"
          "constant-one", Patch.constant 1.0f, "7a306ea4a631b64fb1fba8757ef19e9a565561b034d16e7355e5acf0b3e686de"
          "constant-minus-zero", Patch.constant -0.0f, "8a07b04f7b90a2159230d9e925177e144124184dbf5899c50912326e97c1f89e"
          "constant-not-a-number", Patch.constant Single.NaN, "65439081e86a91c652cf78a0fb3c8f8b7412f727db0b149b105244360ea044ce"
          "comb", comb, "48b15504725aeed96b3c85253c9bcc2b99478c4ff142055186f7b00db981f30a"
          "two-sines", Operators.alongside tone tone, "cd35a797fc56bf201b4f2d135a6123774ecef6ff3ca6df5107b805256d67dd5a"
          "every-primitive", settled everyPrimitive, "c06811e536fca449484643c50ed0fde411dac92870ca3b04e971b0804f97d5c7" ]

    for name, patch, hash in stored do
        same (name, hash) (name, PatchHash.hash patch)

/// <summary>
/// Minus zero and plus zero are two patches with two hashes, and two not-a-numbers with different payloads are one.
/// </summary>
[<Fact>]
let ``signed zeros differ and not-a-numbers do not`` () =
    Assert.NotEqual<string>(PatchHash.hash (Patch.constant 0.0f), PatchHash.hash (Patch.constant -0.0f))

    let payload bits = Patch.constant (BitConverter.UInt32BitsToSingle bits)
    same (PatchHash.hash (payload 0x7FC00000u)) (PatchHash.hash (payload 0xFFC12345u))

/// <summary>
/// The single-node patch of a primitive: two inputs, the node reading as many of them as it has sources.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>The patch.</returns>
let private aloneWith prim =
    settled
        { Draft.Inputs = 2
          Outputs = [ 2 ]
          Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node prim (List.truncate (Prim.arity prim) [ 0; 1 ]) ] }

/// <summary>
/// A line with one of its four fields changed.
/// </summary>
/// <param name="which">Which field: 0 to 3 for the start time, the start value, the end time, the end value; any
/// other number leaves the line as it was.</param>
/// <returns>The line.</returns>
let private lineWith which =
    let line = lineOf 0.0 1.0

    match which with
    | 0 -> { line with StartTime = real64 (1.0 / 48000.0) }
    | 1 -> { line with StartValue = real64 0.5 }
    | 2 -> { line with EndTime = real64 (101.0 / 48000.0) }
    | 3 -> { line with EndValue = real64 2.0 }
    | _ -> line

let private lineVariants = List.init 5 lineWith

let private variants =
    let tunings = [ steady 440.0; steady 441.0; steady -0.0; Tuning.Sweeping(lineOf 0.0 1.0) ]
    let keys = [ key "a"; key "b"; NodeKey.nextCopy (key "a"); key "" ]

    let keyed make = keys |> List.map (fun owner -> make owner (steady 440.0))
    let tuned make = tunings |> List.map (fun tuning -> make (key "a") tuning)

    let segment shift movement =
        { TimedSegment.StartTime = real64 (float shift / 48000.0)
          EndTime = real64 (float (shift + 10L) / 48000.0)
          Movement = movement }

    let partial tuning loudness steps =
        { PartialSpec.Tuning = tuning
          Loudness = loudness
          StartSteps = steps }

    [ for port in 0..1 -> Prim.Input port ]
    @ [ for value in [ 0.0f; -0.0f; 1.0f; Single.NaN; Single.Epsilon ] -> Prim.Constant(real32 value) ]
    @ [ for line in lineVariants -> Prim.Ramp line ]
    @ [ for first, second in [ 1UL, 2UL; 2UL, 1UL; 1UL, 3UL; 0UL, 0UL ] -> Prim.Noise(NoiseKey.ofSeed first second) ]
    @ [ Prim.Envelope []
        Prim.Envelope [ segment 0L (Movement.Straight(real64 0.0, real64 1.0)) ]
        Prim.Envelope [ segment 1L (Movement.Straight(real64 0.0, real64 1.0)) ]
        Prim.Envelope [ segment 0L (Movement.Straight(real64 0.5, real64 1.0)) ]
        Prim.Envelope [ segment 0L (Movement.Straight(real64 0.0, real64 2.0)) ]
        Prim.Envelope [ segment 0L (Movement.Exponential(real64 0.0, real64 1.0)) ]
        Prim.Envelope [ segment 0L (Movement.Exponential(real64 1.0, real64 1.0)) ]
        Prim.Envelope [ segment 0L (Movement.Exponential(real64 0.0, real64 2.0)) ]
        Prim.Envelope
            [ segment 0L (Movement.Straight(real64 0.0, real64 1.0))
              segment 10L (Movement.Straight(real64 1.0, real64 0.0)) ]
        Prim.Envelope
            [ segment 10L (Movement.Straight(real64 1.0, real64 0.0))
              segment 0L (Movement.Straight(real64 0.0, real64 1.0)) ] ]
    @ [ for factor in [ 1.0f; 2.0f; -0.0f ] -> Prim.Gain(real32 factor) ]
    @ [ for line in lineVariants -> Prim.RampedGain line ]
    @ [ Prim.Multiply; Prim.Add ]
    @ [ for depth in [ 0.25f; 0.5f ] -> Prim.AmplitudeModulate(real32 depth) ]
    @ keyed (fun owner tuning -> Prim.Sine(owner, tuning))
    @ tuned (fun owner tuning -> Prim.Sine(owner, tuning))
    @ keyed (fun owner tuning -> Prim.Saw(owner, tuning))
    @ tuned (fun owner tuning -> Prim.Saw(owner, tuning))
    @ keyed (fun owner tuning -> Prim.Triangle(owner, tuning))
    @ tuned (fun owner tuning -> Prim.Triangle(owner, tuning))
    @ [ for index in [ 0.0f; -0.0f; 1.0f; 2.0f ] -> Prim.Operator(key "a", steady 440.0, real32 index) ]
    @ keyed (fun owner tuning -> Prim.Operator(owner, tuning, real32 1.0f))
    @ tuned (fun owner tuning -> Prim.Operator(owner, tuning, real32 1.0f))
    @ [ for duty in [ 1u; 2u; 0x80000000u ] -> Prim.Pulse(key "a", duty, steady 440.0) ]
    @ keyed (fun owner tuning -> Prim.Pulse(owner, 1u, tuning))
    @ tuned (fun owner tuning -> Prim.Pulse(owner, 1u, tuning))
    @ [ Prim.Bank(key "a", [])
        Prim.Bank(key "b", [])
        Prim.Bank(key "a", [ partial (steady 440.0) (Loudness.Constant(real32 1.0f)) 0u ])
        Prim.Bank(key "a", [ partial (steady 441.0) (Loudness.Constant(real32 1.0f)) 0u ])
        Prim.Bank(key "a", [ partial (steady 440.0) (Loudness.Constant(real32 2.0f)) 0u ])
        Prim.Bank(key "a", [ partial (steady 440.0) (Loudness.Moving(lineOf 0.0 1.0)) 0u ])
        Prim.Bank(key "a", [ partial (steady 440.0) (Loudness.Constant(real32 1.0f)) 1u ])
        Prim.Bank(
            key "a",
            [ partial (steady 440.0) (Loudness.Constant(real32 1.0f)) 0u
              partial (steady 441.0) (Loudness.Constant(real32 1.0f)) 0u ]
        )
        Prim.Bank(
            key "a",
            [ partial (steady 441.0) (Loudness.Constant(real32 1.0f)) 0u
              partial (steady 440.0) (Loudness.Constant(real32 1.0f)) 0u ]
        ) ]
    @ [ for samples in [ 1; 2; 3 ] -> Prim.Delay(key "a", real64 (float samples / 48000.0)) ]
    @ [ for owner in keys -> Prim.Delay(owner, real64 (1.0 / 48000.0)) ]

/// <summary>
/// A change of one field of any primitive changes the encoding: no two of the variants have one hash, which a
/// forgotten field, a reused tag or an order of fields not written would break.
/// </summary>
[<Fact>]
let ``changing one field of any primitive changes the hash`` () =
    let patches = variants |> List.distinct |> List.map aloneWith
    same (List.length patches) (List.length (List.distinct patches))
    same (List.length patches) (List.length (patches |> List.map PatchHash.hash |> List.distinct))
    Assert.True(List.length patches >= 90)

/// <summary>
/// A change of one edge, one output or the number of inputs changes the hash.
/// </summary>
[<Fact>]
let ``changing one edge one output or the number of inputs changes the hash`` () =
    let base' = { Draft.Inputs = 2; Outputs = [ 2 ]; Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node Prim.Add [ 0; 1 ] ] }

    let drafts =
        [ base'
          { base' with Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node Prim.Add [ 1; 0 ] ] }
          { base' with Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node Prim.Add [ 0; 0 ] ] }
          { base' with Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) []; node Prim.Add [ 1; 1 ] ] }
          { base' with Outputs = [ 0 ] }
          { base' with Outputs = [ 2; 2 ] }
          { base' with Outputs = [ 2; 0 ] }
          { base' with Outputs = [] }
          { base' with Inputs = 3 } ]

    let hashes = drafts |> List.map (settled >> PatchHash.hash)
    same (List.length hashes) (List.length (List.distinct hashes))

/// <summary>
/// Two patches have one hash if and only if they are the same table, over generated drafts.
/// </summary>
[<Property(MaxTest = 500)>]
let ``two patches have one hash if and only if they are one table`` () =
    Prop.forAll (Arb.fromGen (Gen.zip drafts drafts)) (fun (first, second) ->
        let one = settled first
        let other = settled second
        (one = other) = (PatchHash.hash one = PatchHash.hash other))

/// <summary>
/// A draft written in another order, with the same meaning, has the same hash.
/// </summary>
[<Property(MaxTest = 300)>]
let ``a draft written in another order has the same hash`` () =
    Prop.forAll (Arb.fromGen (Gen.zip drafts priorities)) (fun (draft, priorities) ->
        PatchHash.hash (settled (reordered priorities draft)) = PatchHash.hash (settled draft))
