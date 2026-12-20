module Fonia.Patch.Tests.NewPrimitiveTableTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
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
    [ value + 0u &&& 0xFFu; (value + 0u >>> 8) &&& 0xFFu; (value + 0u >>> 16) &&& 0xFFu; (value + 0u >>> 24) &&& 0xFFu ]
    |> List.map byte

/// <summary>
/// The bytes of an unsigned 64-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The eight bytes.</returns>
let private double value = List.init 8 (fun index -> byte (value + 0UL >>> (8 * index)))

let private keyM = word 1u @ [ 0x6Duy; 0uy ] @ word 0u

let private modulated = Prim.ModulatedDelay(key "m", real64 (32.0 / 48000.0), real64 (160.0 / 48000.0))
let private biquad = Prim.Biquad(key "m", BiquadResponse.ofKind (Lowpass(1000.0, 0.7)))
let private onePole = Prim.OnePole(key "m", real32 0.9f)
let private shaper = Prim.Shaper CubicCurve
let private quantiser = Prim.Quantiser 8
let private hold = Prim.Hold(key "m", real64 (5.0 / 48000.0))
let private follower = Prim.LevelFollower(key "m", Branching, real32 0.002f, real32 0.02f)
let private curve = Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)

let private owners = [ modulated; biquad; onePole; hold; follower ]
let private memoryless = [ shaper; quantiser; curve; Prim.DecibelLevel; Prim.DecibelGain ]

/// <summary>
/// The patch of one node over as many inputs as it has sources: the inputs, then the node, which is the one output.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>The patch.</returns>
let private alone prim =
    let arity = Prim.arity prim

    settled
        { Draft.Inputs = arity
          Outputs = [ arity ]
          Nodes = [ for port in 0 .. arity - 1 -> node (Prim.Input port) [] ] @ [ node prim [ 0 .. arity - 1 ] ] }

/// <summary>
/// The number of sources of each new primitive is as the specification says.
/// </summary>
[<Fact>]
let ``the new primitives read as many signals as they use`` () =
    same
        [ 2; 1; 1; 1; 1; 1; 1; 1; 1; 1 ]
        ([ modulated; biquad; onePole; shaper; quantiser; hold; follower; curve; Prim.DecibelLevel; Prim.DecibelGain ]
         |> List.map Prim.arity)

/// <summary>
/// The five that remember something own memory and have a key; the five that are curves of their input do not.
/// </summary>
[<Fact>]
let ``a primitive with a memory of its own is never shared and carries its key`` () =
    same (List.replicate 5 true) (owners |> List.map Prim.ownsMemory)
    same (List.replicate 5 false) (memoryless |> List.map Prim.ownsMemory)
    same (List.replicate 5 (Some(key "m"))) (owners |> List.map Prim.keyOf)
    same (List.replicate 5 None) (memoryless |> List.map Prim.keyOf)

    for prim in owners do
        same (Some(key "other")) (Prim.keyOf (Prim.withKey (key "other") prim))

    for prim in memoryless do
        same prim (Prim.withKey (key "other") prim)

/// <summary>
/// Only the first source of a modulated delay, the signal that is written, is read from the past; its position is read at the same
/// instant. No new primitive reads all its sources from the past.
/// </summary>
[<Fact>]
let ``a modulated delay reads the past at its first source only`` () =
    same [ true; false ] ([ 0; 1 ] |> List.map (fun position -> Prim.readsPastAt position modulated))
    same [ true; true ] ([ 0; 1 ] |> List.map (fun position -> Prim.readsPastAt position (Prim.Delay(key "d", real64 (3.0 / 48000.0)))))
    same [ false; false ] ([ 0; 1 ] |> List.map (fun position -> Prim.readsPastAt position Prim.Add))
    same false (Prim.readsPastAt 0 biquad)
    same false (Prim.readsPast modulated)
    same (List.replicate 9 false) ([ biquad; onePole; shaper; quantiser; hold; follower; curve; Prim.DecibelLevel; Prim.DecibelGain ] |> List.map (Prim.readsPastAt 0))

/// <summary>
/// Every new primitive is at audio rate and reads no port.
/// </summary>
[<Fact>]
let ``the new primitives are at audio rate and read no port`` () =
    for prim in owners @ memoryless do
        same None (Prim.portOf prim)

        match prim with
        | Prim.AudioRate -> ()
        | Prim.ConstantRate
        | Prim.RampRate -> Assert.Fail $"%A{prim} is not at audio rate"

/// <summary>
/// The draft of a flanger's loop, a line written by a signal that is built from its own read, settles: the modulated delay's first
/// source points forward, its position points back, and the table is in the order of level.
/// </summary>
[<Fact>]
let ``the loop of a flanger settles with a forward reference at the written source`` () =
    let draft =
        { Draft.Inputs = 0
          Outputs = [ 4 ]
          Nodes =
            [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
              node (Prim.Constant(real32 100.0f)) []
              node modulated [ 4; 1 ]
              node (Prim.Gain(real32 0.5f)) [ 2 ]
              node Prim.Add [ 0; 3 ] ] }

    let patch = settled draft
    same [ 4 ] (Patch.outputs patch)

    same
        [ node (Prim.Constant(real32 100.0f)) []
          node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
          node modulated [ 4; 0 ]
          node (Prim.Gain(real32 0.5f)) [ 2 ]
          node Prim.Add [ 1; 3 ] ]
        (Patch.nodes patch)

    same [] (Validation.table draft)

/// <summary>
/// The position of a modulated delay is read at the same instant, so it must stand earlier: a later one is refused, and a position
/// built from the delay's own output is a loop without delay.
/// </summary>
[<Fact>]
let ``a position that is not earlier is refused and a loop through the position has no delay`` () =
    let later =
        { Draft.Inputs = 0
          Outputs = [ 0 ]
          Nodes = [ node modulated [ 2; 1 ]; node (Prim.Constant(real32 100.0f)) []; node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) [] ] }

    same [ ForwardReference(0, 1) ] (Validation.table later)

    let loop =
        { Draft.Inputs = 0
          Outputs = [ 0 ]
          Nodes = [ node modulated [ 2; 1 ]; node (Prim.Gain(real32 1.0f)) [ 0 ]; node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) [] ] }

    same [ ForwardReference(0, 1); LoopWithoutDelay [ 0; 1 ] ] (Validation.table loop)

/// <summary>
/// A source that does not exist, a wrong number of sources and a repeated key are refused for the new primitives as for the old.
/// </summary>
[<Fact>]
let ``the draft's checks apply to the new primitives`` () =
    let one = node (Prim.Constant(real32 1.0f)) []

    same
        [ SourceCountDiffers(1, 2, 1); SourceOutOfRange(1, 7) ]
        (Patch.draftErrors { Draft.Inputs = 0; Outputs = [ 1 ]; Nodes = [ one; node modulated [ 7 ] ] })

    same
        [ KeyRepeated(key "m", 1, 2) ]
        (Patch.draftErrors { Draft.Inputs = 0; Outputs = [ 2 ]; Nodes = [ one; node biquad [ 0 ]; node biquad [ 0 ] ] })

/// <summary>
/// A node that owns no memory is one node when it repeats on the same source; a node that owns memory is never shared, whatever it
/// holds, and each keeps its own key.
/// </summary>
[<Fact>]
let ``curves are interned and memories are not`` () =
    let source = node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []

    for prim in memoryless do
        let draft = { Draft.Inputs = 0; Outputs = [ 1; 2 ]; Nodes = [ source; node prim [ 0 ]; node prim [ 0 ] ] }
        let patch = settled draft
        same 2 (List.length (Patch.nodes patch))
        same [ 1; 1 ] (Patch.outputs patch)

    for prim in List.tail owners do
        let second = Prim.withKey (key "n") prim
        let draft = { Draft.Inputs = 0; Outputs = [ 1; 2 ]; Nodes = [ source; node prim [ 0 ]; node second [ 0 ] ] }
        same 3 (List.length (Patch.nodes (settled draft)))

/// <summary>
/// The operators give the second copy of a name the next copy number for every new primitive that owns memory, as for the old.
/// </summary>
[<Fact>]
let ``alongside renames the keys of the new primitives that own memory`` () =
    let pairs =
        [ Patch.modulatedDelay (key "m") (32.0 / 48000.0) (160.0 / 48000.0)
          Patch.biquad (key "m") (Lowpass(1000.0, 0.7))
          Patch.onePole (key "m") 0.9f
          Patch.hold (key "m") (5.0 / 48000.0)
          Patch.levelFollower (key "m") Branching 0.002f 0.02f ]

    for patch in pairs do
        let both = Operators.alongside patch patch
        let keys = Patch.nodes both |> List.choose (fun each -> Prim.keyOf each.Prim)
        same [ key "m"; NodeKey.nextCopy (key "m") ] keys

/// <summary>
/// The builders make the patch of one node over its inputs, with the primitive they name.
/// </summary>
[<Fact>]
let ``the builders make one node over as many inputs as it has sources`` () =
    let built =
        [ Patch.modulatedDelay (key "m") (32.0 / 48000.0) (160.0 / 48000.0), modulated
          Patch.biquad (key "m") (Lowpass(1000.0, 0.7)), biquad
          Patch.onePole (key "m") 0.9f, onePole
          Patch.shaper CubicCurve, shaper
          Patch.quantiser 8, quantiser
          Patch.hold (key "m") (5.0 / 48000.0), hold
          Patch.levelFollower (key "m") Branching 0.002f 0.02f, follower
          Patch.gainCurve -20.0f (RatioSetting.finite 4.0f) 6.0f, curve
          Patch.decibelLevel, Prim.DecibelLevel
          Patch.decibelGain, Prim.DecibelGain ]

    for patch, prim in built do
        let arity = Prim.arity prim
        same arity (Patch.inputCount patch)
        same [ arity ] (Patch.outputs patch)
        let last = Patch.nodes patch |> List.last
        same prim last.Prim
        same [ 0 .. arity - 1 ] last.Sources

/// <summary>
/// The response of a biquad and the kind the maker of the coefficients takes are each other's image, for every kind.
/// </summary>
[<Fact>]
let ``a response and a kind are each other's image`` () =
    for kind in
        [ Lowpass(1000.0, 0.7)
          Highpass(1000.0, 0.7)
          BandpassSkirt(1000.0, 0.7)
          BandpassPeak(1000.0, 0.7)
          Notch(1000.0, 0.7)
          Allpass(1000.0, 0.7)
          Peaking(1000.0, 0.7, 6.0)
          Lowshelf(200.0, -3.0)
          Highshelf(200.0, -3.0) ] do
        same kind (BiquadResponse.toKind (BiquadResponse.ofKind kind))

    same (BiquadResponse.ofKind (Lowpass(Double.NaN, 1.0))) (BiquadResponse.ofKind (Lowpass(BitConverter.UInt64BitsToDouble 0xFFF8000000001234UL, 1.0)))

/// <summary>
/// The text of each new primitive is fixed here.
/// </summary>
[<Fact>]
let ``each new primitive prints as fixed`` () =
    let printed prim =
        let arity = Prim.arity prim
        let inputs = [ for port in 0 .. arity - 1 -> $"{port}: input {port}" ]
        let sources = [ 0 .. arity - 1 ] |> List.map string |> String.concat ", "
        let header = $"patch inputs {arity} outputs [{arity}]"
        String.concat "\n" ([ header ] @ inputs @ [ $"{arity}: PRIM <- {sources}" ]), Print.patch (alone prim)

    let cases =
        [ modulated, "modulated-delay \"m\" 0.0006666666666666666..0.0033333333333333335 seconds"
          biquad, "biquad \"m\" lowpass 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Highpass(1000.0, 0.7))), "biquad \"m\" highpass 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (BandpassSkirt(1000.0, 0.7))), "biquad \"m\" bandpass-skirt 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (BandpassPeak(1000.0, 0.7))), "biquad \"m\" bandpass-peak 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Notch(1000.0, 0.7))), "biquad \"m\" notch 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Allpass(1000.0, 0.7))), "biquad \"m\" allpass 1000Hz quality 0.7"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Peaking(1000.0, 0.7, 6.0))), "biquad \"m\" peaking 1000Hz quality 0.7 gain 6dB"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Lowshelf(200.0, -3.0))), "biquad \"m\" lowshelf 200Hz gain -3dB"
          Prim.Biquad(key "m", BiquadResponse.ofKind (Highshelf(200.0, -3.0))), "biquad \"m\" highshelf 200Hz gain -3dB"
          onePole, "one-pole \"m\" cut-off 0.9 hertz"
          Prim.Shaper HyperbolicTangentCurve, "shaper hyperbolic-tangent"
          Prim.Shaper RationalCurve, "shaper rational"
          shaper, "shaper cubic"
          Prim.Shaper HardClipCurve, "shaper hard-clip"
          quantiser, "quantiser 8 bits"
          hold, "hold \"m\" every 0.00010416666666666667 seconds"
          follower, "level-follower \"m\" branching attack 0.002 release 0.02"
          Prim.LevelFollower(key "m", Decoupled, real32 0.002f, real32 0.02f), "level-follower \"m\" decoupled attack 0.002 release 0.02"
          curve, "gain-curve threshold -20 ratio 4 knee 6"
          Prim.GainCurve(real32 -6.0f, RatioSetting.Limiting, real32 0.0f), "gain-curve threshold -6 ratio limiting knee 0"
          Prim.DecibelLevel, "decibel-level"
          Prim.DecibelGain, "decibel-gain" ]

    for prim, text in cases do
        let expected, actual = printed prim
        same (expected.Replace("PRIM", text)) actual

/// <summary>
/// A node's bytes are written as the specification says, byte for byte: the tag, the key, the parameters, the sources.
/// </summary>
[<Fact>]
let ``each new primitive encodes byte for byte as the specification says`` () =
    let header = [ 0x46uy; 0x4Fuy; 0x4Euy; 0x49uy; 0x41uy; 0x50uy; 0x41uy; 0x54uy ] @ word 2u
    let input port = [ 0uy ] @ word port @ word 0u

    let cases =
        [ modulated, 2u, [ 17uy ] @ keyM @ double 0x3F45D867C3ECE2A5UL @ double 0x3F6B4E81B4E81B4FUL @ word 2u @ word 0u @ word 1u
          biquad, 1u, [ 18uy ] @ keyM @ [ 0uy ] @ double 0x408F400000000000UL @ double 0x3FE6666666666666UL @ word 1u @ word 0u
          Prim.Biquad(key "m", BiquadResponse.ofKind (Peaking(1000.0, 0.7, 6.0))),
          1u,
          [ 18uy ] @ keyM @ [ 6uy ] @ double 0x408F400000000000UL @ double 0x3FE6666666666666UL @ double 0x4018000000000000UL @ word 1u @ word 0u
          Prim.Biquad(key "m", BiquadResponse.ofKind (Highshelf(200.0, -3.0))),
          1u,
          [ 18uy ] @ keyM @ [ 8uy ] @ double 0x4069000000000000UL @ double 0xC008000000000000UL @ word 1u @ word 0u
          onePole, 1u, [ 30uy ] @ keyM @ word 0x3F666666u @ word 1u @ word 0u
          shaper, 1u, [ 20uy; 2uy ] @ word 1u @ word 0u
          Prim.Shaper HardClipCurve, 1u, [ 20uy; 3uy ] @ word 1u @ word 0u
          quantiser, 1u, [ 21uy ] @ word 8u @ word 1u @ word 0u
          Prim.Quantiser -1, 1u, [ 21uy ] @ word 0xFFFFFFFFu @ word 1u @ word 0u
          hold, 1u, [ 22uy ] @ keyM @ double 0x3F1B4E81B4E81B4FUL @ word 1u @ word 0u
          follower, 1u, [ 23uy ] @ keyM @ [ 1uy ] @ word 0x3B03126Fu @ word 0x3CA3D70Au @ word 1u @ word 0u
          curve, 1u, [ 24uy ] @ word 0xC1A00000u @ [ 0uy ] @ word 0x40800000u @ word 0x40C00000u @ word 1u @ word 0u
          Prim.GainCurve(real32 -6.0f, RatioSetting.Limiting, real32 0.0f), 1u, [ 24uy ] @ word 0xC0C00000u @ [ 1uy ] @ word 0u @ word 1u @ word 0u
          Prim.DecibelLevel, 1u, [ 25uy ] @ word 1u @ word 0u
          Prim.DecibelGain, 1u, [ 26uy ] @ word 1u @ word 0u ]

    for prim, inputs, bytes in cases do
        let ports = [ for port in 0u .. inputs - 1u -> input port ] |> List.concat
        let expected = header @ word inputs @ word (inputs + 1u) @ ports @ bytes @ word 1u @ word inputs
        same (List.toArray expected) (PatchHash.encode (alone prim))

/// <summary>
/// The hashes of the three fixed patches that draw the new tags are the ones the independent script writes from the specification.
/// </summary>
[<Fact>]
let ``the hashes of the patches with the new primitives are the stored ones`` () =
    let chain nodes = { Draft.Inputs = 0; Outputs = [ List.length nodes - 1 ]; Nodes = nodes }

    let flanger =
        { Draft.Inputs = 0
          Outputs = [ 4 ]
          Nodes =
            [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
              node (Prim.Constant(real32 100.0f)) []
              node modulated [ 4; 1 ]
              node (Prim.Gain(real32 0.5f)) [ 2 ]
              node Prim.Add [ 0; 3 ] ] }

    let every =
        chain
            [ node (Prim.Noise(NoiseKey.ofSeed 3UL 4UL)) []
              node (Prim.Constant(real32 64.0f)) []
              node (Prim.ModulatedDelay(key "md", real64 (16.0 / 48000.0), real64 (64.0 / 48000.0))) [ 0; 1 ]
              node (Prim.Biquad(key "bq", BiquadResponse.ofKind (Peaking(1000.0, 0.7, 6.0)))) [ 2 ]
              node (Prim.Biquad(key "bs", BiquadResponse.ofKind (Lowshelf(200.0, -3.0)))) [ 3 ]
              node (Prim.OnePole(key "op", real32 0.9f)) [ 4 ]
              node shaper [ 5 ]
              node quantiser [ 6 ]
              node (Prim.Hold(key "h", real64 (5.0 / 48000.0))) [ 7 ]
              node (Prim.LevelFollower(key "lf", Branching, real32 0.002f, real32 0.02f)) [ 8 ]
              node curve [ 9 ]
              node Prim.DecibelLevel [ 10 ]
              node Prim.DecibelGain [ 11 ] ]

    let second =
        chain
            [ node (Prim.Noise(NoiseKey.ofSeed 5UL 6UL)) []
              node (Prim.Biquad(key "hp", BiquadResponse.ofKind (Highpass(100.0, 0.5)))) [ 0 ]
              node (Prim.Shaper HardClipCurve) [ 1 ]
              node (Prim.GainCurve(real32 -6.0f, RatioSetting.Limiting, real32 0.0f)) [ 2 ]
              node (Prim.LevelFollower(key "lf", Decoupled, real32 0.001f, real32 0.1f)) [ 3 ]
              node (Prim.Quantiser -1) [ 4 ]
              node (Prim.Hold(key "h", real64 0.0)) [ 5 ]
              node (Prim.OnePole(key "op", real32 0.0f)) [ 6 ]
              node (Prim.Biquad(key "n", BiquadResponse.ofKind (Notch(1000.0, 0.01)))) [ 7 ] ]

    let stored =
        [ "flanger-loop", flanger, "5edd7b2bc201c0e7bcf1e84f68375d521742a25d6f6117d9101349e2dbdd3685"
          "every-new-primitive", every, "4e4cd3514381cc78cc485d7fc19fe4fe39f3baa5bec27d844e851f13c8bdea39"
          "second-new-primitives", second, "603d241e588946fe760eff31dc9e0e99ee226cd88c0a48b0c74d6946e5b5c5a5" ]

    for name, draft, hash in stored do
        same (name, hash) (name, PatchHash.hash (settled draft))

/// <summary>
/// Changing one field of any new primitive changes the hash, and no two of the variants meet.
/// </summary>
[<Fact>]
let ``changing one field of any new primitive changes the hash`` () =
    let response kind = BiquadResponse.ofKind kind

    let ranges =
        [ for least, greatest in [ 32.0f, 160.0f; 33.0f, 160.0f; 32.0f, 161.0f; -0.0f, 160.0f ] ->
              Prim.ModulatedDelay(key "m", real64 (float least / 48000.0), real64 (float greatest / 48000.0)) ]

    let variants =
        ranges
        @ [ Prim.ModulatedDelay(key "n", real64 (32.0 / 48000.0), real64 (160.0 / 48000.0))
            Prim.Biquad(key "m", response (Lowpass(1000.0, 0.7)))
            Prim.Biquad(key "n", response (Lowpass(1000.0, 0.7)))
            Prim.Biquad(key "m", response (Lowpass(1001.0, 0.7)))
            Prim.Biquad(key "m", response (Lowpass(1000.0, 0.8)))
            Prim.Biquad(key "m", response (Highpass(1000.0, 0.7)))
            Prim.Biquad(key "m", response (Notch(1000.0, 0.7)))
            Prim.Biquad(key "m", response (Peaking(1000.0, 0.7, 6.0)))
            Prim.Biquad(key "m", response (Peaking(1000.0, 0.7, 6.5)))
            Prim.Biquad(key "m", response (Lowshelf(200.0, 6.0)))
            Prim.Biquad(key "m", response (Highshelf(200.0, 6.0)))
            Prim.OnePole(key "m", real32 0.9f)
            Prim.OnePole(key "m", real32 0.5f)
            Prim.OnePole(key "n", real32 0.9f)
            Prim.Shaper HyperbolicTangentCurve
            Prim.Shaper RationalCurve
            Prim.Shaper CubicCurve
            Prim.Shaper HardClipCurve
            Prim.Quantiser 1
            Prim.Quantiser 2
            Prim.Quantiser 24
            Prim.Hold(key "m", real64 (1.0 / 48000.0))
            Prim.Hold(key "m", real64 (2.0 / 48000.0))
            Prim.Hold(key "n", real64 (1.0 / 48000.0))
            Prim.LevelFollower(key "m", Decoupled, real32 0.002f, real32 0.02f)
            Prim.LevelFollower(key "m", Branching, real32 0.002f, real32 0.02f)
            Prim.LevelFollower(key "m", Decoupled, real32 0.003f, real32 0.02f)
            Prim.LevelFollower(key "m", Decoupled, real32 0.002f, real32 0.03f)
            Prim.LevelFollower(key "n", Decoupled, real32 0.002f, real32 0.02f)
            Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)
            Prim.GainCurve(real32 -21.0f, RatioSetting.finite 4.0f, real32 6.0f)
            Prim.GainCurve(real32 -20.0f, RatioSetting.finite 5.0f, real32 6.0f)
            Prim.GainCurve(real32 -20.0f, RatioSetting.Limiting, real32 6.0f)
            Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 7.0f)
            Prim.DecibelLevel
            Prim.DecibelGain ]

    let patches = variants |> List.distinct |> List.map alone
    same (List.length variants) (List.length patches)
    same (List.length patches) (List.length (patches |> List.map PatchHash.hash |> List.distinct))
