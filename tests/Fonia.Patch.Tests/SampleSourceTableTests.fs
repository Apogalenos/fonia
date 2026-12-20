module Fonia.Patch.Tests.SampleSourceTableTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

let private patterns = [| 0x3FC00000u; 0x80000000u; 0x7FC12345u; 0x7F800000u; 1u; 0xC0500000u; 0u |]

/// <summary>
/// The recording of the given bit patterns at a rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="words">The bit patterns of the samples.</param>
/// <returns>The recording.</returns>
let private recordingOf rate words =
    Clip.ofSamples rate (Array.map BitConverter.UInt32BitsToSingle words)

/// <summary>
/// The faults of compiling a patch, empty when it compiled.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The faults.</returns>
let private faultsOfCompiling patch =
    match compiled patch with
    | Ok _ -> []
    | Error faults -> faults

/// <summary>
/// A sample source has no source, no memory, no key and no port, reads nothing from the past and is audio.
/// </summary>
[<Fact>]
let ``a sample source is a source with no memory and no key`` () =
    let prim = Prim.SampleSource(recordingOf 48000 patterns)
    same 0 (Prim.arity prim)
    same false (Prim.ownsMemory prim)
    same false (Prim.readsPast prim)
    same None (Prim.keyOf prim)
    same None (Prim.portOf prim)
    same prim (Prim.withKey (key "x") prim)
    same "sample-source" (kindOf prim)

    match prim with
    | Prim.AudioRate -> ()
    | Prim.ConstantRate
    | Prim.RampRate -> Assert.Fail "a sample source is audio"

    same [] (Parameter.readings prim)
    same [] (Parameter.lines prim)

/// <summary>
/// The builder makes a patch of one node with no input and one output.
/// </summary>
[<Fact>]
let ``the builder makes a patch of the one node`` () =
    let recording = recordingOf 48000 patterns
    let patch = Patch.sampleSource recording
    same 0 (Patch.inputCount patch)
    same [ 0 ] (Patch.outputs patch)
    same [ node (Prim.SampleSource recording) [] ] (Patch.nodes patch)

/// <summary>
/// Two sources of equal recordings are one node, because the node owns no memory and the recordings are equal by content;
/// two different recordings are two nodes.
/// </summary>
[<Fact>]
let ``equal recordings intern as one node and different recordings stay two`` () =
    let one = Patch.sampleSource (recordingOf 48000 patterns)
    let same' = Patch.sampleSource (recordingOf 48000 (Array.copy patterns))
    let other = Patch.sampleSource (recordingOf 48000 (Array.rev patterns))
    let slower = Patch.sampleSource (recordingOf 44100 patterns)

    same 1 (List.length (Patch.nodes (Operators.alongside one same')))
    same 2 (List.length (Patch.nodes (Operators.alongside one other)))
    same 2 (List.length (Patch.nodes (Operators.alongside one slower)))
    same (Operators.alongside one same') (Operators.alongside one one)

/// <summary>
/// The patch's equality and its hash follow the recording's content, rate included.
/// </summary>
[<Fact>]
let ``patches are equal and hash alike exactly when their recordings are`` () =
    let hashOf rate words = PatchHash.hash (Patch.sampleSource (recordingOf rate words))
    same (hashOf 48000 patterns) (hashOf 48000 (Array.copy patterns))
    Assert.NotEqual<string>(hashOf 48000 patterns, hashOf 44100 patterns)
    Assert.NotEqual<string>(hashOf 48000 patterns, hashOf 48000 (Array.truncate 6 patterns))
    Assert.NotEqual<string>(hashOf 48000 [||], hashOf 48000 [| 0u |])

    for index in 0 .. Array.length patterns - 1 do
        let changed = Array.copy patterns
        changed[index] <- changed[index] ^^^ 1u
        Assert.NotEqual<string>(hashOf 48000 patterns, hashOf 48000 changed)

    Assert.NotEqual<string>(hashOf 48000 [| 0x7FC00000u |], hashOf 48000 [| 0x7FC12345u |])
    Assert.NotEqual<string>(hashOf 48000 [| 0u |], hashOf 48000 [| 0x80000000u |])

/// <summary>
/// The encoding is the specification's byte for byte: the tag, the rate, the count and each pattern, then no source.
/// </summary>
[<Fact>]
let ``a sample source encodes as the tag the rate the count and the patterns`` () =
    let word value = BitConverter.GetBytes(uint32 value) |> Array.toList
    let header = (Text.Encoding.ASCII.GetBytes "FONIAPAT" |> Array.toList) @ word 2u

    let expected =
        header
        @ word 0u
        @ word 1u
        @ ([ 27uy ] @ word 44100u @ word 3u @ word 0x7FC12345u @ word 0x80000000u @ word 0u @ word 0u)
        @ word 1u
        @ word 0u

    same (List.toArray expected) (PatchHash.encode (Patch.sampleSource (recordingOf 44100 [| 0x7FC12345u; 0x80000000u; 0u |])))

/// <summary>
/// The hashes of three patches that hold recordings are the stored ones, made by tools/hashes/patch_encoding.py from the
/// specification alone.
/// </summary>
[<Fact>]
let ``the hashes of patches that hold recordings are the stored ones`` () =
    let odd = Patch.sampleSource (recordingOf 48000 patterns)
    same "df3a55fd5887421c144f4b5572d08f5ba623bb67df467a3ff877f0ff37ac5dd6" (PatchHash.hash odd)
    same "90968044720cf550e5f330e60a1e22eb0dfba447b177f43ad4ee09d25fb23c9c" (PatchHash.hash (Patch.sampleSource (recordingOf 44100 [||])))

    let echo =
        Operators.sequence
            (Patch.sampleSource (recordingOf 48000 (Array.truncate 3 patterns)))
            (Operators.recursion (key "e") (LoopThrough.Delay(real64 (2.0 / 48000.0))) (Operators.sequence (Operators.alongside (Patch.gain 0.5f) Patch.wire) Patch.add))

    same "62a7e5f67e78f21823948d979c03745c50600c103f3bbbf8b5f20524c7f606a4" (PatchHash.hash echo)

/// <summary>
/// A recording at the render's rate compiles to one step and no state; an empty recording is legal.
/// </summary>
[<Fact>]
let ``a recording at the render's rate compiles to one step with no state`` () =
    for words in [ patterns; [||]; [| 0u |] ] do
        let recording = recordingOf 48000 words
        let plan = planOf (compiled (Patch.sampleSource recording))
        same [ Step.SampleSource(recording, 0) ] (Plan.steps plan)
        same [] (Plan.initialCells plan)
        same [] (Plan.rings plan)
        same 128 (Plan.innerBlockCap plan)
        same 1 (Plan.slotCount plan)

/// <summary>
/// A recording at another rate than the render's is refused with the node and both rates, beside every other fault.
/// </summary>
[<Fact>]
let ``a recording at another rate is refused with both rates`` () =
    for rate in [ 44100; 96000; 47999; 48001; 1; 0; -48000 ] do
        same [ ClipRateRefused(0, rate, 48000) ] (faultsOfCompiling (Patch.sampleSource (recordingOf rate patterns)))

    let both =
        Operators.alongside
            (Patch.sampleSource (recordingOf 44100 patterns))
            (Operators.sequence (Patch.sampleSource (recordingOf 22050 [||])) (Patch.delay (key "d") 0.0))

    let faults = faultsOfCompiling both
    same 3 (List.length faults)
    Assert.Contains(DelayTooShort(0, 48000, 0.0), faults)
    Assert.Contains(ClipRateRefused(1, 22050, 48000), faults)
    Assert.Contains(ClipRateRefused(2, 44100, 48000), faults)

/// <summary>
/// The text form says the rate and the length.
/// </summary>
[<Fact>]
let ``a sample source prints its rate and its length`` () =
    same
        (String.concat "\n" [ "patch inputs 0 outputs [0]"; "0: sample-source 44100Hz 3 samples" ])
        (Print.patch (Patch.sampleSource (recordingOf 44100 [| 1u; 2u; 3u |])))
