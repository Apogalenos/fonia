module Fonia.Effects.Tests.EchoTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.ReferencePatches
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.HandTables
open Fonia.Effects.Tests.EffectReference

/// <summary>
/// The value a loop writes into its line: positive zero below the cut-off, the value itself otherwise.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The value as written.</returns>
let private cut value =
    match abs value < CutOff.limit with
    | true -> 0.0f
    | false -> value

/// <summary>
/// The line of a delay as the textbook reads it: the value written `delay` clocks ago, positive zero before the start.
/// </summary>
/// <param name="delay">The delay.</param>
/// <param name="line">The values written so far.</param>
/// <param name="index">The clock.</param>
/// <returns>The value read.</returns>
let private readLine delay line index =
    match index >= delay with
    | true -> Array.item (index - delay) line
    | false -> 0.0f

/// <summary>
/// The composed all-pass of 12.2 in one array, in float32 in the order the specification writes: v is x plus g times the returned, y is minus g times v plus the returned, the line holds the cut v.
/// </summary>
/// <param name="delay">The delay.</param>
/// <param name="gain">The gain.</param>
/// <param name="source">The input.</param>
/// <returns>The output y.</returns>
let private allPassLoop delay gain source =
    let line = Array.zeroCreate (Array.length source)
    let output = Array.zeroCreate (Array.length source)

    for index in 0 .. Array.length source - 1 do
        let returned = readLine delay line index
        let inner = Array.item index source + gain * returned
        output[index] <- -gain * inner + returned
        line[index] <- cut inner

    output

/// <summary>
/// The damped comb of 12.3 in one array: the one-pole of the returned signal (its output is its cut state), the loop gain, the sum with the input first, the line holding the cut sum.
/// </summary>
/// <param name="delay">The delay.</param>
/// <param name="gain">The loop gain.</param>
/// <param name="damping">The pole.</param>
/// <param name="source">The input.</param>
/// <returns>The output y.</returns>
let private dampedLoop delay gain damping source =
    let line = Array.zeroCreate (Array.length source)
    let output = Array.zeroCreate (Array.length source)
    let complement = 1.0f - damping
    let mutable state = 0.0f

    for index in 0 .. Array.length source - 1 do
        let returned = readLine delay line index
        state <- cut (complement * returned + damping * state)
        let sum = Array.item index source + gain * state
        output[index] <- sum
        line[index] <- cut sum

    output

let private noise = Synth.noise 7UL

/// <summary>
/// Checks that each of the four functions of P4.S14 is, as a canonical table and by patch hash, the patch written by hand from the node list of the specification, for several parameters.
/// </summary>
[<Fact>]
let ``echo, comb, all-pass and damped comb equal the patches written by hand from the node lists`` () =
    for samples, gain in [ 1000, 0.5; 1, 0.75; 100, 0.8; 7, -0.3 ] do
        sameTable (feedbackByHand "echo" samples gain) (Patch.wire |> Echo.echo (float samples / 48000.0) gain)
        sameTable (feedbackByHand "comb" samples gain) (Patch.wire |> Comb.comb (float samples / 48000.0) gain)
        sameTable (allPassByHand samples gain) (Patch.wire |> Comb.allPass (float samples / 48000.0) gain)

        for hertz in [ 9197.675; 0.9; 100.0 ] do
            sameTable (dampedByHand samples gain hertz) (Patch.wire |> Comb.damped (float samples / 48000.0) gain hertz)

    sameTable (delayByHand 480) (Patch.wire |> Echo.delay (float 480 / 48000.0))

/// <summary>
/// Checks that the stages append to a source with the piping operator as the sequence of the source and the stage.
/// </summary>
[<Fact>]
let ``piping a source into an effect is the sequence of the source and the effect`` () =
    sameTable (Operators.sequence noise (feedbackByHand "echo" 300 0.4)) (noise |> Echo.echo (float 300 / 48000.0) 0.4)
    sameTable (Operators.sequence noise (allPassByHand 50 0.6)) (noise |> Comb.allPass (float 50 / 48000.0) 0.6)

/// <summary>
/// Checks that two effects piped one after the other are the piping of their composition.
/// </summary>
[<Fact>]
let ``piping two effects one by one is piping their composition`` () =
    let first = Comb.comb (float 100 / 48000.0) 0.8
    let second = Comb.allPass (float 82 / 48000.0) 0.7
    let third = Comb.damped (float 50 / 48000.0) 0.5 9197.675
    sameTable (noise |> first |> second |> third) (noise |> (first >> second >> third))
    sameTable (noise |> first |> second) (noise |> (first >> second))

/// <summary>
/// Checks that two effects of one kind in a chain are two delays with their own keys.
/// </summary>
[<Fact>]
let ``two combs in one chain have two delays of their own`` () =
    let chain = noise |> Comb.comb (float 100 / 48000.0) 0.8 |> Comb.comb (float 100 / 48000.0) 0.8

    let delays =
        Patch.nodes chain
        |> List.choose (fun each ->
            match each.Prim with
            | Prim.Delay(owner, _) -> Some owner
            | _ -> None)

    Assert.Equal(2, List.length (List.distinct delays))

/// <summary>
/// Checks that each of the four feedback effects renders its stored float32 hash over its stored inputs, at block lengths around every delay.
/// </summary>
[<Fact>]
let ``echo, comb, all-pass and damped comb render their stored hashes at every block length`` () =
    for stored, build, names in echoEffects do
        checkStoredHash stored build names

/// <summary>
/// Checks that the four effects lie within the stored bound of the stored float64 vector, on both rows.
/// </summary>
[<Fact>]
let ``echo, comb, all-pass and damped comb lie within the stored bound of the stored float64 vectors`` () =
    for stored, build, names in echoEffects do
        checkWithinBound stored build names

/// <summary>
/// Checks that the all-pass lies within the stored bound of the composed form evaluated in double, which is the oracle of its own form.
/// </summary>
[<Fact>]
let ``the all-pass lies within the stored bound of its composed form in double`` () =
    let output = outputOver (Comb.allPass (float 100 / 48000.0) 0.7) [ "impulse"; "noise" ] 4096

    distancesPerRow output (composedAllPassDoubles ())
    |> Array.iteri (fun row distance ->
        let bound = storedBound "allpass" row
        Assert.True((distance <= bound), $"row {row}: the distance {distance} exceeds the bound {bound}"))

/// <summary>
/// Checks that an echo, a comb, an all-pass and a damped comb give bit for bit what the textbook loops give over the stored noise, each loop written here from the specification.
/// </summary>
[<Fact>]
let ``the four effects give the bits of the textbook loops over the stored noise`` () =
    let source = rowSamples "noise"
    let at block build = bitsOf (renderedIn 4096L block (rowPatch "noise" |> build))

    for block in [ 4096; 1; 99; 100; 101; 1000 ] do
        Assert.True((bitsOf (textbookLoop 1000 0.5f source) = at block (Echo.echo (float 1000 / 48000.0) 0.5)), $"echo at {block}")
        Assert.True((bitsOf (textbookLoop 100 0.8f source) = at block (Comb.comb (float 100 / 48000.0) 0.8)), $"comb at {block}")
        Assert.True((bitsOf (allPassLoop 100 0.7f source) = at block (Comb.allPass (float 100 / 48000.0) 0.7)), $"all-pass at {block}")
        Assert.True((bitsOf (dampedLoop 100 0.8f (BitConverter.UInt32BitsToSingle 0x3E999999u) source) = at block (Comb.damped (float 100 / 48000.0) 0.8 9197.675)), $"damped comb at {block}")

/// <summary>
/// Checks the impulse response of an echo: the gain to the power k at k times the delay and positive zero between, over 4096 samples, so that a wrong index or a wrong sign shows.
/// </summary>
[<Fact>]
let ``the impulse response of an echo is the gain to the k at k delays and zero between`` () =
    for samples, gain in [ 1000, 0.5f; 100, -0.8f; 37, 0.9f ] do
        let response = renderedIn 4096L 4096 (rowPatch "impulse" |> Echo.echo (float samples / 48000.0) (float gain))

        let expected =
            Array.init 4096 (fun index ->
                match index % samples with
                | 0 -> Seq.fold (fun power _ -> power * gain) 1.0f (seq { 1 .. index / samples })
                | _ -> 0.0f)

        Assert.True((bitsOf expected = bitsOf response), $"delay {samples}, gain {gain}")

/// <summary>
/// Checks the impulse response of the all-pass: minus g first, one minus g squared a delay later, and an energy of one.
/// </summary>
[<Fact>]
let ``the impulse response of the all-pass starts at minus g and has an energy of one`` () =
    let response = renderedIn 4096L 4096 (rowPatch "impulse" |> Comb.allPass (float 100 / 48000.0) 0.7)
    Assert.Equal(-0.7f, response[0])
    Assert.Equal(0.0f, response[1])
    Assert.InRange(float response[100], 0.51 - 1e-6, 0.51 + 1e-6)
    let energy = response |> Array.sumBy (fun sample -> float sample * float sample)
    Assert.InRange(energy, 1.0 - 1e-5, 1.0 + 1e-5)

/// <summary>
/// Checks that a comb of gain zero and an echo of gain zero are the source, bit for bit, and a damped comb of gain zero too.
/// </summary>
[<Fact>]
let ``an echo, a comb and a damped comb of gain zero are the source`` () =
    let source = bitsOf (renderedIn 4096L 4096 (rowPatch "noise"))

    for build in [ Echo.echo (float 100 / 48000.0) 0.0; Comb.comb (float 100 / 48000.0) 0.0; Comb.damped (float 100 / 48000.0) 0.0 9197.675 ] do
        for block in [ 4096; 1; 99; 100; 101 ] do
            Assert.True((source = bitsOf (renderedIn 4096L block (rowPatch "noise" |> build))), $"block {block}")

/// <summary>
/// Checks that a delay is the source shifted by the delay, with positive zero in front, and that the source plus its delayed copy is the sum of the two.
/// </summary>
[<Fact>]
let ``a delay shifts the source and the source plus its delayed copy is their sum`` () =
    let source = rowSamples "noise"

    for samples in [ 1; 7; 100; 1000; 4095 ] do
        let delayed = renderedIn 4096L 1000 (rowPatch "noise" |> Echo.delay (float samples / 48000.0))

        let shifted = Array.init 4096 (fun index -> match index >= samples with | true -> source[index - samples] | false -> 0.0f)
        Assert.True((bitsOf shifted = bitsOf delayed), $"delay {samples}")

        let summed =
            Operators.sequence
                (Operators.split (rowPatch "noise") (Operators.alongside Patch.wire (Echo.delay (float samples / 48000.0) Patch.wire)))
                Patch.add

        let expected = Array.init 4096 (fun index -> source[index] + shifted[index])
        Assert.True((bitsOf expected = bitsOf (renderedIn 4096L 1000 summed)), $"sum, delay {samples}")

/// <summary>
/// Checks that Echo.delay and Echo.echo, the only delay and echo of the surface, are the nodes the specification names after a piped patch.
/// </summary>
[<Fact>]
let ``Echo.delay and Echo.echo are the delay and the echo the surface offers after a piped patch`` () =
    sameTable (Operators.sequence noise (Patch.delay (NodeKey.named "delay") (float 77 / 48000.0))) (noise |> Echo.delay (float 77 / 48000.0))
    sameTable (Operators.sequence noise (feedbackByHand "echo" 77 0.25)) (noise |> Echo.echo (float 77 / 48000.0) 0.25)

/// <summary>
/// Checks the two echoes of reference-renders 5.5 built with the pipe against their stored samples and hashes, at block lengths around the delay.
/// </summary>
[<Fact>]
let ``the two echoes of the references built with the pipe render their stored samples`` () =
    let source =
        Synth.sine (Synth.hertz 880.0)
        |> Synth.envelope [ Synth.straight 0.0 (float 2400 / 48000.0) 1.0 0.0 ]

    for name, delay, gain, length in [ "echo-long", float 9600 / 48000.0, 0.5, 48000L; "echo-one", float 1 / 48000.0, 0.75, 12000L ] do
        for block in [ 1; 2; 1000; 4800; 9599; 9600; 9601; 20000 ] do
            let made = renderedIn length block (source |> Echo.echo delay gain)
            Assert.True((bitsOf (storedRender name) = bitsOf made), $"{name} at {block}")
            Assert.Equal(storedHash name, hashOf made)

/// <summary>
/// Checks that the recording through an echo, the stage of the whole render recording-echo, gives the stored samples.
/// </summary>
[<Fact>]
let ``a recording through an echo renders the stored recording-echo`` () =
    let patch = Patch.sampleSource (storedRecording ()) |> Echo.echo (float 12000 / 48000.0) 0.5

    for block in [ 1; 2; 1000; 11999; 12000; 12001; 60000 ] do
        let made = renderedIn 60000L block patch
        Assert.True((bitsOf (storedRender "recording-echo") = bitsOf made), $"block {block}")
        Assert.Equal(storedHash "recording-echo", hashOf made)
