module Fonia.Engine.Tests.SoundingRenderTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Synth
open Fonia.Render
open Fonia.Engine
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.ReferencePatches
open Fonia.Engine.Tests.SoundingSupport

/// <summary>
/// The samples a patch renders for a number of samples at 48000 hertz by the render of phase 3, the reference of the instance's own.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The first output.</returns>
let private rendered length patch =
    match Render.inBlocks 4096 (specificationOf { draftFor patch with LengthSamples = length }) with
    | Error fault -> failwith $"a render of the test is refused: %A{fault}"
    | Ok rendering ->
        match Rendering.output 0 rendering with
        | Some samples -> samples.ToArray()
        | None -> failwith "a render of the test has no output"

/// <summary>
/// The first sample at which two blocks differ bit for bit, or a note of their lengths.
/// </summary>
/// <param name="expected">The block by hand or stored.</param>
/// <param name="actual">The block the engine gave.</param>
/// <returns>Nothing when they are equal, else the first difference.</returns>
let private firstDifference expected actual =
    match Array.length expected = Array.length actual with
    | false -> Some $"{Array.length actual} samples against {Array.length expected}"
    | true ->
        Array.zip (patternsOf expected) (patternsOf actual)
        |> Array.tryFindIndex (fun (stored, made) -> stored <> made)
        |> Option.map (fun index -> $"sample {index}: expected 0x{(patternsOf expected)[index]:X8}, got 0x{(patternsOf actual)[index]:X8}")

/// <summary>
/// Fails the test when two blocks differ bit for bit.
/// </summary>
/// <param name="what">What was rendered.</param>
/// <param name="expected">The expected block.</param>
/// <param name="actual">The block the engine gave.</param>
let private sameBlock what expected actual =
    match firstDifference expected actual with
    | Some difference -> Assert.Fail $"{what}: {difference}"
    | None -> ()

let private startsAndCuts =
    [ 0L, []
      7L, [ 4096 ]
      100003L, [ 1000; 2000; 3000 ]
      3L, [ 129; 258 ]
      11L, [ 128; 256 ]
      5L, [ 127; 254; 381 ]
      17L, [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 ] ]

/// <summary>
/// The value of the line from one to nought by hand at a clock, narrowed once.
/// </summary>
/// <param name="length">The samples the line lasts, from clock zero.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private fallingValue length clock =
    match clock <= 0, clock >= length with
    | true, _ -> 1.0f
    | false, true -> 0.0f
    | false, false -> float32 (1.0 + ((0.0 - 1.0) * float clock) / float length)

/// <summary>
/// An instance started at any sample renders every stored render of phases 3 and 4 that needs no port bit for bit from its own sample zero, stretches cut anywhere, and the stored hash of the file is the hash of what it gave.
/// </summary>
[<Fact>]
let ``an instance renders the stored renders from its own start in any cut`` () =
    for reference in StoredScores.all do
        let plan = planOfReference reference
        let length = int reference.Length
        let stored = storedSamples reference.Name

        for startedAt, cuts in startsAndCuts do
            let played = play startedAt [] cuts length (startedOf plan [])
            sameBlock $"{reference.Name} started at {startedAt}" stored played.First
            same (storedText $"render-{reference.Name}.sha256") (hashOf played.First)
            same (int64 length) (State.clock (Sounding.state played.Final) / 1L<sample>)

        let everyOne = play 9L [] [ for clock in 1 .. min 600 (length - 1) -> clock ] length (startedOf plan [])
        sameBlock $"{reference.Name} in stretches of one" stored everyOne.First

/// <summary>
/// An instance cut in as many stretches as there are samples, the first of them, renders the stored render of the echo of one sample.
/// </summary>
[<Fact>]
let ``a stretch of no samples changes nothing`` () =
    let plan = planOfPatch (Patch.constant 0.5f)
    let sounding = startedOf plan []
    let played = play 0L [] [] 0 sounding
    same 0 (Array.length played.First)
    Assert.True(State.equal (Sounding.state sounding) (Sounding.state played.Final))

let private scenarios =
    [ "line", -0.25f, [ 100L, 3.5f, 1000L ], 1500
      "constant", 0.75f, [], 300
      "line-retargeted", 0.0f, [ 100L, 1.0f, 1000L; 400L, 5.0f, 300L ], 1500
      "constant-retargeted", 0.75f, [ 250L, -2.0f, 500L ], 1024
      "jump", 0.0f, [ 100L, 1.0f, 1000L; 128L, -3.0f, 0L ], 400
      "chain", 1.0f, [ 0L, 0.0f, 1000L; 300L, 2.0f, 400L; 450L, -1.5f, 100L; 500L, 0.25f, 0L; 900L, 8.0f, 5L ], 1200
      "before-the-start", 0.5f, [ 50L, 4.0f, 10L ], 400
      "on-the-start", 0.5f, [ 100L, 4.0f, 10L ], 400
      "inside", 0.5f, [ 100L, 1.5f, 100L; 150L, 4.0f, 10L ], 400
      "on-the-end", 0.5f, [ 100L, 1.5f, 100L; 200L, 4.0f, 10L ], 400
      "after-the-end", 0.5f, [ 100L, 1.5f, 100L; 300L, 4.0f, 10L ], 400
      "minus-zero", -0.0f, [ 10L, 1.0f, 20L ], 64 ]

/// <summary>
/// The change of a scenario as a change of the sounding part: a set when it has no length, a ramp otherwise.
/// </summary>
/// <param name="clock">The clock of the change.</param>
/// <param name="target">The target.</param>
/// <param name="duration">The samples it lasts.</param>
/// <returns>The clock and the change.</returns>
let private changeOf (clock, target, duration) =
    match duration with
    | 0L -> clock, setAt "x" target clock
    | _ -> clock, rampAt "x" target clock duration

/// <summary>
/// A patch that is one port, its instance given the twelve scenarios of the source's own tests, gives the hashes the oracle's Python stored for the source filled by itself, at every cut, started at any sample.
/// </summary>
[<Fact>]
let ``a port's block is its source's values whatever the cuts, by the stored hashes`` () =
    for name, initial, changes, length in scenarios do
        let plan = planOfPatch (Patch.parameterPort "x" Level initial)

        for startedAt, _ in startsAndCuts do
            for cut in [ 1; 3; 7; 64; 127; 128; 129; 1000; 100000 ] do
                let cuts = [ cut .. cut .. length - 1 ]
                let played = play startedAt (List.map changeOf changes) cuts length (startedOf plan [])
                same (storedText $"source-{name}.sha256") (hashOf played.First)

/// <summary>
/// A port written into a patch and given constants renders the patch with the constants written in, bit for bit, at any start and cut, for the gain and for an argument.
/// </summary>
[<Fact>]
let ``constants given to ports render as the patch with the constants written in`` () =
    let tone gain = Operators.sequence (Operators.alongside (sineOf "s" 440.0) gain) Patch.multiply
    let withPort = planOfPatch (tone (Patch.parameterPort "gain" Level 0.5f))

    for startedAt, cuts in startsAndCuts do
        sameBlock "the default" (rendered 3000L (tone (Patch.constant 0.5f))) (play startedAt [] cuts 3000 (startedOf withPort [])).First
        sameBlock "an argument" (rendered 3000L (tone (Patch.constant 0.3f))) (play startedAt [] cuts 3000 (startedOf withPort [ "gain", 0.3f ])).First
        sameBlock "a set" (rendered 3000L (tone (Patch.constant 0.3f))) (play startedAt [ 0L, setAt "gain" 0.3f 0L ] cuts 3000 (startedOf withPort [])).First

/// <summary>
/// Two ports of different values feed their own places: the stretch of each port is the one of its own source, whatever the order the arguments are given in.
/// </summary>
[<Fact>]
let ``two ports are filled each from its own source`` () =
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    let tone first second = product (product (sineOf "s" 440.0) first) second
    let withPorts = planOfPatch (tone (Patch.parameterPort "b" Level 0.5f) (Patch.parameterPort "a" Level 4.0f))

    for startedAt, cuts in startsAndCuts do
        let expected = rendered 3000L (tone (Patch.constant 0.5f) (Patch.constant 0.25f))
        sameBlock "arguments" expected (play startedAt [] cuts 3000 (startedOf withPorts [ "a", 0.25f ])).First
        sameBlock "changes" expected (play startedAt [ 0L, setAt "b" 0.5f 0L; 0L, setAt "a" 0.25f 0L ] cuts 3000 (startedOf withPorts [])).First

/// <summary>
/// A ramp on a port renders the patch with the Ramp node written in, bit for bit: from the start, and from a later clock where the line holds the first value before it.
/// </summary>
[<Fact>]
let ``a ramp on a port is the Ramp node written in`` () =
    let tone gain = Operators.sequence (Operators.alongside (sineOf "s" 440.0) gain) Patch.multiply
    let withPort = planOfPatch (tone (Patch.parameterPort "gain" Level 1.0f))

    let node startTime endTime = tone (Patch.ramp (Synth.line startTime endTime 1.0 0.25))

    for startedAt, cuts in startsAndCuts do
        let first = play startedAt [ 0L, rampAt "gain" 0.25f 0L 1000L ] cuts 3000 (startedOf withPort [])
        sameBlock "from the start" (rendered 3000L (node 0.0 (float 1000 / 48000.0))) first.First

        let later = play startedAt [ 300L, rampAt "gain" 0.25f 300L 400L ] cuts 3000 (startedOf withPort [])
        sameBlock "from a later clock" (rendered 3000L (node (float 300 / 48000.0) (float 700 / 48000.0))) later.First

/// <summary>
/// The fade is the ramped gain's values, worked by hand: the stored sample until its clock, then the stored sample times the line's value narrowed once, the output first, then the stored sample times nought, at every start and cut.
/// </summary>
[<Fact>]
let ``the fade multiplies by the line's values worked by hand`` () =
    let reference = bell
    let plan = planOfReference reference
    let stored = storedSamples reference.Name
    let start, length = 3000, 2000

    let expected =
        stored
        |> Array.mapi (fun index sample ->
            match index < start with
            | true -> sample
            | false when index >= start + length -> sample * 0.0f
            | false -> sample * float32 (1.0 + ((0.0 - 1.0) * float (index - start)) / float length))

    for startedAt, cuts in startsAndCuts do
        let played = play startedAt [ int64 start, fadeAt (int64 start) (int64 length) ] cuts (int reference.Length) (startedOf plan [])
        sameBlock $"the fade of the bell started at {startedAt}" expected played.First

/// <summary>
/// The fade of a constant signal falls from one to nought by the line, the last sample that is not nought is the one before the line's end, and a fade of no samples is a step.
/// </summary>
[<Fact>]
let ``the last sample that is not nought is where the line ends`` () =
    let plan = planOfPatch (Patch.constant 1.0f)

    let played = play 4L [ 100L, fadeAt 100L 50L ] [ 33 ] 300 (startedOf plan [])
    let lastNotNought = Array.findIndexBack (fun sample -> BitConverter.SingleToUInt32Bits sample <> 0u) played.First
    same 149 lastNotNought
    same (float32 (1.0 + ((0.0 - 1.0) * 49.0) / 50.0)) played.First[149]
    same 1.0f played.First[99]
    same 1.0f played.First[100]
    same 0.0f played.First[150]

    let stepped = play 0L [ 7L, fadeAt 7L 0L ] [] 20 (startedOf plan [])
    same (Array.init 20 (fun index -> if index < 7 then 1.0f else 0.0f)) stepped.First

    let early = play 0L [ 0L, fadeAt 0L 10L ] [ 3 ] 12 (startedOf plan [])
    same (Array.init 12 (fun index -> fallingValue 10 index)) early.First

/// <summary>
/// A plan of two outputs has the level applied to both.
/// </summary>
[<Fact>]
let ``the level is applied to both outputs`` () =
    let plan = planOfPatch (Operators.alongside (Patch.constant 1.0f) (Patch.constant -2.0f))
    let played = play 2L [ 4L, fadeAt 4L 4L ] [ 2 ] 12 (startedOf plan [])
    same (Array.init 12 (fun index -> fallingValue 4 (index - 4))) played.First
    same (Array.init 12 (fun index -> -2.0f * fallingValue 4 (index - 4))) played.Second

/// <summary>
/// A sounding instance is not multiplied: a signalling not-a-number of the source keeps its pattern through a level of one, which a product by one would quiet.
/// </summary>
[<Fact>]
let ``a level of exactly one makes no product`` () =
    let signalling = BitConverter.UInt32BitsToSingle 0x7F800001u
    let plan = planOfPatch (Patch.sampleSource (Clip.ofSamples 48000 [| signalling; 1.0f; -0.0f; 0.5f |]))
    let played = play 0L [] [ 1 ] 4 (startedOf plan [])
    same (patternsOf [| signalling; 1.0f; -0.0f; 0.5f |]) (patternsOf played.First)

/// <summary>
/// Any cut gives the same bits, the same next state and the same sources; the old value is unchanged.
/// </summary>
[<Property(MaxTest = 300)>]
let ``any cut of a stretch gives the same bits and the same next value`` () =
    let tone gain = Operators.sequence (Operators.alongside (sineOf "s" 440.0) gain) Patch.multiply
    let plan = planOfPatch (Operators.sequence (tone (Patch.parameterPort "gain" Level 1.0f)) (Patch.delay (key "d") (float 37 / 48000.0)))
    let before = startedOf plan []
    let changes = [ 50L, rampAt "gain" 0.25f 50L 400L; 200L, setAt "gain" 2.0f 200L; 700L, fadeAt 700L 300L ]
    let whole = play 13L changes [] 1500 before

    Prop.forAll (Arb.fromGen (Gen.listOf (Gen.choose (0, 1500)))) (fun cuts ->
        let cut = play 13L changes cuts 1500 before

        patternsOf whole.First = patternsOf cut.First
        && State.equal (Sounding.state whole.Final) (Sounding.state cut.Final)
        && State.equal (initialOf plan) (Sounding.state before)
        && (Sounding.sources before |> List.map (fun source -> ParameterSource.valueAt source 600L<sample>)) = [ 1.0f ]
        && Sounding.levelAt (Sounding.level before) 900L<sample> = 1.0f)

/// <summary>
/// A stretch whose clock is not the state's, whose blocks are too short or made for another plan, or whose workspace is another's, is refused with its fact and writes nothing to the outputs.
/// </summary>
[<Fact>]
let ``a stretch that cannot be rendered is refused before any output is written`` () =
    let plan = planOfPatch (Operators.sequence (Patch.parameterPort "x" Level 0.25f) (Patch.delay (key "d") (float 1 / 48000.0)))
    let sounding = startedOf plan []
    let other = planOfPatch (Operators.alongside (Patch.parameterPort "x" Level 0.25f) (Patch.parameterPort "y" Level 0.5f))

    let attempt workspace ports levelLength clock =
        let first = Array.create 8 sentinel
        let second = Array.create 8 sentinel
        let levels = Array.zeroCreate levelLength

        let outcome =
            Sounding.render workspace ports sharedFlows (Span<float32>(levels)) clock (Span<float32>(first)) (Span<float32>(second)) sounding

        same (Array.create 8 (BitConverter.SingleToUInt32Bits sentinel)) (patternsOf first)
        same (Array.create 8 (BitConverter.SingleToUInt32Bits sentinel)) (patternsOf second)
        outcome |> Result.map ignore

    let workspace = workspaceOf plan
    same (Error(ClockDisagrees(5L<sample>, 0L<sample>))) (attempt workspace (PortBlocks.defaults 8 plan) 8 5L<sample>)
    same (Error(LevelBlockTooShort(8, 7))) (attempt workspace (PortBlocks.defaults 8 plan) 7 0L<sample>)
    same (Error(StepFailed PortsDoNotFit)) (attempt workspace (PortBlocks.defaults 7 plan) 8 0L<sample>)
    same (Error(StepFailed PortsDoNotFit)) (attempt workspace (PortBlocks.defaults 8 other) 8 0L<sample>)
    same (Error(StepFailed PortsDoNotFit)) (attempt workspace PortBlocks.none 8 0L<sample>)
    same (Error(StepFailed WorkspaceDoesNotFit)) (attempt (workspaceOf other) (PortBlocks.defaults 8 plan) 8 0L<sample>)
