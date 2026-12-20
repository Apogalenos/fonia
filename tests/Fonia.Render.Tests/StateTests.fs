module Fonia.Render.Tests.StateTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The steps of each phase of a list, as numbers.
/// </summary>
/// <param name="phases">The phases.</param>
/// <returns>The steps.</returns>
let private stepsOf phases = phases |> List.map (fun (Phase.Phase steps) -> steps)

let private bank =
    Patch.bank
        (key "bank")
        [ for steps in [ 0x00000000u; 0x40000000u; 0x80000000u ] ->
              { PartialSpec.Tuning = steady 220.0
                Loudness = Loudness.Constant(real32 0.1f)
                StartSteps = steps } ]

/// <summary>
/// The first state has the clock zero: the first sample is the sample 0 (decision D1 of the reference renders).
/// </summary>
[<Fact>]
let ``the first state has the clock zero`` () =
    let state = initialOf (planOfPatch (sineOf "a" 440.0))
    same 0L (int64 (State.clock state))

/// <summary>
/// The cells of the first state are the plan's initial cells, one for an oscillator and one for each partial, by offset.
/// </summary>
[<Fact>]
let ``the cells of the first state are the plan's initial cells in order`` () =
    let patch = Operators.alongside (sineOf "a" 440.0) bank |> fun both -> Operators.sequence both (Patch.add)
    let plan = planOfPatch patch
    let state = initialOf plan
    same [ 0u; 0u; 0x40000000u; 0x80000000u ] (stepsOf (State.cells state))
    same (stepsOf (Plan.initialCells plan)) (stepsOf (State.cells state))

/// <summary>
/// A patch with no oscillator has no cell and no delay has no ring.
/// </summary>
[<Fact>]
let ``a patch with no oscillator and no delay has a state of no cells and no rings`` () =
    let state = initialOf (planOfPatch (Patch.constant 1.0f))
    same 0 (List.length (State.cells state))
    same 0 (List.length (State.rings state))

/// <summary>
/// Each delay has a ring whose capacity is the delay and whose block is the smaller of 128 samples and the delay (the ruling carried from the ring's wave).
/// </summary>
[<Fact>]
let ``each delay has a ring of its length with a block of at most 128 samples`` () =
    for samples in [ 1; 2; 3; 127; 128; 129; 500 ] do
        let state = initialOf (planOfPatch (delayedSine "a" samples))

        match State.rings state with
        | [ ring ] ->
            same samples (DelayRing.capacity ring)
            same (min 128 samples) (DelayRing.blockLength ring)
        | other -> Assert.Fail $"expected one ring for a delay of {samples}, found {List.length other}"

/// <summary>
/// The rings are numbered as the plan numbers its delays.
/// </summary>
[<Fact>]
let ``the rings are in the order of the plan's delays`` () =
    let both =
        Operators.alongside (delayedSine "a" 5) (delayedSine "b" 9)
        |> fun pair -> Operators.sequence pair Patch.add

    let plan = planOfPatch both
    let state = initialOf plan
    same (Plan.rings plan) (State.rings state |> List.map DelayRing.capacity)

/// <summary>
/// A first ring holds positive zero all the way back (decision D4).
/// </summary>
[<Fact>]
let ``a first ring reads positive zero as far back as its capacity`` () =
    let state = initialOf (planOfPatch (delayedSine "a" 200))

    match State.rings state with
    | [ ring ] -> same (Array.create 200 0u) (bitsOf (DelayRing.contents ring))
    | other -> Assert.Fail $"expected one ring, found {List.length other}"

/// <summary>
/// The first state of a plan equals itself and the first state made again: equality is by content.
/// </summary>
[<Fact>]
let ``two first states of one plan are equal`` () =
    let plan = planOfPatch (delayedSine "a" 200)
    Assert.True(State.equal (initialOf plan) (initialOf plan))

/// <summary>
/// A state of a different plan is not equal: the cells or the rings differ in number.
/// </summary>
[<Fact>]
let ``states of plans with different layouts are not equal`` () =
    let one = initialOf (planOfPatch (delayedSine "a" 200))
    let other = initialOf (planOfPatch (delayedSine "a" 201))
    let plain = initialOf (planOfPatch (sineOf "a" 440.0))
    Assert.False(State.equal one other)
    Assert.False(State.equal one plain)
    Assert.False(State.equal plain one)

/// <summary>
/// The next state takes the clock, the cells and the rings it is given.
/// </summary>
[<Fact>]
let ``the next state holds what it is given`` () =
    let before = initialOf (planOfPatch (delayedSine "a" 4))
    let ring = writeAll Cut [ 1.0f; 2.0f; 3.0f ] (List.head (State.rings before))
    let after = State.next 1000L<sample> [ Phase.ofSteps 77u ] [ ring ]
    same 1000L (int64 (State.clock after))
    same [ 77u ] (stepsOf (State.cells after))
    Assert.True(DelayRing.equal ring (List.head (State.rings after)))

/// <summary>
/// A clock beyond 2 to the 32 is held whole: a state is wide enough for days of samples.
/// </summary>
[<Fact>]
let ``the clock is wide enough for days of samples`` () =
    let weeks = 48000L * 86400L * 14L
    let after = State.next (weeks * 1L<sample>) [ Phase.ofSteps 1u ] []
    Assert.True(weeks > int64 UInt32.MaxValue)
    same weeks (int64 (State.clock after))

/// <summary>
/// A state made from another leaves the other as it was: its clock, its cells and its rings.
/// </summary>
[<Fact>]
let ``making the next state leaves the old state as it was`` () =
    let before = initialOf (planOfPatch (delayedSine "a" 4))
    let kept = initialOf (planOfPatch (delayedSine "a" 4))
    let ring = writeAll Cut [ 1.0f; 2.0f ] (List.head (State.rings before))
    let _ = State.next 9L<sample> [ Phase.ofSteps 5u ] [ ring ]
    Assert.True(State.equal kept before)
    same 0L (int64 (State.clock before))

/// <summary>
/// A change of one cell, one sample of one ring or the clock makes two states differ, each alone.
/// </summary>
[<Fact>]
let ``states differ when only one cell, one ring sample or the clock differs`` () =
    let initial = initialOf (planOfPatch (delayedSine "a" 4))
    let ring = List.head (State.rings initial)
    let base' = State.next 10L<sample> [ Phase.ofSteps 5u ] [ writeAll Cut [ 1.0f; 2.0f ] ring ]
    let sameAgain = State.next 10L<sample> [ Phase.ofSteps 5u ] [ writeAll Cut [ 1.0f; 2.0f ] ring ]
    let otherCell = State.next 10L<sample> [ Phase.ofSteps 6u ] [ writeAll Cut [ 1.0f; 2.0f ] ring ]
    let otherSample = State.next 10L<sample> [ Phase.ofSteps 5u ] [ writeAll Cut [ 1.0f; 2.5f ] ring ]
    let otherClock = State.next 11L<sample> [ Phase.ofSteps 5u ] [ writeAll Cut [ 1.0f; 2.0f ] ring ]
    Assert.True(State.equal base' sameAgain)
    Assert.False(State.equal base' otherCell)
    Assert.False(State.equal base' otherSample)
    Assert.False(State.equal base' otherClock)

/// <summary>
/// Equality is by content, never by which blocks are shared: two rings of different block lengths holding the same samples give equal states.
/// </summary>
[<Fact>]
let ``states are equal by content whatever the block length of their rings`` () =
    let samples = [ for n in 1 .. 20 -> float32 n ]
    let oneBlock = writeAll Verbatim samples (ringOf 128 8)
    let manyBlocks = writeAll Verbatim samples (ringOf 3 8)
    let first = State.next 20L<sample> [] [ oneBlock ]
    let second = State.next 20L<sample> [] [ manyBlocks ]
    Assert.True(State.equal first second)

/// <summary>
/// A minus zero in a cell's ring differs from a plus zero: equality is bit for bit.
/// </summary>
[<Fact>]
let ``states differ in the sign of a zero in a ring`` () =
    let plus = State.next 1L<sample> [] [ writeAll Verbatim [ 0.0f ] (ringOf 4 4) ]
    let minus = State.next 1L<sample> [] [ writeAll Verbatim [ -0.0f ] (ringOf 4 4) ]
    Assert.False(State.equal plus minus)
